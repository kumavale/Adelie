//! 型の名前から、その型の関数やフィールドを探す

use crate::error::Failure;
use crate::program::Program;
use crate::program::callee::{Callee, GenericParam};
use crate::program::class::{Class, ClassKind, EnumDef, slot_name};
use crate::program::function::{COPYING_SUFFIX, Function};
use crate::program::library::member::Field;
use crate::program::object::{FindSymbol, Object, ObjectKind};
use crate::program::resolve::{Def, wrong_arity};
use crate::program::traits::StdTrait;
use crate::program::types::{Numeric, RRType, Type, TypeArgs, TypeParam};
use crate::standard::is_std;
use crate::syntax::ast::{INDEX_METHOD, Path as ItemPath};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// `library/std/rt.ad`の`vec`モジュールにある、`Vec`のメソッド
pub const VEC_METHODS: [&str; 3] = ["pop", "truncate", "clear"];

/// `library/std/rt.ad`の`vec`モジュールと`array`モジュールの両方にあるメソッド。
/// `for x in deck`で、`deck`をそのままでは繰り返せない場合にも呼び出す
pub const INTO_ITER: &str = "into_iter";

/// `for x in &deck`で、`&deck`をそのままでは繰り返せない場合に呼び出すメソッド
pub const ITER: &str = "iter";

/// 中身がコンパイラにある、`Vec`の全てのメソッド
pub fn all_vec_methods() -> impl Iterator<Item = &'static str> {
    let methods = ["len", "push"].into_iter();
    methods.chain(VEC_METHODS).chain([INTO_ITER])
}

/// `ty`型の`name`が、中身がコンパイラにあるメソッドか
pub fn is_builtin_method(ty: &Type, name: &str) -> bool {
    match ty {
        Type::Vec(_) => all_vec_methods().any(|method| method == name),
        Type::Array(..) => matches!(name, "len" | INTO_ITER),
        _ => false,
    }
}

/// 式の値として使った、クロージャか関数
#[derive(Clone)]
pub struct Callable {
    /// デリゲートの型。変数や引数に入れる時に決まる。それまでは`Type::Closure`になる
    pub ty: RRType,
    pub is_function: bool,
    pub token: Vec<Token>,
    /// 値の型。クロージャの場合は、本体の型検査をするまで分からない
    pub result: Option<RRType>,
}

/// `ty`型のフィールド。ジェネリックな型の場合は、フィールドの型に含まれる型引数を、`ty`のものに置き換える
fn instantiate_field(ty: &Type, field: &Rc<RefCell<Object>>) -> Rc<RefCell<Object>> {
    let args = ty.type_args();
    if args.is_empty() {
        return Rc::clone(field);
    }
    let mut obj = field.borrow().clone();
    obj.declared = Some(obj.ty.to_declared());
    obj.ty = obj.ty.substitute(TypeArgs {
        of_type: &args,
        of_method: &[],
    });
    Rc::new(RefCell::new(obj))
}

/// タプルのフィールド。名前は、`0`から始まる番号になる
fn tuple_fields(types: &[RRType]) -> Vec<Rc<RefCell<Object>>> {
    let fields = types.iter().enumerate().map(|(index, ty)| {
        new_field(Field {
            is_readonly: false,
            name: index.to_string(),
            ty: ty.clone(),
            declared: RRType::new(Type::Param(TypeParam {
                name: String::new(),
                index,
                is_method: false,
            })),
        })
    });
    fields.collect()
}

/// `x.ident(..)`が、`x`の値を変更できるか。`callee`は、呼び出す関数。中身がコンパイラにある場合は`None`
pub fn takes_mut_self(ident: &str, callee: Option<&Callee>) -> bool {
    callee.map_or(ident == "push" || VEC_METHODS.contains(&ident), |callee| {
        callee.takes_mut_self
    })
}

/// 配列か`Vec`か`&[T]`の`ty`型の値の、パターンで調べる`count`個の要素
pub fn list_items(ty: &Type, count: usize) -> Vec<Rc<RefCell<Object>>> {
    ty.element()
        .or_else(|| ty.slice_item().cloned())
        .map_or(vec![], |item| tuple_fields(&vec![item; count]))
}

/// .NETの型のフィールド
fn new_field(field: Field) -> Rc<RefCell<Object>> {
    let mut obj = Object::new(field.name, 0, ObjectKind::Field, field.ty, true);
    obj.declared = Some(field.declared);
    obj.is_readonly = field.is_readonly;
    Rc::new(RefCell::new(obj))
}

impl<'a> Program<'a> {
    /// `ty`型の定義
    pub fn find_classes(&self, ty: &Type) -> Vec<Rc<RefCell<Class<'a>>>> {
        match ty {
            // 同じ.NETの型の一部を、別々のモジュールに書いてもよい
            Type::Class(kind, dll @ Some(_), path, name, ..)
            | Type::Class(kind @ ClassKind::NestedClass { .. }, dll @ None, path, name, ..) => self
                .find_foreign_classes(path, &kind.full_name(name))
                .filter(|cl| cl.borrow().reference == *dll)
                .collect(),
            Type::Class(_, None, path, name, ..) => self
                .find_namespace(path)
                .and_then(|ns| ns.borrow().find_class(name))
                .into_iter()
                .collect(),
            _ => vec![],
        }
    }

    /// `extern`で宣言した、.NETの名前空間`path`にあるクラス。`full_name`は、外側のクラスの名前も含む
    fn find_foreign_classes(
        &self,
        path: &[String],
        full_name: &str,
    ) -> impl Iterator<Item = Rc<RefCell<Class<'a>>>> {
        self.foreign_classes
            .iter()
            .filter(move |cl| cl.borrow().path == path && cl.borrow().full_name() == full_name)
            .map(Rc::clone)
    }

    /// `extern`で宣言した、`outer`の中にあるクラス
    pub fn find_nested_class(
        &self,
        outer: &Class<'a>,
        name: &str,
    ) -> Option<Rc<RefCell<Class<'a>>>> {
        let full_name = format!("{}/{name}", outer.full_name());
        self.find_foreign_classes(&outer.path, &full_name).next()
    }

    /// `ty`型の定義
    pub fn find_class(&self, ty: &Type) -> Option<Rc<RefCell<Class<'a>>>> {
        self.find_classes(ty).into_iter().next()
    }

    /// プログラムで定義した、`ty`型の`enum`の定義
    pub fn find_enum(&self, ty: &Type) -> Option<Rc<EnumDef>> {
        let Type::Enum(None, path, name) = ty else {
            return None;
        };
        self.find_namespace(path)?.borrow().find_enum(name)
    }

    /// `ty`型の`enum`の値を表す整数の型
    pub fn enum_repr(&self, ty: &Type) -> Numeric {
        let library = matches!(ty, Type::Enum(Some(_), ..)).then(|| self.library());
        library
            .and_then(|library| library.ok()?.enum_repr(ty))
            .unwrap_or(Numeric::I32)
    }

    /// `VEC_METHODS`のメソッド`ident`。`Vec`を1つ目の引数で受け取る。`ty`は、要素の型
    pub fn vec_method(&self, ident: &str, ty: &RRType) -> Callee {
        self.runtime_callee(&format!("vec::{ident}"), vec![ty.clone()])
    }

    /// `ty`型の`impl`にある、`ident`という名前のメソッド
    pub fn find_own_method(&self, ty: &Type, ident: &str) -> Option<Callee> {
        let func = self.find_method(ty, ident)?;
        Some(if func.extends.is_some() {
            Callee::of_extension(&func, ty)
        } else {
            Callee::new(&func, Some(ty.clone()))
        })
    }

    /// `ty`型の値の`x[i]`の意味が、言語か標準ライブラリで決まっているか。`Index`を実装しても変わらない
    pub fn has_builtin_index(&self, ty: &Type) -> bool {
        match ty {
            Type::Vec(_) | Type::Array(..) => true,
            Type::Class(_, None, path, ..) if is_std(path) => {
                self.find_own_method(ty, INDEX_METHOD).is_some()
            }
            _ => false,
        }
    }

    /// `receiver`型の値で呼び出せる、`ident`という名前のメソッド。`impl`、.NETのライブラリ、`scope`で使えるトレイトの順番に探す。
    /// 見えないメソッドは、他に見つからない場合だけ返す。メソッドはあるが使えない場合は、その理由を返す
    pub fn find_methods(
        &self,
        receiver: &RRType,
        ident: &str,
        scope: &[String],
    ) -> Result<Vec<Callee>, Failure> {
        let ty = &receiver.get_type();
        if let Some(failure) = self.describe_ambiguity(ty, ident) {
            return Err(failure);
        }
        let own = self.find_own_method(ty, ident);
        match own {
            Some(own) if !self.is_method_visible(ty, ident) => {
                let methods = self.find_other_methods(receiver, ident, scope)?;
                Ok(if methods.is_empty() {
                    vec![own]
                } else {
                    methods
                })
            }
            Some(own) => Ok(vec![own]),
            None => self.find_other_methods(receiver, ident, scope),
        }
    }

    /// `receiver`型の`impl`にはない、`ident`という名前のメソッド
    fn find_other_methods(
        &self,
        receiver: &RRType,
        ident: &str,
        scope: &[String],
    ) -> Result<Vec<Callee>, Failure> {
        let ty = &receiver.get_type();
        if let Some(item_ty) = ty.element()
            && ident == INTO_ITER
        {
            // 型引数を受け取る型のメソッドは、まだ標準ライブラリに書けない
            let module = match ty {
                Type::Array(..) => "array",
                _ => "vec",
            };
            let func = self.runtime_fn(&format!("{module}::{ident}"));
            return Ok(vec![Callee::of_elements(&func, &item_ty)]);
        }
        let is_param = matches!(ty, Type::Param(_));
        let mut methods = Ok(vec![]);
        if !is_param {
            methods = self.find_library_methods(ty, ident);
            if methods.as_ref().is_ok_and(|methods| !methods.is_empty()) {
                return methods;
            }
        }
        if let Type::Owned(content) = ty
            && let Ok([_, ..]) = self
                .find_library_methods(&content.get_type(), ident)
                .as_deref()
        {
            // 中のインスタンスのメソッドを使う
            return Ok(vec![]);
        }
        if let Some((tr, func)) = self.find_trait_fn(ty, ident, scope, true)? {
            return Ok(vec![Callee::of_trait(tr.ty(), &func, receiver.clone())]);
        }
        if is_param {
            // どの型の値でも、`System.Object`のメソッドは呼び出せる。型引数の条件に書いたトレイトは、それよりも優先する
            methods = self.find_library_methods(&Type::system_class("Object"), ident);
        }
        methods
    }

    /// .NETのライブラリにある、`ty`型の`ident`という名前のメソッド
    fn find_library_methods(&self, ty: &Type, ident: &str) -> Result<Vec<Callee>, Failure> {
        // `string`などの.NETのメソッドの名前には、`get_Length`のように、必ず大文字がある。
        // トレイトのメソッドを呼び出すだけで、ライブラリを読み込まないようにする
        let is_builtin = !matches!(ty, Type::Class(..) | Type::Enum(..));
        if !ty.is_foreign() || is_builtin && !ident.contains(|c: char| c.is_ascii_uppercase()) {
            return Ok(vec![]);
        }
        let Ok(library) = self.library() else {
            return Ok(vec![]);
        };
        let mut methods = library.find_functions(ty, ident)?;
        methods.retain(|func| !func.is_static);
        if !methods.is_empty() && !is_std(&self.current_mod.borrow()) {
            library.set_used();
        }
        Ok(methods)
    }

    /// `ltype`型と`rtype`型の値を、演算子のトレイト`of_trait`の関数で計算する場合は、その関数。
    /// 言語に組み込まれている型の計算は、言語で決まっている
    pub fn operator_fn(
        &self,
        of_trait: StdTrait,
        ltype: &RRType,
        rtype: &RRType,
    ) -> Option<Callee> {
        if !self.has_operator(&ltype.get_type(), of_trait) {
            return None;
        }
        let tr = self.find_trait(&of_trait.ty())?;
        let of_trait = of_trait.with_args(vec![rtype.clone()]);
        Some(Callee::of_actual_trait(
            &tr,
            &tr.functions[0],
            ltype,
            &of_trait,
        ))
    }

    /// `ltype`型の値を、演算子のトレイト`of_trait`で計算できるか。右辺の型は調べない
    pub fn has_operator(&self, ltype: &Type, of_trait: StdTrait) -> bool {
        let is_builtin = ltype.has_builtin_operator(of_trait)
            || matches!(ltype, Type::Unknown | Type::Never | Type::Ptr(..));
        !is_builtin && {
            let unknown = RRType::new(Type::Unknown);
            self.may_implement(ltype, &of_trait.with_args(vec![unknown]))
        }
    }

    /// `ltype`型の値を、演算子のトレイト`of_trait`で計算する場合の、右辺の型
    pub fn operand_types(&self, ltype: &Type, of_trait: StdTrait) -> Vec<Type> {
        self.other_impls(ltype, &of_trait.ty())
            .into_iter()
            .filter_map(|of_trait| Some(of_trait.type_args().first()?.get_type()))
            .collect()
    }

    /// `path`が指す、`cl`の`index`番目の値を作る関数。型引数の数が誤っている場合は、その説明を返す
    pub fn constructor(
        &self,
        path: &ItemPath,
        cl: &Class,
        index: usize,
    ) -> Result<Callee, Failure> {
        let ty = cl.ty();
        // `Option::<i32>::None`と`None::<i32>`のどちらでも、型の型引数になる
        let args = if cl.newtype.is_some() {
            let unknown = || RRType::new(Type::Unknown);
            self.written_newtype_args(path)?
                .unwrap_or_else(|| cl.generics.iter().map(|_| unknown()).collect())
        } else {
            path.generics_from_end(0)
                .cloned()
                .unwrap_or_else(|| self.owner_args(path, &ty))
        };
        if args.len() != cl.generics.len() {
            return Err(wrong_arity(path.name(), &[cl.generics.len()], args.len()));
        }
        let owner = ty.substitute(TypeArgs {
            of_type: &args,
            of_method: &[],
        });
        Ok(Callee::new(&cl.variant(index).constructor, Some(owner)))
    }

    /// `path`が指す`def`が関数の場合は、その候補。中身がコンパイラにある関数は含まない
    pub fn callees(&self, path: &ItemPath, def: &Def) -> Option<Vec<Callee>> {
        Some(match def {
            Def::Fn(func) => vec![match &func.extends {
                Some(ty) => {
                    let owner = ty.with_type_args(self.owner_args(path, ty));
                    Callee::of_extension(func, &owner)
                }
                None => Callee::new(func, None),
            }],
            Def::Constructor(cl, index) => {
                vec![self.constructor(path, &cl.borrow(), *index).ok()?]
            }
            Def::TraitFn(tr, func, self_ty) => {
                let unknown = || RRType::new(Type::Unknown);
                // `Convert::<i32>::convert`と`S::convert`のどちらでも、書いていないものは、型推論で決める
                let args = match self_ty {
                    Some(_) => None,
                    None => path.generics_from_end(1),
                };
                let self_ty = self_ty.clone().unwrap_or_else(unknown);
                let of_trait = match args {
                    Some(args) => tr.instantiate(&self_ty, args),
                    None => tr.any_ty(),
                };
                vec![Callee::of_actual_trait(tr, func, &self_ty, &of_trait)]
            }
            Def::AssociatedFn(cl, func) => {
                let ty = cl.borrow().ty();
                let args = self.owner_args(path, &ty);
                vec![Callee::new(func, Some(ty.instantiate(&args)))]
            }
            Def::LibraryFn(ty, name) => {
                let args = self.owner_args(path, ty);
                self.library()
                    .unwrap()
                    .find_functions(&ty.instantiate(&args), name)
                    .unwrap()
            }
            _ => return None,
        })
    }

    /// `ty`型のメソッドを、基底クラスも含めて探す
    fn find_method(&self, ty: &Type, ident: &str) -> Option<Rc<Function<'a>>> {
        let def = self.lookup_method(ty, ident)?;
        let copying = |func: &Function| {
            let copying = self.lookup_method(ty, &format!("{}{COPYING_SUFFIX}", func.name));
            copying.filter(|def| def.function().is_some_and(|func| self.copies(ty, func)))
        };
        let def = match def.function() {
            Some(func) if func.has_copying => copying(func).unwrap_or(def),
            _ => def,
        };
        self.reach(&def);
        def.function().cloned()
    }

    /// `ty`型の値の`COPYING_SUFFIX`の付いたメソッド`func`を、使えるか。まだ型が決まっていない場合は、使えることにして、
    /// 型推論が終わってから調べる
    fn copies(&self, ty: &Type, func: &Function) -> bool {
        let args = ty.item_types();
        let args = TypeArgs {
            of_type: &args,
            of_method: &args,
        };
        let copy = StdTrait::Copy.ty();
        let mut bounds = func.bounds.iter();
        bounds.all(|bound| {
            !bound.of_trait.is_type(&copy)
                || self.may_implement(&bound.ty.substitute(args).get_type(), &copy)
        })
    }

    /// `COPYING_SUFFIX`の付いた関数`func`を、代わりに使うことになる、`#[copied]`の関数
    pub fn find_copied_method(&self, func: &Function<'a>) -> Option<Rc<Function<'a>>> {
        let name = func.name.strip_suffix(COPYING_SUFFIX)?;
        let found = match &func.extends {
            Some(ty) => self.find_extension(ty, name).cloned(),
            None => self.classes().iter().find_map(|cl| {
                let cl = cl.borrow();
                let mut functions = cl.impls.iter().flat_map(|im| &im.functions);
                let has_func = functions.any(|other| std::ptr::eq(other.token, func.token));
                has_func.then(|| cl.find_fn(name)).flatten()
            }),
        };
        found.filter(|found| found.has_copying)
    }

    fn lookup_method(&self, ty: &Type, ident: &str) -> Option<Def<'a>> {
        for cl in self.find_classes(ty) {
            let func = cl.borrow().find_fn(ident).filter(|func| !func.is_static);
            if let Some(func) = func {
                return Some(Def::AssociatedFn(cl, func));
            }
        }
        if let Some(func) = self
            .find_extension(ty, ident)
            .filter(|func| !func.is_static)
        {
            return Some(Def::Fn(Rc::clone(func)));
        }
        self.lookup_method(&ty.base()?, ident)
    }

    /// `ty`型のフィールドを、基底クラスも含めて探す。フィールドを持つクラスの型も返す
    pub fn find_field(&self, ty: &Type, ident: &str) -> Option<(Type, Rc<RefCell<Object>>)> {
        if let Type::Tuple(types) = ty {
            let mut fields = tuple_fields(types).into_iter();
            let field = fields.find(|field| field.borrow().name == ident)?;
            return Some((ty.clone(), field));
        }
        let classes = self.find_classes(ty);
        if let Some(field) = classes
            .iter()
            .find_map(|cl| cl.borrow().field.find(ident).map(Rc::clone))
        {
            return Some((ty.clone(), instantiate_field(ty, &field)));
        }
        let find_in_base = || ty.base().and_then(|base| self.find_field(&base, ident));
        // `extern`で宣言したクラスは、継承元の宣言も優先する
        if !classes.is_empty()
            && let Some(found) = find_in_base()
        {
            return Some(found);
        }
        if !matches!(ty, Type::Class(_, Some(_), ..)) {
            return None;
        }
        // 継承先のフィールドが使えない場合に、同じ名前の、継承元のフィールドを使ってはならない
        match self.used_library().ok()?.find_field(ty, ident).ok()? {
            Some((owner, field)) => Some((owner, new_field(field))),
            None => find_in_base(),
        }
    }

    /// `find_field`で見つからないフィールドが、.NETの型にはある場合に、使えない理由を返す
    pub fn explain_field(&self, ty: &Type, ident: &str) -> Option<Failure> {
        self.library().ok()?.find_field(ty, ident).err()
    }

    /// 構造体かタプルのフィールドを、宣言した順に返す。`enum`の場合は、全ての値のフィールドを返す。それ以外の場合は`None`
    pub fn struct_fields(&self, ty: &Type) -> Option<Vec<Rc<RefCell<Object>>>> {
        if let Type::Tuple(types) = ty {
            return Some(tuple_fields(types));
        }
        if let Some(cl) = self.find_class(ty) {
            return Some(
                cl.borrow()
                    .fields()
                    .iter()
                    .map(|field| instantiate_field(ty, field))
                    .collect(),
            );
        }
        let fields = self.library().ok()?.struct_fields(ty)?;
        Some(fields.into_iter().map(new_field).collect())
    }

    /// フィールドのある`enum`の、`name`という名前の値の番号
    pub fn variant_index(&self, ty: &Type, name: &str) -> usize {
        self.find_class(ty)
            .unwrap()
            .borrow()
            .find_variant(name)
            .unwrap()
    }

    /// フィールドのある`enum`の`ty`型の、`name`という名前の値を作る関数
    pub fn variant_constructor(&self, ty: &Type, name: &str) -> Callee {
        let index = self.variant_index(ty, name);
        let cl = self.find_class(ty).unwrap();
        let callee = Callee::new(&cl.borrow().variant(index).constructor, Some(ty.clone()));
        self.reach(&Def::Constructor(cl, index));
        callee
    }

    /// フィールドのある`enum`の、`index`番目の値のフィールド
    pub fn variant_fields(&self, ty: &Type, index: usize) -> Vec<Rc<RefCell<Object>>> {
        let cl = self.find_class(ty).unwrap();
        let cl = cl.borrow();
        cl.variant(index)
            .fields
            .iter()
            .map(|field| instantiate_field(ty, field))
            .collect()
    }

    /// `variant_fields`の値を入れる、ILでのフィールド
    pub fn variant_slots(&self, ty: &Type, index: usize) -> Vec<Rc<RefCell<Object>>> {
        let (_, indexes) = self.find_class(ty).unwrap().borrow().slots();
        let rename = |(field, slot): (Rc<RefCell<Object>>, &usize)| {
            let field = Object {
                name: slot_name(*slot),
                ..field.borrow().clone()
            };
            Rc::new(RefCell::new(field))
        };
        self.variant_fields(ty, index)
            .into_iter()
            .zip(&indexes[index])
            .map(rename)
            .collect()
    }

    /// プログラムで定義した`enum`の、値の名前。`enum`ではない場合は空になる
    pub fn variant_names(&self, ty: &Type) -> Vec<String> {
        if let Some(ed) = self.find_enum(ty) {
            return ed.fields.iter().map(|field| field.name.clone()).collect();
        }
        self.find_class(ty)
            .iter()
            .flat_map(|cl| cl.borrow().variants.clone().unwrap_or_default())
            .map(|variant| variant.name)
            .collect()
    }

    /// `ty`型の、型引数の宣言
    pub fn generics(&self, ty: &Type) -> Vec<GenericParam> {
        match self.find_class(ty) {
            Some(cl) => cl
                .borrow()
                .generics
                .iter()
                .map(|param| GenericParam::any(&param.name))
                .collect(),
            None => self
                .library()
                .map(|library| library.generics(ty))
                .unwrap_or_default(),
        }
    }

    /// `extern`の外で宣言した`ident`メソッドが、型検査をしているモジュールから見えるか
    pub fn is_method_visible(&self, ty: &Type, ident: &str) -> bool {
        let def = self.lookup_method(ty, ident);
        let func = def.as_ref().and_then(Def::function);
        func.is_none_or(|func| func.vis.is_visible_from(&self.current_mod.borrow()))
    }
}
