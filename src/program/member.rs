//! 型の名前から、その型の関数やフィールドを探す

use crate::program::Program;
use crate::program::callee::{Callee, GenericParam};
use crate::program::class::{Class, ClassKind, EnumDef, Impl, slot_name};
use crate::program::function::Function;
use crate::program::library::member::Field;
use crate::program::object::{FindSymbol, Object, ObjectKind};
use crate::program::resolve::{Def, wrong_arity};
use crate::program::types::{RRType, Type, TypeArgs, TypeParam};
use crate::syntax::ast::Path as ItemPath;
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// `library/std/rt.ad`の`vec`モジュールにある、`Vec`のメソッド
pub const VEC_METHODS: [&str; 5] = ["pop", "insert", "remove", "truncate", "clear"];

/// 式の値として使った、クロージャか関数
#[derive(Clone)]
pub struct Callable {
    /// デリゲートの型。変数や引数に入れる時に決まる。それまでは`Type::Closure`になる
    pub ty: RRType,
    pub is_function: bool,
    pub token: Vec<Token>,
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

/// .NETの型のフィールド
fn new_field(Field { name, ty, declared }: Field) -> Rc<RefCell<Object>> {
    let mut obj = Object::new(name, 0, ObjectKind::Field, ty, true);
    obj.declared = Some(declared);
    Rc::new(RefCell::new(obj))
}

impl<'a> Program<'a> {
    /// `ty`型の定義
    fn find_classes(&self, ty: &Type) -> Vec<Rc<RefCell<Class<'a>>>> {
        match ty {
            // 同じ.NETの型の一部を、別々のモジュールに書いてもよい
            Type::Class(_, Some(_), path, name, ..) => self
                .foreign_classes
                .iter()
                .filter(|cl| cl.borrow().path == *path && cl.borrow().name == *name)
                .map(Rc::clone)
                .collect(),
            Type::Class(_, None, path, name, ..) => self
                .find_namespace(path)
                .and_then(|ns| ns.borrow().find_class(name))
                .into_iter()
                .collect(),
            _ => vec![],
        }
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

    /// `VEC_METHODS`のメソッド`ident`。`Vec`を1つ目の引数で受け取る。`ty`は、要素の型
    pub fn vec_method(&self, ident: &str, ty: &RRType) -> Callee {
        self.runtime_callee(&format!("vec::{ident}"), vec![ty.clone()])
    }

    /// `ty`型の`impl`にある、`ident`という名前のメソッド
    pub fn find_own_method(&self, ty: &Type, ident: &str) -> Option<Callee> {
        let func = self.find_method(ty, ident)?;
        let owner = func.extends.clone().unwrap_or_else(|| ty.clone());
        Some(Callee::new(&func, Some(owner)))
    }

    /// `receiver`型の値で呼び出せる、`ident`という名前のメソッド。`impl`、`scope`で使えるトレイト、.NETのライブラリの順番に探す。
    /// メソッドはあるが使えない場合は、その理由を返す
    pub fn find_methods(
        &self,
        receiver: &RRType,
        ident: &str,
        scope: &[String],
    ) -> Result<Vec<Callee>, String> {
        let ty = &receiver.get_type();
        if let Some(callee) = self.find_own_method(ty, ident) {
            return Ok(vec![callee]);
        }
        if let Some(item_ty) = ty.element()
            && let "iter" | "into_iter" = ident
        {
            // 型引数を受け取る型のメソッドは、まだ標準ライブラリに書けない
            let name = match ty {
                Type::Array(..) => "array::into_iter",
                _ => "vec::into_iter",
            };
            return Ok(vec![Callee::into_iter(
                &self.runtime_fn(name),
                &item_ty,
                ident == "iter",
            )]);
        }
        if let Some((tr, func)) = self.find_trait_fn(ty, ident, scope, true)? {
            return Ok(vec![Callee::of_trait(tr.ty(), &func, receiver.clone())]);
        }
        // どの型の値でも、`System.Object`のメソッドは呼び出せる
        let ty = if matches!(ty, Type::Param(_)) {
            &Type::system_class("Object")
        } else {
            ty
        };
        let Ok(library) = (if ty.is_foreign() {
            self.used_library()
        } else {
            Err("")
        }) else {
            return Ok(vec![]);
        };
        Ok(library
            .find_functions(ty, ident)?
            .into_iter()
            .filter(|func| !func.is_static)
            .collect())
    }

    /// `path`が、`owner`型に属するものを指す場合の、`owner`型の型引数。書いていない場合は、型推論で決める
    pub fn owner_args(path: &ItemPath, owner: &Type) -> Vec<RRType> {
        let inferred = || {
            std::iter::repeat_with(|| RRType::new(Type::Unknown))
                .take(owner.arity())
                .collect()
        };
        path.generics_from_end(1).cloned().unwrap_or_else(inferred)
    }

    /// `path`が指す、`cl`の`index`番目の値を作る関数。型引数の数が誤っている場合は、その説明を返す
    pub fn constructor(path: &ItemPath, cl: &Class, index: usize) -> Result<Callee, String> {
        let ty = cl.ty();
        // `Option::<i32>::None`と`None::<i32>`のどちらでも、型の型引数になる
        let args = path
            .generics_from_end(0)
            .cloned()
            .unwrap_or_else(|| Self::owner_args(path, &ty));
        if args.len() != cl.generics.len() {
            return Err(wrong_arity(path.name(), &[cl.generics.len()], args.len()));
        }
        let owner = ty.substitute(TypeArgs {
            of_type: &args,
            of_method: &[],
        });
        Ok(Callee::new(
            &cl.variants.as_ref().unwrap()[index].constructor,
            Some(owner),
        ))
    }

    /// `path`が指す`def`が関数の場合は、その候補。中身がコンパイラにある関数は含まない
    pub fn callees(&self, path: &ItemPath, def: &Def) -> Option<Vec<Callee>> {
        Some(match def {
            Def::Fn(func) => vec![Callee::new(func, func.extends.clone())],
            Def::Constructor(cl, index) => {
                vec![Self::constructor(path, &cl.borrow(), *index).ok()?]
            }
            Def::TraitFn(tr, func, self_ty) => {
                let self_ty = self_ty
                    .clone()
                    .unwrap_or_else(|| RRType::new(Type::Unknown));
                vec![Callee::of_trait(tr.ty(), func, self_ty)]
            }
            Def::AssociatedFn(cl, func) => {
                let ty = cl.borrow().ty();
                let args = Self::owner_args(path, &ty);
                vec![Callee::new(func, Some(ty.instantiate(&args)))]
            }
            Def::LibraryFn(ty, name) => {
                let args = Self::owner_args(path, ty);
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
        for cl in self.find_classes(ty) {
            let func = cl.borrow().find_fn(ident).filter(|func| !func.is_static);
            if let Some(func) = func {
                self.reach(&Def::AssociatedFn(cl, Rc::clone(&func)));
                return Some(func);
            }
        }
        if let Some(func) = self
            .find_extension(ty, ident)
            .filter(|func| !func.is_static)
        {
            self.reach(&Def::Fn(Rc::clone(func)));
            return Some(Rc::clone(func));
        }
        self.find_method(&ty.base()?, ident)
    }

    /// `enum`か、言語に組み込まれている型の`impl`にある、`ident`という名前の関数を探す
    pub fn find_extension(&self, ty: &Type, ident: &str) -> Option<&Rc<Function<'a>>> {
        let name = ty.dotnet_name();
        let is_extended = |im: &&Impl| {
            let self_ty = im.self_ty.get_type();
            // まだ決まっていない数値リテラルの型は、`i32`や`f64`として扱う
            if name.is_some() {
                self_ty.dotnet_name() == name
            } else {
                self_ty == *ty
            }
        };
        self.extensions
            .iter()
            .filter(is_extended)
            .find_map(|im| im.functions.find(ident))
    }

    /// `ty`型のフィールドを、基底クラスも含めて探す。フィールドを持つクラスの型も返す
    pub fn find_field(&self, ty: &Type, ident: &str) -> Option<(Type, Rc<RefCell<Object>>)> {
        if let Type::Tuple(types) = ty {
            let mut fields = tuple_fields(types).into_iter();
            let field = fields.find(|field| field.borrow().name == ident)?;
            return Some((ty.clone(), field));
        }
        if let Some(field) = self
            .find_classes(ty)
            .iter()
            .find_map(|cl| cl.borrow().field.find(ident).map(Rc::clone))
        {
            return Some((ty.clone(), instantiate_field(ty, &field)));
        }
        if let Some(found) = ty.base().and_then(|base| self.find_field(&base, ident)) {
            return Some(found);
        }
        if !matches!(ty, Type::Class(_, Some(_), ..)) {
            return None;
        }
        let (owner, field) = self.used_library().ok()?.find_field(ty, ident)?;
        Some((owner, new_field(field)))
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
        let callee = Callee::new(
            &cl.borrow().variants.as_ref().unwrap()[index].constructor,
            Some(ty.clone()),
        );
        self.reach(&Def::Constructor(cl, index));
        callee
    }

    /// フィールドのある`enum`の、`index`番目の値のフィールド
    pub fn variant_fields(&self, ty: &Type, index: usize) -> Vec<Rc<RefCell<Object>>> {
        let cl = self.find_class(ty).unwrap();
        let cl = cl.borrow();
        cl.variants.as_ref().unwrap()[index]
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

    /// `ty`型の値の中に、同じ構造体の値が直接入るか。型引数は区別しない
    pub fn embeds_itself(&self, ty: &Type) -> bool {
        self.field_types(ty)
            .iter()
            .any(|field| self.embeds(field, ty, &mut vec![]))
    }

    /// プログラムで定義した構造体のフィールドの型。型引数は、宣言のまま
    fn field_types(&self, ty: &Type) -> Vec<Type> {
        let Some(cl) = self
            .find_class(ty)
            .filter(|_| matches!(ty, Type::Class(_, None, ..)))
        else {
            return vec![];
        };
        cl.borrow()
            .fields()
            .iter()
            .map(|field| field.borrow().ty.get_type())
            .collect()
    }

    /// `ty`型の値の中に、`target`の構造体の値が直接入るか。`visited`は、既にフィールドを調べた型
    fn embeds(&self, ty: &Type, target: &Type, visited: &mut Vec<Type>) -> bool {
        if ty.is_same_definition(target) {
            return true;
        }
        if !visited.iter().any(|other| other.is_same_definition(ty)) {
            visited.push(ty.clone());
            if self
                .field_types(ty)
                .iter()
                .any(|field| self.embeds(field, target, visited))
            {
                return true;
            }
        }
        // `Pair<T, U>`のように、型引数の値が中に入ることもある
        let is_tuple = matches!(ty, Type::Tuple(_));
        ty.type_args().iter().enumerate().any(|(i, arg)| {
            (is_tuple || self.embeds_param(ty, i, &mut vec![]))
                && self.embeds(&arg.get_type(), target, visited)
        })
    }

    /// `ty`の構造体の値の中に、`index`番目の型引数の値が直接入るか
    fn embeds_param(&self, ty: &Type, index: usize, visited: &mut Vec<(Type, usize)>) -> bool {
        if visited
            .iter()
            .any(|(other, i)| other.is_same_definition(ty) && *i == index)
        {
            return false;
        }
        visited.push((ty.clone(), index));
        self.field_types(ty)
            .iter()
            .any(|field| self.contains_param(field, index, visited))
    }

    /// `ty`型の値の中に、`index`番目の型引数の値が直接入るか
    fn contains_param(&self, ty: &Type, index: usize, visited: &mut Vec<(Type, usize)>) -> bool {
        match ty {
            Type::Param(param) => param.index == index,
            Type::Tuple(types) => types
                .iter()
                .any(|ty| self.contains_param(&ty.get_type(), index, visited)),
            Type::Class(ClassKind::Struct, None, .., args) => {
                args.iter().enumerate().any(|(i, arg)| {
                    self.contains_param(&arg.get_type(), index, visited)
                        && self.embeds_param(ty, i, visited)
                })
            }
            _ => false,
        }
    }

    /// `extern`の外で宣言した`ident`メソッドが、型検査をしているモジュールから見えるか
    pub fn is_method_visible(&self, ty: &Type, ident: &str) -> bool {
        self.find_method(ty, ident)
            .is_none_or(|func| func.vis.is_visible_from(&self.current_mod.borrow()))
    }
}
