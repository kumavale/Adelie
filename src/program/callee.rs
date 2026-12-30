//! 呼び出す関数

use crate::program::argument::{Arrangement, ParamDecl};
use crate::program::assoc::is_assoc_name;
use crate::program::class::LangType;
use crate::program::function::{Function, FunctionId};
use crate::program::il_types::{il_type_args, il_types};
use crate::program::traits::send::{calls_on_thread, into_sent};
use crate::program::traits::{Bound, TraitDef, extension_args, interface_head};
use crate::program::types::{RRType, RefKind, Type, TypeArgs, TypeParam};
use crate::standard::{STD_MODULE, is_std};
use crate::syntax::ast::CONSTRUCTOR;
use std::cell::{Cell, RefCell};
use std::rc::Rc;

/// デリゲートの値を呼び出すメソッドの名前
pub const DELEGATE_METHOD: &str = "Invoke";

/// 可変長引数の渡し方。最後の仮引数は、.NETの関数では配列、Adelieの関数では`Vec`になっている
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Variadic {
    /// 可変長引数ではない
    No,
    /// 配列か`Vec`を渡す
    Packed,
    /// 要素を並べて渡す
    Expanded,
}

/// ジェネリックな型や関数の、型引数の宣言
#[derive(Clone, Debug, PartialEq)]
pub struct GenericParam {
    pub name: String,
    /// 参照型でなければならないか
    pub needs_reference: bool,
    /// 値型でなければならないか
    pub needs_value: bool,
    /// 引数を受け取らないコンストラクタが必要か
    pub needs_ctor: bool,
    /// 継承か実装をしていなければならない型
    pub bases: Vec<RRType>,
}

impl GenericParam {
    /// どの型でもよい型引数
    pub fn any(name: &str) -> Self {
        GenericParam {
            name: name.to_string(),
            needs_reference: false,
            needs_value: false,
            needs_ctor: false,
            bases: vec![],
        }
    }
}

/// ジェネリックな型に属する関数や、ジェネリックな関数の宣言。型引数は`Type::Param`になっている
#[derive(Clone, Debug, PartialEq)]
pub struct Signature {
    pub params: Vec<RRType>,
    pub rettype: RRType,
    /// 関数の型引数
    pub generics: Vec<GenericParam>,
    /// 型引数が満たさなければならない条件
    pub bounds: Vec<Bound>,
}

/// 呼び出す関数
#[derive(Clone, Debug, PartialEq)]
pub struct Callee {
    /// 関数がある型。型に属さない場合と、`Callee::delegate`の場合は`None`
    pub owner: Option<Type>,
    /// ILでの名前
    pub name: String,
    /// 仮引数の型。`self`と、呼び出した場所を受け取る仮引数は含まない
    pub params: Vec<RRType>,
    /// 仮引数の名前と既定値。引数に名前を書けない関数では、空になっている
    pub decls: Rc<[ParamDecl]>,
    /// 引数に名前を書いた場合と、省略した場合の、引数の渡し方。型検査で決まる
    pub arrangement: Option<Arrangement>,
    /// 最後の仮引数で、呼び出した場所を受け取るか
    pub takes_location: bool,
    pub rettype: RRType,
    /// 型引数を実際の型に置き換える前の宣言。型引数がない場合は`None`
    pub declared: Option<Rc<Signature>>,
    /// 関数の型引数。型推論で決まるまでは`Type::Unknown`になる
    pub type_args: Vec<RRType>,
    /// ILで、`Signature::bounds`のそれぞれの実装を表す型。コード生成で決まる
    pub witnesses: Vec<RRType>,
    /// トレイトの関数の場合は、そのトレイト。`type_args`は、`Self`、トレイトの型引数、関連型、関数の型引数の順番になる
    pub of_trait: Option<Type>,
    pub variadic: Variadic,
    pub is_static: bool,
    pub is_ctor: bool,
    /// `&mut self`を受け取るメソッドか
    pub takes_mut_self: bool,
    /// `&`のない`self`を受け取るメソッドの場合は、宣言での`self`の型
    pub self_value: Option<RRType>,
    /// `Function::extends`のある関数の場合は、宣言での型
    pub extends: Option<Type>,
    /// `type_args`の始めにある、`extends`の型の`impl`の型引数の数
    pub impl_params: usize,
    /// 関数の宣言。.NETの関数などの、宣言がないものは`None`
    pub function: Option<FunctionId>,
    /// 標準ライブラリの関数で、本体が`std.il`にあるか
    pub is_external: bool,
    /// `Vec::new`のように、中身がコンパイラにある型の値を作る関数の場合は、その型
    pub lang: Option<LangType>,
    /// 値を作る時にだけ設定できる、C#の`init`のプロパティに書き込むメソッドの場合は、その印になる型。
    /// ILでは、戻り値の型に付ける
    pub init: Option<Type>,
}

/// 条件のある関数の呼び出し
pub struct Projection {
    pub callee: Callee,
    /// 条件にある関連型が、全て決まったか
    pub is_decided: Cell<bool>,
}

/// `?`で、`from`型のエラーを、関数のエラーの`to`型で返す方法
pub struct Conversion {
    pub from: RRType,
    pub to: RRType,
    pub is_decided: Cell<bool>,
    /// 変換する`From::from`。同じ型の場合と、変換できない場合は`None`
    pub callee: CalleeCell,
}

/// 型検査で決まった、呼び出す関数。型検査とコード生成には、複製した式を渡すので、`Rc`で共有する
pub type CalleeCell = Rc<RefCell<Option<Callee>>>;

/// `Box`の中身のメソッドかフィールドを使う場合に、その前にある式に付ける`*`の数。型検査で決まる
pub type Derefs = Rc<Cell<usize>>;

impl Callee {
    pub fn new(func: &Function, owner: Option<Type>) -> Self {
        let (locations, params): (Vec<_>, Vec<_>) = func
            .params()
            .into_iter()
            .partition(|param| param.borrow().is_caller_location);
        // `extern`の中の関数の型は、.NETの関数の宣言を表す
        let is_foreign =
            func.extends.is_none() && matches!(owner, Some(Type::Class(_, Some(_), ..)));
        let convert = |ty: &RRType| {
            if is_foreign {
                RRType::new(ty.get_type().into_foreign())
            } else {
                ty.clone()
            }
        };
        let is_sent = is_foreign && owner.as_ref().is_some_and(calls_on_thread);
        let decls = params.iter().map(|param| ParamDecl::new(&param.borrow()));
        let decls = decls.collect();
        let params = params.iter().map(|param| {
            let ty = convert(&param.borrow().ty);
            if is_sent {
                RRType::new(into_sent(ty.get_type()))
            } else {
                ty
            }
        });
        let params = params.collect::<Vec<_>>();
        let rettype = convert(&func.rettype);
        let is_generic = !func.generics.is_empty()
            || !func.bounds.is_empty()
            || owner
                .as_ref()
                .is_some_and(|owner| !owner.type_args().is_empty());
        let declared = is_generic.then(|| {
            Rc::new(Signature {
                params: params.iter().map(RRType::to_declared).collect(),
                rettype: rettype.to_declared(),
                generics: func
                    .generics
                    .iter()
                    .map(|param| GenericParam::any(&param.name))
                    .collect(),
                bounds: func.bounds.clone(),
            })
        });
        let callee = Callee {
            name: if owner.is_some() && func.extends.is_none() {
                func.name.clone()
            } else {
                func.il_name()
            },
            owner,
            params,
            decls,
            arrangement: None,
            takes_location: !locations.is_empty(),
            rettype,
            declared,
            type_args: vec![],
            witnesses: vec![],
            of_trait: None,
            variadic: if func.is_variadic {
                Variadic::Packed
            } else {
                Variadic::No
            },
            is_static: func.is_static,
            is_ctor: func.is_ctor,
            takes_mut_self: func.takes_mut_self(),
            self_value: func.self_value().map(|ty| ty.to_declared()),
            extends: (func.extends.clone()).map(|ty| RRType::new(ty).to_declared().get_type()),
            impl_params: func.impl_params,
            function: Some(FunctionId::new(func)),
            is_external: func.is_external(),
            lang: None,
            init: None,
        };
        callee.instantiate(
            func.generics
                .iter()
                .map(|_| RRType::new(Type::Unknown))
                .collect(),
        )
    }

    /// トレイトの関数。`self_ty`は`Self`が表す型
    pub fn of_trait(of_trait: Type, func: &Function, self_ty: RRType) -> Self {
        let mut callee = Callee::new(func, None);
        callee.name = func.name.clone();
        callee.of_trait = Some(of_trait);
        let type_args = [vec![self_ty], callee.type_args.split_off(1)].concat();
        callee.instantiate(type_args)
    }

    /// 型引数の決まっているトレイト`actual`の関数。`self_ty`は`Self`が表す型
    pub fn of_actual_trait(
        tr: &TraitDef,
        func: &Function,
        self_ty: &RRType,
        actual: &Type,
    ) -> Self {
        let callee = Callee::of_trait(tr.ty(), func, self_ty.clone());
        let mut type_args = interface_head(self_ty, actual);
        type_args.extend_from_slice(&callee.type_args[type_args.len()..]);
        callee.instantiate(type_args)
    }

    /// `v.into_iter()`のように、`Vec`か配列の値を使うメソッド。`func`は、`Vec`か配列を1つ目の引数で受け取る関数
    pub fn of_elements(func: &Function, item_ty: &RRType) -> Self {
        let mut callee = Callee::new(func, None).instantiate(vec![item_ty.clone()]);
        let declared = Rc::make_mut(callee.declared.as_mut().unwrap());
        callee.self_value = Some(declared.params.remove(0));
        callee.params.remove(0);
        callee.decls = callee.decls[1..].into();
        callee.is_static = false;
        callee
    }

    /// 中身がコンパイラにある型の値を作る、`name`という名前の関数。`ty`は作る値の型
    pub fn lang(lang: LangType, name: &str, ty: Type) -> Self {
        Callee {
            name: name.to_string(),
            lang: Some(lang),
            ..Callee::constructor(ty)
        }
    }

    /// 引数を受け取らずに、`ty`型の値を作る関数
    pub fn constructor(ty: Type) -> Self {
        Callee {
            owner: None,
            name: CONSTRUCTOR.to_string(),
            params: vec![],
            decls: Rc::from([]),
            arrangement: None,
            takes_location: false,
            rettype: RRType::new(ty),
            declared: None,
            type_args: vec![],
            witnesses: vec![],
            of_trait: None,
            variadic: Variadic::No,
            is_static: true,
            is_ctor: true,
            takes_mut_self: false,
            self_value: None,
            extends: None,
            impl_params: 0,
            function: None,
            is_external: false,
            lang: None,
            init: None,
        }
    }

    /// `fn`型か、まだデリゲートの型が決まっていない値の呼び出し
    pub fn delegate(params: Vec<RRType>, rettype: RRType) -> Self {
        Callee {
            owner: None,
            name: DELEGATE_METHOD.to_string(),
            params,
            decls: Rc::from([]),
            arrangement: None,
            takes_location: false,
            rettype,
            declared: None,
            type_args: vec![],
            witnesses: vec![],
            of_trait: None,
            variadic: Variadic::No,
            is_static: false,
            is_ctor: false,
            takes_mut_self: false,
            self_value: None,
            extends: None,
            impl_params: 0,
            function: None,
            is_external: false,
            lang: None,
            init: None,
        }
    }

    /// `Function::extends`のある関数か
    pub fn is_extension(&self) -> bool {
        self.extends.is_some()
    }

    /// 引数のクロージャを、関数が終わった後も使えるように、分からない場所に入れることがあるか。
    /// 標準ライブラリの関数は、結果か引数にしか入れないか、`fn() + Send`型で受け取る
    pub fn may_keep(&self) -> bool {
        let is_std = (self.name.strip_prefix(STD_MODULE)).is_some_and(|rest| rest.starts_with('.'))
            || match &self.owner {
                Some(Type::Class(_, None, path, ..) | Type::Enum(None, path, _)) => is_std(path),
                // 言語に組み込まれている型のメソッドは、標準ライブラリにしかない
                _ => self.is_extension(),
            }
            || matches!(&self.of_trait, Some(Type::Trait(path, ..)) if is_std(path));
        // `Some(f)`など
        let is_variant = self.is_ctor && !self.is_foreign();
        !is_std && !is_variant
    }

    /// `ty`型の、`Function::extends`のある関数。`impl`の型引数は、`ty`から決める。
    /// `owner`は`impl`の対象の型になるので、`ty`に決まっていない部分がある場合は、呼び出す時に、同じ型にする
    pub fn of_extension(func: &Function, ty: &Type) -> Self {
        let extended = func.extends.as_ref().unwrap();
        let args = extension_args(extended, ty, func.impl_params);
        let owner = match extended {
            Type::Vec(_) | Type::Array(..) => ty.clone(),
            extended => extended.substitute(TypeArgs {
                of_type: &[],
                of_method: &args,
            }),
        };
        let mut callee = Callee::new(func, Some(owner));
        let own_args = callee.type_args.split_off(func.impl_params);
        callee.instantiate([args, own_args].concat())
    }

    /// .NETの関数か。標準ライブラリで加えたメソッドと、`Vec`のように、この言語の型として使うもののメソッドは含まない
    pub fn is_foreign(&self) -> bool {
        !self.is_extension()
            && self.of_trait.is_none()
            && self.owner.as_ref().is_some_and(|owner| {
                matches!(owner, Type::Class(_, Some(_), ..)) || owner.dotnet_name().is_some()
            })
    }

    /// `param`型の仮引数に、値の代わりに、参照先のアドレスを渡すか。.NETの関数の`in`の引数は、ILでは`&T`ではなく`T&`になる
    pub fn takes_address(&self, param: &Type) -> bool {
        self.is_foreign() && matches!(param, Type::Ptr(RefKind::Shared, _))
    }

    /// `arg`型の値を`param`型の仮引数に渡す時の型。.NETの関数は、値を所有する型ではなく、所有しない型で受け取る
    pub fn passed_type(&self, param: &Type, arg: &RRType) -> RRType {
        if !self.is_foreign() || matches!(param, Type::Owned(_) | Type::Ptr(..)) {
            return arg.clone();
        }
        let content = arg.clone().auto_deref();
        match content.get_type() {
            Type::Owned(ty) => ty,
            Type::Class(kind, ..) if kind.is_disposable() => content,
            _ => arg.clone(),
        }
    }

    /// `i`番目の引数に、値を所有する`arg`型の値を渡すと、.NETに所有権が移るか
    pub fn hands_over(&self, i: usize, arg: &Type) -> bool {
        matches!(arg, Type::Owned(_))
            && self.param(i).is_some_and(|param| {
                self.is_foreign() && !matches!(param.get_type(), Type::Owned(_) | Type::Ptr(..))
            })
    }

    /// デリゲートの値を呼び出すメソッドか
    pub fn is_delegate(&self) -> bool {
        !self.is_static && self.name == DELEGATE_METHOD
    }

    pub fn has_same_signature(&self, other: &Callee) -> bool {
        self.is_static == other.is_static
            && self.type_args.len() == other.type_args.len()
            && self.params == other.params
    }

    /// 仮引数と戻り値の型を、関数の型引数を`type_args`に置き換えたものにする
    pub fn instantiate(mut self, type_args: Vec<RRType>) -> Self {
        if let Some(declared) = &self.declared {
            let of_type = self
                .owner
                .as_ref()
                .map(|owner| owner.type_args())
                .unwrap_or_default();
            let args = TypeArgs {
                of_type: &of_type,
                of_method: &type_args,
            };
            self.params = declared
                .params
                .iter()
                .map(|ty| ty.substitute(args))
                .collect();
            if !self.is_ctor {
                self.rettype = declared.rettype.substitute(args);
            }
            self.type_args = type_args;
        }
        self
    }

    /// `f::<i32>()`のように、呼び出す場所に書ける型引数か。トレイトの`Self`、トレイトの型引数、関連型、`v.iter()`の
    /// 要素の型は書けない
    fn is_explicit(&self) -> impl Iterator<Item = bool> {
        let of_self = match &self.of_trait {
            Some(of_trait) => 1 + of_trait.type_args().len(),
            None if self.owner.is_none() && self.self_value.is_some() => 1,
            None => self.impl_params,
        };
        self.declared
            .iter()
            .flat_map(|declared| &declared.generics)
            .enumerate()
            .map(move |(i, param)| i >= of_self && !is_assoc_name(&param.name))
    }

    /// `f::<i32>()`のように、呼び出す場所に書ける型引数の数
    pub fn arity(&self) -> usize {
        self.is_explicit()
            .filter(|is_explicit| *is_explicit)
            .count()
    }

    /// 呼び出す場所に書いた型引数を使う
    pub fn specify(self, args: &[RRType]) -> Self {
        let mut args = args.iter().peekable();
        let type_args = self.type_args.iter().zip(self.is_explicit());
        let type_args = type_args
            .map(|(ty, is_explicit)| args.next_if(|_| is_explicit).unwrap_or(ty).clone())
            .collect();
        self.instantiate(type_args)
    }

    /// トレイトの関数の場合は、トレイトのインターフェイスに渡す型引数。`Self`、トレイトの型引数、関連型の順番になる
    pub fn trait_args(&self) -> &[RRType] {
        let count = self
            .declared
            .as_ref()
            .filter(|_| self.of_trait.is_some())
            .map_or(0, |declared| declared.bounds[0].trait_args().len());
        &self.type_args[..count]
    }

    /// トレイトの関数の場合は、型引数を実際の型に置き換えたトレイト
    pub fn actual_trait(&self) -> Option<Type> {
        let args = TypeArgs {
            of_type: &[],
            of_method: &self.type_args,
        };
        self.of_trait
            .as_ref()
            .map(|of_trait| of_trait.substitute(args))
    }

    /// ILで、関数の名前の後ろに書く型引数
    pub fn to_il_type_args(&self) -> String {
        // トレイトの場合は、`Self`とトレイトの型引数と関連型と、`Self`の実装は、関数の型引数ではない
        let begin = self.of_trait.is_some() as usize;
        il_type_args(
            &[
                &self.type_args[self.trait_args().len()..],
                &self.witnesses[begin..],
            ]
            .concat(),
        )
    }

    /// ILでの仮引数の型。型引数は、番号で表す
    pub fn to_il_params(&self) -> Vec<String> {
        let params = self
            .declared
            .as_ref()
            .map_or(&self.params, |declared| &declared.params);
        if self.is_foreign() {
            return params
                .iter()
                .map(|ty| ty.get_type().to_il_address())
                .collect();
        }
        let location = self.takes_location.then(|| RRType::new(Type::String));
        il_types(
            &self
                .self_value
                .iter()
                .chain(&location)
                .chain(params)
                .cloned()
                .collect::<Vec<_>>(),
        )
    }

    /// ILでの戻り値の型。型引数は、番号で表す
    pub fn to_il_rettype(&self) -> String {
        let rettype = self
            .declared
            .as_ref()
            .map_or(&self.rettype, |declared| &declared.rettype)
            .get_type()
            .to_il_rettype();
        match &self.init {
            Some(init) => format!("{rettype} modreq({})", init.to_il_owner()),
            None => rettype,
        }
    }

    /// 呼び出した後で、スタックに戻り値が残るか。戻り値の型引数が`()`になった場合は、`()`型の値が残る
    pub fn returns_value(&self) -> bool {
        self.declared
            .as_ref()
            .map_or(&self.rettype, |declared| &declared.rettype)
            .get_type()
            .has_value()
    }

    /// 可変長引数の、要素を並べて渡す部分の始まりと、要素の型。配列か`Vec`を渡す場合は`None`
    pub fn expanded(&self) -> Option<(usize, RRType)> {
        self.expand(&self.params)
    }

    fn expand(&self, params: &[RRType]) -> Option<(usize, RRType)> {
        let (Type::ForeignArray(ty) | Type::Vec(ty)) = params
            .last()
            .filter(|_| self.variadic == Variadic::Expanded)?
            .get_type()
        else {
            return None;
        };
        Some((params.len() - 1, ty))
    }

    /// 可変長引数を`Vec`で受け取る、Adelieの関数の場合は、その要素の型
    pub fn variadic_item(&self) -> Option<Type> {
        match self.params.last()?.get_type() {
            Type::Vec(ty) if self.variadic != Variadic::No => Some(ty.get_type()),
            _ => None,
        }
    }

    /// `argc`個の引数を渡せるか
    pub fn accepts_argc(&self, argc: usize) -> bool {
        self.expanded()
            .map_or(argc == self.params.len(), |(begin, _)| argc >= begin)
    }

    /// `i`番目の引数を渡す仮引数の型
    pub fn param(&self, i: usize) -> Option<RRType> {
        self.param_in(&self.params, i)
    }

    /// `i`番目の引数を渡す仮引数の、型引数を置き換える前の型
    pub fn declared_param(&self, i: usize) -> Option<RRType> {
        self.param_in(&self.declared.as_ref()?.params, i)
    }

    fn param_in(&self, params: &[RRType], i: usize) -> Option<RRType> {
        if let Some(arrangement) = &self.arrangement {
            return params.get(arrangement.target(i)?).cloned();
        }
        match self.expand(params) {
            Some((begin, ty)) if i >= begin => Some(ty),
            _ => params.get(i).cloned(),
        }
    }

    /// `x.f()`の`x`を受け取る、メソッドか
    pub fn receives_self(&self) -> bool {
        !self.is_static && !self.is_ctor && !self.is_delegate()
    }

    /// 型引数を置き換える前の、`self`の型。`&self`の場合も、`&`は含まない。`self`を受け取らない場合は`None`
    pub fn declared_self(&self) -> Option<Type> {
        let param = |index, is_method| {
            RRType::new(Type::Param(TypeParam {
                name: String::new(),
                index,
                is_method,
            }))
        };
        if self.is_static {
            return None;
        }
        if self.of_trait.is_some() {
            return Some(param(0, true).get_type());
        }
        if let Some(ty) = &self.self_value {
            return Some(ty.get_type());
        }
        // 標準ライブラリに書いてあるメソッド
        if let Some(ty) = &self.extends {
            return Some(ty.clone());
        }
        Some(match self.owner.as_ref()? {
            Type::Class(kind, dll, path, name, base, args) => {
                let args = (0..args.len()).map(|i| param(i, false)).collect();
                Type::Class(
                    kind.clone(),
                    dll.clone(),
                    path.clone(),
                    name.clone(),
                    base.clone(),
                    args,
                )
            }
            // `List<T>`のメソッド
            Type::Vec(_) => Type::Vec(param(0, false)),
            ty => ty.clone(),
        })
    }

    /// 型引数を置き換える前の、結果の型
    pub fn declared_result(&self) -> RRType {
        let declared = self.declared.as_ref().filter(|_| !self.is_ctor);
        declared
            .map_or(&self.rettype, |declared| &declared.rettype)
            .clone()
    }

    /// 呼び出した結果の型
    pub fn result_type(&self) -> RRType {
        match self.rettype.get_type() {
            Type::ForeignArray(ty) => RRType::new(Type::Vec(ty)),
            Type::Action(kind, params) => {
                RRType::new(Type::Fn(kind, params, RRType::new(Type::Unit)))
            }
            _ => self.rettype.clone(),
        }
    }
}
