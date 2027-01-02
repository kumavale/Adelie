//! トレイトの宣言と実装。
//!
//! ILでは、トレイトは`Self`を型引数とするインターフェイス、`impl`はそれを実装する空の構造体になる。
//! `T: Show`という条件のある関数は、`T`の`impl`の構造体を、見えない型引数として受け取る。
//! トレイトの型引数と関連型は、インターフェイスの、`Self`の次の型引数になる

mod check;
pub mod dynamic;
pub mod index;
mod possible;
pub mod search;
pub mod send;
pub mod suggest;

use crate::error::Place;
use crate::program::assoc::{AssocItem, AssocType};
use crate::program::class::ClassKind;
use crate::program::function::Function;
use crate::program::il_types::il_name;
use crate::program::namespace::Visibility;
use crate::program::object::FindSymbol;
use crate::program::types::{Float, Numeric, RRType, Type, TypeParam};
use crate::standard::{STD_MODULE, is_std};
use crate::syntax::ast::BinaryOpKind;
use crate::syntax::token::Token;
use std::rc::Rc;

/// 演算子やマクロなどのために、コンパイラが特別に扱う、標準ライブラリのトレイト
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StdTrait {
    Add,
    BitAnd,
    BitOr,
    BitXor,
    Clone,
    /// `Vec`と配列以外の、`for`で値を取り出せる型
    Collection,
    Copy,
    Debug,
    Default,
    Display,
    Div,
    Drop,
    Eq,
    From,
    FromJson,
    Hash,
    Index,
    IndexMut,
    Iterator,
    Mul,
    Neg,
    Not,
    Ord,
    Rem,
    Send,
    Shl,
    Shr,
    Step,
    Sub,
    ToJson,
}

impl StdTrait {
    const ALL: [StdTrait; 30] = [
        StdTrait::Add,
        StdTrait::BitAnd,
        StdTrait::BitOr,
        StdTrait::BitXor,
        StdTrait::Clone,
        StdTrait::Collection,
        StdTrait::Copy,
        StdTrait::Debug,
        StdTrait::Default,
        StdTrait::Display,
        StdTrait::Div,
        StdTrait::Drop,
        StdTrait::Eq,
        StdTrait::From,
        StdTrait::FromJson,
        StdTrait::Hash,
        StdTrait::Index,
        StdTrait::IndexMut,
        StdTrait::Iterator,
        StdTrait::Mul,
        StdTrait::Neg,
        StdTrait::Not,
        StdTrait::Ord,
        StdTrait::Rem,
        StdTrait::Send,
        StdTrait::Shl,
        StdTrait::Shr,
        StdTrait::Step,
        StdTrait::Sub,
        StdTrait::ToJson,
    ];

    /// 標準ライブラリの中での、モジュールと名前
    pub fn location(self) -> (&'static str, &'static str) {
        match self {
            StdTrait::Add => ("ops", "Add"),
            StdTrait::BitAnd => ("ops", "BitAnd"),
            StdTrait::BitOr => ("ops", "BitOr"),
            StdTrait::BitXor => ("ops", "BitXor"),
            StdTrait::Clone => ("clone", "Clone"),
            StdTrait::Collection => ("slice", "Collection"),
            StdTrait::Copy => ("marker", "Copy"),
            StdTrait::Debug => ("fmt", "Debug"),
            StdTrait::Default => ("default", "Default"),
            StdTrait::Display => ("fmt", "Display"),
            StdTrait::Div => ("ops", "Div"),
            StdTrait::Drop => ("ops", "Drop"),
            StdTrait::Eq => ("cmp", "Eq"),
            StdTrait::From => ("convert", "From"),
            StdTrait::FromJson => ("json", "FromJson"),
            StdTrait::Hash => ("hash", "Hash"),
            StdTrait::Index => ("ops", "Index"),
            StdTrait::IndexMut => ("ops", "IndexMut"),
            StdTrait::Iterator => ("iter", "Iterator"),
            StdTrait::Mul => ("ops", "Mul"),
            StdTrait::Neg => ("ops", "Neg"),
            StdTrait::Not => ("ops", "Not"),
            StdTrait::Ord => ("cmp", "Ord"),
            StdTrait::Rem => ("ops", "Rem"),
            StdTrait::Send => ("marker", "Send"),
            StdTrait::Shl => ("ops", "Shl"),
            StdTrait::Shr => ("ops", "Shr"),
            StdTrait::Step => ("iter", "Step"),
            StdTrait::Sub => ("ops", "Sub"),
            StdTrait::ToJson => ("json", "ToJson"),
        }
    }

    /// 型引数のないトレイト。`Program::find_trait`で、宣言を探すためにも使う
    pub fn ty(self) -> Type {
        self.with_args(vec![])
    }

    pub fn with_args(self, args: Vec<RRType>) -> Type {
        let (module, name) = self.location();
        Type::Trait(
            vec![STD_MODULE.to_string(), module.to_string()],
            name.to_string(),
            args,
        )
    }

    /// `self_ty`型の条件に、型引数を書かずに、名前だけを書いた場合のトレイト
    pub fn with_defaults(self, self_ty: &Type) -> Type {
        let arg = match self {
            StdTrait::Neg | StdTrait::Not => None,
            StdTrait::Shl | StdTrait::Shr => Some(Type::Numeric(Numeric::I32)),
            _ => self.is_operator().then(|| self_ty.clone()),
        };
        self.with_args(arg.into_iter().map(RRType::new).collect())
    }

    /// `#[derive(..)]`に書けるもの。`struct Meters(f64);`の形の型だけで使えるものも含む
    pub fn derivable() -> impl Iterator<Item = Self> {
        let is_derivable = |tr: &Self| tr.is_derivable() || tr.is_derivable_for_newtype();
        Self::ALL.into_iter().filter(is_derivable)
    }

    /// 名前
    pub fn name(self) -> &'static str {
        self.location().1
    }

    pub fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|tr| tr.location().1 == name)
    }

    fn from_type(ty: &Type) -> Option<Self> {
        let Type::Trait(path, name, _) = ty else {
            return None;
        };
        let [root, module] = &path[..] else {
            return None;
        };
        Self::from_name(name).filter(|tr| root == STD_MODULE && tr.location().0 == module)
    }

    /// 値の扱い方を決めるトレイトか。型を定義したプログラムかライブラリだけが、正しく実装できる
    pub fn is_about_value(self) -> bool {
        matches!(self, StdTrait::Copy | StdTrait::Drop | StdTrait::Send)
    }

    /// 二項演算子で値を計算するための、トレイト。`Eq`と`Ord`は含まない
    pub fn from_operator(kind: BinaryOpKind) -> Option<Self> {
        Some(match kind {
            BinaryOpKind::Add => StdTrait::Add,
            BinaryOpKind::Sub => StdTrait::Sub,
            BinaryOpKind::Mul => StdTrait::Mul,
            BinaryOpKind::Div => StdTrait::Div,
            BinaryOpKind::Rem => StdTrait::Rem,
            BinaryOpKind::BitAnd => StdTrait::BitAnd,
            BinaryOpKind::BitOr => StdTrait::BitOr,
            BinaryOpKind::BitXor => StdTrait::BitXor,
            BinaryOpKind::Shl => StdTrait::Shl,
            BinaryOpKind::Shr => StdTrait::Shr,
            _ => return None,
        })
    }

    /// 演算子で値を計算するためのトレイトか
    pub fn is_operator(self) -> bool {
        let others = [StdTrait::Drop, StdTrait::Index, StdTrait::IndexMut];
        self.location().0 == "ops" && !others.contains(&self)
    }

    /// 値を計算するための演算子。`-a`と`a - b`は、同じ書き方になる
    pub fn operator(self) -> &'static str {
        match self {
            StdTrait::Add => "+",
            StdTrait::Sub | StdTrait::Neg => "-",
            StdTrait::Mul => "*",
            StdTrait::Div => "/",
            StdTrait::Rem => "%",
            StdTrait::BitAnd => "&",
            StdTrait::BitOr => "|",
            StdTrait::BitXor => "^",
            StdTrait::Shl => "<<",
            StdTrait::Shr => ">>",
            StdTrait::Not => "!",
            _ => unreachable!(),
        }
    }

    /// `#[derive(..)]`で、自動的に実装できるか
    pub fn is_derivable(self) -> bool {
        matches!(
            self,
            StdTrait::Clone
                | StdTrait::Copy
                | StdTrait::Debug
                | StdTrait::Default
                | StdTrait::Eq
                | StdTrait::From
                | StdTrait::FromJson
                | StdTrait::Hash
                | StdTrait::Ord
                | StdTrait::ToJson
        )
    }

    /// `struct Meters(f64);`の場合だけ、中の値の計算を使って、自動的に実装できるか。
    /// `Rem`は、右辺が`Meters`と`f64`のどちらでも意味があるので、含まない
    pub fn is_derivable_for_newtype(self) -> bool {
        matches!(
            self,
            StdTrait::Add
                | StdTrait::Sub
                | StdTrait::Mul
                | StdTrait::Div
                | StdTrait::Neg
                | StdTrait::BitAnd
                | StdTrait::BitOr
                | StdTrait::BitXor
                | StdTrait::Not
        )
    }
}

/// `T: Show`などの条件
#[derive(Clone, Debug, PartialEq)]
pub struct Bound {
    /// 条件を満たさなければならない型
    pub ty: RRType,
    /// `Type::Trait`。名前が見つからない場合は、`Type::RRIdent`のままになる
    pub of_trait: RRType,
    /// `I: Iterator<Item = i32>`の、`Item`と`i32`。
    /// `Program::complete_bounds`の後では、書いていないものも含めて、トレイトの宣言と同じ順番に並ぶ
    pub assoc: Vec<(String, RRType)>,
    /// ILで、`impl`の構造体を受け取る型引数
    pub witness: TypeParam,
}

impl Bound {
    /// `name`という名前の関連型
    pub fn find_assoc(&self, name: &str) -> Option<RRType> {
        self.assoc
            .iter()
            .find(|(other, _)| other == name)
            .map(|(_, ty)| ty.clone())
    }

    /// ILで、トレイトのインターフェイスに渡す型引数。`Self`、トレイトの型引数、関連型の順番になる
    pub fn trait_args(&self) -> Vec<RRType> {
        let assoc = self.assoc.iter().map(|(_, ty)| ty.clone()).collect();
        [interface_head(&self.ty, &self.of_trait.get_type()), assoc].concat()
    }
}

/// ILで、`self_ty`型が`of_trait`を実装していることを表すインターフェイスの型引数の、関連型より前の部分
pub fn interface_head(self_ty: &RRType, of_trait: &Type) -> Vec<RRType> {
    [vec![self_ty.clone()], of_trait.type_args()].concat()
}

/// `trait Mul<Rhs = Self>`の`Rhs`
#[derive(Clone, Debug)]
pub struct TraitParam {
    pub name: String,
    /// 省略した場合の型。`Self`と、前にある型引数を含むこともある
    pub default: Option<RRType>,
}

#[derive(Clone, Debug)]
pub struct TraitDef<'a> {
    pub name: String,
    pub path: Vec<String>,
    pub vis: Visibility,
    pub params: Vec<TraitParam>,
    /// `trait A: B + C`の`B`と`C`。`A`の`Self`と型引数を含むこともある
    pub supertraits: Vec<(RRType, &'a [Token])>,
    /// `type Item;`。型は、`Self::Item`を表す型引数になっている。`Program::inherit_assoc_types`の後では、
    /// 継承元のトレイトの関連型も、最後に並ぶ
    pub assoc: Vec<AssocItem<'a>>,
    /// `assoc`の最後にある、継承した関連型を宣言した、それぞれのトレイト。このトレイトの`Self`と型引数を含むこともある
    pub inherited: Vec<RRType>,
    /// `Self`は1つ目の型引数、トレイトの型引数と関連型は、その次の型引数になっている
    pub functions: Vec<Rc<Function<'a>>>,
    /// 宣言に書いた名前の場所
    pub declared_at: Option<Place>,
}

/// トレイトと、その関数
pub type TraitFn<'a> = (Rc<TraitDef<'a>>, Rc<Function<'a>>);

impl<'a> TraitDef<'a> {
    fn with_args(&self, args: Vec<RRType>) -> Type {
        Type::Trait(self.path.clone(), self.name.clone(), args)
    }

    /// 宣言の中での、このトレイト。型引数は、宣言の中の関数の型引数になる
    pub fn ty(&self) -> Type {
        let params = self.params.iter().enumerate().map(|(i, param)| {
            RRType::new(Type::Param(TypeParam {
                name: param.name.clone(),
                index: 1 + i,
                is_method: true,
            }))
        });
        self.with_args(params.collect())
    }

    /// どの型引数にも当てはまるトレイト
    pub fn any_ty(&self) -> Type {
        let unknown = |_| RRType::new(Type::Unknown);
        self.with_args(self.params.iter().map(unknown).collect())
    }

    /// `args`を書いた場合に、`self_ty`型が実装するトレイト。省略した型引数は、既定の型になる。
    /// 既定の型もない場合は、宣言の型引数のままになる
    pub fn instantiate(&self, self_ty: &RRType, args: &[RRType]) -> Type {
        let mut types = interface_head(self_ty, &self.with_args(args.to_vec()));
        for (param, declared) in self
            .params
            .iter()
            .zip(self.ty().type_args())
            .skip(args.len())
        {
            types.push(match &param.default {
                Some(default) => default.map_params(&|param| types.get(param.index).cloned()),
                None => declared,
            });
        }
        self.with_args(types.split_off(1))
    }

    /// 書ける型引数の数
    pub fn arities(&self) -> Vec<usize> {
        let required = (self.params.iter()).take_while(|param| param.default.is_none());
        (required.count()..=self.params.len()).collect()
    }

    pub fn is(&self, ty: &Type) -> bool {
        matches!(ty, Type::Trait(path, name, _) if *name == self.name && *path == self.path)
    }

    /// 本体のある関数の、ILでの名前
    pub fn il_default_name(&self, name: &str) -> String {
        il_name(&self.path, &format!("{}.{name}", self.name))
    }

    pub fn find_fn(&self, name: &str) -> Option<Rc<Function<'a>>> {
        self.functions.find(name).map(Rc::clone)
    }

    /// ILでの、インターフェイスの型引数の数
    pub fn arity(&self) -> usize {
        1 + self.params.len() + self.assoc.len()
    }

    pub fn has_assoc(&self, name: &str) -> bool {
        self.assoc.iter().any(|item| item.name == name)
    }

    /// 継承した関連型と、それを宣言したトレイトの組
    pub fn inherited_assoc(&self) -> impl Iterator<Item = (&AssocItem<'a>, &RRType)> {
        let own_count = self.assoc.len() - self.inherited.len();
        self.assoc[own_count..].iter().zip(&self.inherited)
    }

    /// 関連型の名前と、それを宣言したトレイト
    pub fn declared_assoc(&self) -> Vec<(String, RRType)> {
        let own = self.assoc.len() - self.inherited.len();
        let own = std::iter::repeat_n(RRType::new(self.ty()), own);
        let origins = own.chain(self.inherited.iter().cloned());
        (self.assoc.iter().map(|item| item.name.clone()))
            .zip(origins)
            .collect()
    }

    /// `name`という名前の関連型を継承している場合は、`self_ty`型が`of_trait`を実装している時の、それを宣言したトレイト
    pub fn origin(&self, name: &str, self_ty: &RRType, of_trait: &Type) -> Option<Type> {
        let (_, origin) = self.inherited_assoc().find(|(item, _)| item.name == name)?;
        let args = interface_head(self_ty, of_trait);
        let origin = origin.map_params(&|param| args.get(param.index).cloned());
        Some(origin.get_type())
    }
}

/// `impl Show for S { .. }`
#[derive(Clone, Debug)]
pub struct TraitImpl<'a> {
    pub of_trait: RRType,
    pub self_ty: RRType,
    pub generics: Vec<TypeParam>,
    pub bounds: Vec<Bound>,
    /// `type Item = i32;`
    pub assoc: Vec<AssocItem<'a>>,
    /// 関数以外の部分に書いた、`I::Item`
    pub assoc_types: Vec<AssocType<'a>>,
    pub functions: Vec<Rc<Function<'a>>>,
    /// `impl`を書いたモジュール
    pub scope: Vec<String>,
    /// `#[derive(..)]`で実装したか
    pub is_derived: bool,
    /// `dyn Shape`が`Shape`を実装していることを表すために、コンパイラが作ったものか
    pub is_dyn: bool,
    /// `Show for S`
    pub token: &'a [Token],
}

impl TraitImpl<'_> {
    /// 標準ライブラリにある、全ての型に対する`impl`か。
    /// 型ごとの`impl`がない場合に、`Program::uses_automatic_impl`で決まる型だけに使う
    fn is_automatic(&self) -> bool {
        is_std(&self.scope) && matches!(self.self_ty.get_type(), Type::Param(_))
    }

    /// この`impl`を表す構造体。`args`は、`impl`の型引数と、条件の実装
    pub fn witness(&self, args: Vec<RRType>) -> Type {
        let of_trait = self.of_trait.get_type();
        let name = format!("{of_trait:#} for {:#}", self.self_ty.get_type());
        let path = match of_trait {
            Type::Trait(path, ..) => path,
            _ => vec![],
        };
        Type::Class(ClassKind::Struct, None, path, name, None, args)
    }

    /// この`impl`の中での、自分自身を表す構造体
    pub fn own_witness(&self) -> Type {
        let params = self
            .generics
            .iter()
            .chain(self.bounds.iter().map(|bound| &bound.witness));
        self.witness(
            params
                .map(|param| RRType::new(Type::Param(param.clone())))
                .collect(),
        )
    }

    /// `ty`型の`of_trait`に当てはまる場合は、`impl`の型引数を返す。`ty`と`of_trait`から決まらないものは`None`になる。
    /// `is_final`は、型推論が終わっているか
    fn matches(&self, ty: &RRType, of_trait: &Type, is_final: bool) -> Option<Vec<Option<RRType>>> {
        // ほとんどの`impl`は、型の名前だけで、当てはまらないことが分かる
        let is_different = |pattern: &Type, ty: &Type| {
            matches!((pattern, ty), (Type::Class(..), Type::Class(..)))
                && !pattern.is_same_definition(ty)
        };
        if (self.self_ty).with_type(|pattern| ty.with_type(|ty| is_different(pattern, ty))) {
            return None;
        }
        let mut args = vec![None; self.generics.len()];
        let mut parts = [(self.self_ty.clone(), ty.clone())]
            .into_iter()
            .chain(self.trait_params(of_trait));
        parts
            .all(|(pattern, ty)| bind(&pattern.get_type(), &ty, &mut args, is_final))
            .then_some(args)
    }

    /// 実装するトレイトの型引数と、`of_trait`の型引数の組
    fn trait_params(&self, of_trait: &Type) -> impl Iterator<Item = (RRType, RRType)> + use<> {
        let params = self.of_trait.get_type().type_args();
        params.into_iter().zip(of_trait.type_args())
    }

    /// `impl`に書いた、`name`という名前の関連型
    fn find_assoc(&self, name: &str) -> Option<&RRType> {
        let mut items = self.assoc.iter();
        (items.find(|item| item.name == name && !item.is_implied)).map(|item| &item.ty)
    }

    /// `tr`の関連型。宣言と同じ順番に並べる。継承したものは、継承元のトレイトの`impl`に書いてあるので、
    /// それを宣言したトレイトと名前を`inherit`に渡して調べる
    fn assoc_types<E>(
        &self,
        tr: &TraitDef,
        self_ty: &RRType,
        of_trait: &Type,
        substitute: impl Fn(&RRType) -> RRType,
        mut inherit: impl FnMut(&Type, &str) -> Result<RRType, E>,
    ) -> Result<Vec<RRType>, E> {
        let types = tr.assoc.iter().map(|item| {
            if let Some(ty) = self.find_assoc(&item.name) {
                return Ok(substitute(ty));
            }
            match tr.origin(&item.name, self_ty, of_trait) {
                Some(origin) => inherit(&origin, &item.name),
                None => Ok(RRType::new(Type::Unknown)),
            }
        });
        types.collect()
    }

    /// `visited`ではない条件のうち、条件を満たさなければならない型と、トレイトの型引数が、型引数`args`から決まるもの
    fn next_bound(&self, args: &[Option<RRType>], visited: &[bool]) -> Option<usize> {
        fn is_determined(ty: &RRType, args: &[Option<RRType>]) -> bool {
            match ty.get_type() {
                Type::Param(param) => args[param.index].is_some(),
                ty => ty.contents().iter().all(|ty| is_determined(ty, args)),
            }
        }
        (0..self.bounds.len()).find(|i| {
            let Bound { ty, of_trait, .. } = &self.bounds[*i];
            !visited[*i] && is_determined(ty, args) && is_determined(of_trait, args)
        })
    }

    /// 同じトレイトの、両方の`impl`に当てはまる型があるか
    fn overlaps(&self, other: &TraitImpl) -> bool {
        let types = [(self.self_ty.clone(), other.self_ty.clone())].into_iter();
        Unifier::can_be_same(
            types.chain(self.trait_params(&other.of_trait.get_type())),
            self.generics.len(),
            other.generics.len(),
        )
    }
}

/// `impl`の対象の型`pattern`に、`ty`型が当てはまるか。`count`は、`impl`の型引数の数
pub fn applies(pattern: &Type, ty: &Type, count: usize, is_final: bool) -> bool {
    pattern.is_same_definition(ty)
        && bind(
            pattern,
            &RRType::new(ty.clone()),
            &mut vec![None; count],
            is_final,
        )
}

/// `impl`の対象の型`pattern`を、`ty`型にする、`count`個の型引数。決まらないものは`Type::Unknown`になる
pub fn extension_args(pattern: &Type, ty: &Type, count: usize) -> Vec<RRType> {
    let mut args = vec![None; count];
    bind(pattern, &RRType::new(ty.clone()), &mut args, false);
    let args = args.into_iter();
    args.map(|arg| arg.unwrap_or_else(|| RRType::new(Type::Unknown)))
        .collect()
}

/// 2つの`impl`の、対象の型と型引数の数を受け取って、両方に当てはまる型があるかを返す
pub fn can_be_same((l, lcount): (&Type, usize), (r, rcount): (&Type, usize)) -> bool {
    let types = (RRType::new(l.clone()), RRType::new(r.clone()));
    Unifier::can_be_same([types].into_iter(), lcount, rcount)
}

/// 同じ種類の型の場合は、対応する部分の組を返す。違う型の場合は`None`
fn corresponding_parts(l: &Type, r: &Type) -> Option<Vec<(RRType, RRType)>> {
    let zip =
        |l: &[RRType], r: &[RRType]| l.iter().cloned().zip(r.iter().cloned()).collect::<Vec<_>>();
    match (l, r) {
        (Type::Box(l), Type::Box(r))
        | (Type::Owned(l), Type::Owned(r))
        | (Type::Vec(l), Type::Vec(r))
        | (Type::ForeignArray(l), Type::ForeignArray(r)) => Some(vec![(l.clone(), r.clone())]),
        // `fn(&T)`と`fn(&mut T)`は、違う型になる
        (Type::Ptr(lkind, l), Type::Ptr(rkind, r)) if lkind == rkind => {
            Some(vec![(l.clone(), r.clone())])
        }
        // 標準ライブラリの`[T; _]`は、どの長さの配列にも当てはまる
        (Type::Array(l, llen), Type::Array(r, rlen))
            if llen == rlen || llen.is_none() || rlen.is_none() =>
        {
            Some(vec![(l.clone(), r.clone())])
        }
        // `fn()`と`fn() + Send`も、違う型になる
        (Type::Fn(lkind, ..), Type::Fn(rkind, ..)) if lkind != rkind => None,
        (Type::Fn(_, lparams, lret), Type::Fn(_, rparams, rret) | Type::Closure(rparams, rret))
            if lparams.len() == rparams.len() =>
        {
            Some([zip(lparams, rparams), vec![(lret.clone(), rret.clone())]].concat())
        }
        (Type::Tuple(l), Type::Tuple(r)) if l.len() == r.len() => Some(zip(l, r)),
        (Type::Dyn(of), Type::Dyn(other)) if l.is_same_definition(r) => {
            Some(zip(&of.args, &other.args))
        }
        (Type::Class(.., largs), Type::Class(.., rargs))
            if largs.len() == rargs.len() && l.is_same_definition(r) =>
        {
            Some(zip(largs, rargs))
        }
        // 型の決まっていないリテラルは、`i32`か`f64`になる
        _ => (l == r || l.dotnet_name().is_some() && l.dotnet_name() == r.dotnet_name())
            .then(Vec::new),
    }
}

/// 型推論が終わった後で、同じ型になるか
pub fn is_same_type(l: &Type, r: &Type) -> bool {
    corresponding_parts(l, r).is_some_and(|parts| {
        parts
            .iter()
            .all(|(l, r)| is_same_type(&l.get_type(), &r.get_type()))
    })
}

/// `impl`の対象の型`pattern`に、`ty`型が当てはまるように、`impl`の型引数を決める
fn bind(pattern: &Type, ty: &RRType, args: &mut Vec<Option<RRType>>, is_final: bool) -> bool {
    let actual = ty.get_type();
    if actual == Type::Unknown {
        // 後で決まる型と、同じ型になる
        if let Type::Param(param) = pattern {
            args[param.index].get_or_insert_with(|| ty.clone());
        }
        return !is_final;
    }
    if let Type::Param(param) = pattern {
        if let Some(bound) = &args[param.index] {
            let bound = bound.get_type();
            return if is_final {
                is_same_type(&bound, &actual)
            } else {
                bound.may_equal(&actual)
            };
        }
        args[param.index] = Some(ty.clone());
        return true;
    }
    if !is_final
        && matches!(
            actual,
            Type::Numeric(Numeric::Integer) | Type::Float(Float::F)
        )
    {
        return pattern.may_equal(&actual);
    }
    corresponding_parts(pattern, &actual).is_some_and(|parts| {
        parts
            .iter()
            .all(|(l, r)| bind(&l.get_type(), r, args, is_final))
    })
}

/// `Unifier`で比べる部分の数の上限。`(A, A)`の`A`が別の`(B, B)`になることを繰り返すと、急に増える
const MAX_UNIFY_STEPS: usize = 10_000;

/// 2つの`impl`の、両方に当てはまる型を探す
struct Unifier {
    /// 両方の`impl`の型引数が表す型
    args: Vec<Option<RRType>>,
    /// 比べた部分の数
    steps: usize,
}

impl Unifier {
    /// `types`の全ての組が、同じ型になることがあるか。左の型の型引数は`lcount`個、右の型の型引数は`rcount`個ある
    fn can_be_same(
        mut types: impl Iterator<Item = (RRType, RRType)>,
        lcount: usize,
        rcount: usize,
    ) -> bool {
        let shift = |ty: &RRType| {
            ty.map_params(&|param| {
                Some(RRType::new(Type::Param(TypeParam {
                    index: param.index + lcount,
                    ..param.clone()
                })))
            })
        };
        let mut unifier = Unifier {
            args: vec![None; lcount + rcount],
            steps: 0,
        };
        types.all(|(l, r)| unifier.unify(&l, &shift(&r)))
    }

    /// `l`と`r`が同じ型になるように、型引数を決められるか。上限を超えた場合は、決められることにする
    fn unify(&mut self, l: &RRType, r: &RRType) -> bool {
        self.steps += 1;
        if self.steps > MAX_UNIFY_STEPS {
            return true;
        }
        let (l, r) = (self.resolve(l), self.resolve(r));
        match (l.get_type(), r.get_type()) {
            (Type::Param(lparam), Type::Param(rparam)) if lparam.index == rparam.index => true,
            (Type::Param(param), _) => self.specify(param.index, r),
            (_, Type::Param(param)) => self.specify(param.index, l),
            (l, r) => corresponding_parts(&l, &r)
                .is_some_and(|parts| parts.iter().all(|(l, r)| self.unify(l, r))),
        }
    }

    /// 既に決まっている型引数の場合は、それが表す型
    fn resolve(&self, ty: &RRType) -> RRType {
        let mut ty = ty.clone();
        while let Type::Param(param) = ty.get_type()
            && let Some(arg) = &self.args[param.index]
        {
            ty = arg.clone();
        }
        ty
    }

    /// `index`番目の型引数を`ty`型にする。`A = Vec<A>`のように、自分自身を含む型にはできない
    fn specify(&mut self, index: usize, ty: RRType) -> bool {
        let mut visited = vec![false; self.args.len()];
        let mut rest = vec![ty.clone()];
        while let Some(ty) = rest.pop() {
            match ty.get_type() {
                Type::Param(param) if param.index == index => return false,
                Type::Param(param) => {
                    if !std::mem::replace(&mut visited[param.index], true) {
                        rest.extend(self.args[param.index].clone());
                    }
                }
                ty => rest.extend(ty.contents().into_iter().cloned()),
            }
        }
        self.args[index] = Some(ty);
        true
    }
}

/// 型引数の一部が決まった、`impl`の型
fn substitute(ty: &RRType, args: &[Option<RRType>]) -> RRType {
    ty.map_params(&|param| {
        Some(
            args[param.index]
                .clone()
                .unwrap_or_else(|| RRType::new(Type::Unknown)),
        )
    })
}

/// トレイトの関数の型を、ILで書くために、`Self`とトレイトの型引数と関連型を`trait_args`に、関数の型引数を番号にする
pub fn to_il_trait_type(ty: &RRType, trait_args: &[RRType]) -> RRType {
    ty.map_params(&|param| {
        Some(trait_args.get(param.index).cloned().unwrap_or_else(|| {
            RRType::new(Type::Param(TypeParam {
                name: String::new(),
                index: param.index - trait_args.len(),
                is_method: true,
            }))
        }))
    })
}

/// インターフェイスの中での、`Self`とトレイトの型引数と関連型。`arity`は、その数
pub fn interface_args(arity: usize) -> Vec<RRType> {
    (0..arity)
        .map(|index| {
            RRType::new(Type::Param(TypeParam {
                name: String::new(),
                index,
                is_method: false,
            }))
        })
        .collect()
}
