//! Adelieの型

use crate::codegen::inst::Inst;
use crate::dotnet::assembly::strip_arity;
use crate::program::class::ClassKind;
use crate::program::dll::{Dll, DllOrigin};
use crate::program::krate::{crate_root, shown_crate};
use crate::program::traits::StdTrait;
use crate::standard::{SLICE, SLICE_MODULE, STD_MODULE, is_std};
use std::cell::{Cell, RefCell};
use std::fmt;
use std::rc::Rc;

/// ジェネリックな型や関数の宣言の中に書かれた型引数。使う時に、`RRType::substitute`で実際の型に置き換える
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TypeParam {
    /// 宣言に書かれた名前。ILで、関数の型引数を番号で表す場合は空になる
    pub name: String,
    /// 何番目の型引数か。0から始まる
    pub index: usize,
    /// 型ではなく、関数の型引数か
    pub is_method: bool,
}

/// 宣言の中の型引数と置き換える、実際の型
#[derive(Clone, Copy, Debug)]
pub struct TypeArgs<'a> {
    pub of_type: &'a [RRType],
    pub of_method: &'a [RRType],
}

impl TypeArgs<'_> {
    fn get(&self, param: &TypeParam) -> Option<&RRType> {
        if param.is_method {
            self.of_method
        } else {
            self.of_type
        }
        .get(param.index)
    }
}

/// `fn`型の値を、どのスレッドで呼び出せるか
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FnKind {
    /// `fn()`。他のスレッドが使っている変数を、変更することもある
    Local,
    /// `fn() + Send`。別のスレッドで呼び出せる
    Send,
}

/// `dyn Iterator<Item = i32>`の、`dyn`より後ろ
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DynTrait {
    /// `dyn Task + Send`の場合は、別のスレッドで使える
    pub kind: FnKind,
    pub path: Vec<String>,
    pub name: String,
    /// トレイトの型引数と、関連型。関連型は、宣言と同じ順番に並ぶ
    pub args: Vec<RRType>,
    /// `args`の後ろの部分に並ぶ、関連型の名前
    pub assoc: Vec<String>,
}

impl DynTrait {
    /// `args`のうち、トレイトの型引数の数
    fn arity(&self) -> usize {
        self.args.len() - self.assoc.len()
    }

    /// 関連型を除いた、トレイト
    pub fn of_trait(&self) -> Type {
        let args = self.args[..self.arity()].to_vec();
        Type::Trait(self.path.clone(), self.name.clone(), args)
    }

    /// 関連型の、名前と型
    pub fn assoc_types(&self) -> impl Iterator<Item = (&String, &RRType)> {
        self.assoc.iter().zip(&self.args[self.arity()..])
    }

    /// 型引数と`+ Send`を除いて、同じトレイトか
    pub fn is_same_definition(&self, other: &DynTrait) -> bool {
        self.name == other.name && self.path == other.path
    }

    /// `f`で変えた型引数と関連型を持つもの
    fn with_args(&self, args: Vec<RRType>) -> Type {
        Type::Dyn(Rc::new(DynTrait {
            args,
            ..self.clone()
        }))
    }
}

/// 参照の種類
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum RefKind {
    /// 値を読むだけの`&T`
    Shared,
    /// 値を変更できる`&mut T`
    Mut,
}

impl RefKind {
    /// 参照の先にある参照をたどる時の、全体の種類。途中に`&T`があると、値を変更できない
    pub fn through(self, inner: RefKind) -> Self {
        if self == RefKind::Mut {
            inner
        } else {
            RefKind::Shared
        }
    }
}

impl fmt::Display for FnKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "{}",
            match self {
                FnKind::Local => "",
                FnKind::Send => " + Send",
            }
        )
    }
}

impl fmt::Display for RefKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(
            f,
            "{}",
            match self {
                RefKind::Shared => "&",
                RefKind::Mut => "&mut ",
            }
        )
    }
}

#[derive(Clone, Debug, Eq)]
pub enum Type {
    Numeric(Numeric),
    Float(Float),
    Bool,
    Char,
    String,
    // TODO: Classにする
    Enum(Option<Dll>, Vec<String>, String), // (dll, path, name)
    // TODO: Rc<RefCell<Class<'a>>>を持たせることを検討
    // ジェネリックな型の名前は、.NETと同じように、型引数の数を含む。e.g. `` Dictionary`2 ``
    Class(
        ClassKind,
        Option<Dll>,
        Vec<String>,
        String,
        Option<RRType>,
        Vec<RRType>,
    ), // (kind, dll, path, name, base, args)
    Box(RRType),
    /// `System.IDisposable`を実装している.NETのクラスの、値を所有する型。使い終わると、`Dispose`を呼び出す。
    /// 中身は、所有しない`Type::Class`で、プログラムでは`Shared<T>`と書く。.NETの関数の引数と戻り値も、所有しない型になる。
    /// ILでは、`library/std.il`の`owned`に入れて、`Vec<T>`などのジェネリックな型の中でも区別できるようにする
    Owned(RRType),
    Vec(RRType),
    /// `[T; N]`。ILでは.NETの配列になるので、長さはプログラムの中だけで区別する。
    /// 標準ライブラリに書く`[T; _]`の場合は、長さが`None`になり、どの長さの配列も表す
    Array(RRType, Option<ArrayLen>),
    /// .NETの配列。ライブラリの関数の引数と戻り値だけに使う。`Vec`と相互に変換し、`Array`はそのまま渡す
    ForeignArray(RRType),
    /// .NETの`System.Action`。中身は、仮引数の型。ライブラリの関数の引数と戻り値だけに使う。
    /// 呼び出す時に、`fn`型と相互に変換する
    Action(FnKind, Vec<RRType>),
    /// `&T`か`&mut T`。ILでは、どちらも同じ型になる
    Ptr(RefKind, RRType),
    /// `fn(i32) -> bool`のような関数の型。中身は、仮引数と戻り値の型。値は、.NETのデリゲートになる
    Fn(FnKind, Vec<RRType>, RRType),
    /// `dyn Shape`。`Shape`を実装している、どの型の値でも入れられる。値の型は、実行する時に決まる。
    /// ILでは、値を持つクラスになる。`codegen/dyn_trait.rs`で説明している
    Dyn(Rc<DynTrait>),
    /// どのデリゲートにするかが決まっていない、クロージャか関数。中身は、仮引数と戻り値の型
    Closure(Vec<RRType>, RRType),
    /// 値が1つしかない`()`型。値を返さない関数や式の型になる。ILでの表し方は、`codegen/unit.rs`で説明している
    Unit,
    /// `(T, U)`のようなタプル。値は、.NETの`System.ValueTuple<T, U>`になる。
    /// フィールドの名前は、プログラムでは`0`から、ILでは`Item1`から始まる
    Tuple(Vec<RRType>),
    /// `return`や`panic!`のように、後ろに進まない式の型
    Never,
    Unknown,
    Param(TypeParam),
    /// トレイト。`T: Show`などの条件だけに使い、値の型にはならない
    Trait(Vec<String>, String, Vec<RRType>), // (path, name, generic args)

    /// 名前で指定した型。構文解析が終わった時に、名前が指す型に置き換える
    RRIdent(String),
}

// 継承元クラスは無視して比較する
impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Type::Numeric(nl), Type::Numeric(nr)) => nl == nr,
            (Type::Float(fl), Type::Float(fr)) => fl == fr,
            (Type::Bool, Type::Bool) => true,
            (Type::Char, Type::Char) => true,
            (Type::String, Type::String) => true,
            (Type::Enum(rl, pl, nl), Type::Enum(rr, pr, nr)) => rl == rr && pl == pr && nl == nr,
            (Type::Class(kl, rl, pl, nl, _, al), Type::Class(kr, rr, pr, nr, _, ar)) => {
                kl == kr && rl == rr && pl == pr && nl == nr && al == ar
            }
            (Type::Box(l), Type::Box(r)) => l == r,
            (Type::Owned(l), Type::Owned(r)) => l == r,
            (Type::Vec(l), Type::Vec(r)) => l == r,
            (Type::Array(l, llen), Type::Array(r, rlen)) => l == r && llen == rlen,
            (Type::ForeignArray(l), Type::ForeignArray(r)) => l == r,
            (Type::Ptr(lkind, l), Type::Ptr(rkind, r)) => lkind == rkind && l == r,
            (Type::Fn(lkind, lparams, lret), Type::Fn(rkind, rparams, rret)) => {
                lkind == rkind && lparams == rparams && lret == rret
            }
            (Type::Dyn(l), Type::Dyn(r)) => l == r,
            (Type::Closure(lparams, lret), Type::Closure(rparams, rret)) => {
                lparams == rparams && lret == rret
            }
            (Type::Action(lkind, l), Type::Action(rkind, r)) => lkind == rkind && l == r,
            (Type::Tuple(l), Type::Tuple(r)) => l == r,
            (Type::Unit, Type::Unit) => true,
            (Type::Never, Type::Never) => true,
            (Type::Unknown, Type::Unknown) => true,
            (Type::Param(l), Type::Param(r)) => l == r,
            (Type::Trait(pl, nl, l), Type::Trait(pr, nr, r)) => pl == pr && nl == nr && l == r,
            (Type::RRIdent(l), Type::RRIdent(r)) => l == r,
            _ => false,
        }
    }
}

impl Type {
    /// `value`型の値を、この型の変数や引数に入れられるか
    pub fn accepts(&self, value: &Type) -> bool {
        match (self, value) {
            (Type::Numeric(..), Type::Numeric(Numeric::Integer)) => true,
            (Type::Float(..), Type::Float(Float::F)) => true,
            (_, Type::Never) => true,
            // 中の値は変換できないので、ILでの表し方が違う参照は入れられない
            (Type::Box(l), Type::Box(r)) => {
                let (l, r) = (l.get_type(), r.get_type());
                l == r || !l.is_il_ref_struct() && l.accepts(&r)
            }
            // `&Vec<T>`と`&[T; N]`は、`&[T]`としても使える
            (l, Type::Ptr(_, r)) if l.slice_item().is_some() => {
                let r = r.get_type();
                l.accepts(&r) || r.element().is_some() && r.element().as_ref() == l.slice_item()
            }
            // `&mut T`は、`&T`としても使える。`&mut &T`には、`&mut &mut T`を渡せない。
            // 渡せると、`&T`を入れて、`&mut T`として取り出せてしまう
            // `&&T`の先の参照は、`&T`として取り出せる
            (Type::Ptr(RefKind::Shared, l), Type::Ptr(_, r)) => {
                let (l, r) = (l.get_type(), r.get_type());
                l.accepts(&r) || matches!(r, Type::Ptr(..)) && self.accepts(&r)
            }
            (Type::Ptr(RefKind::Mut, l), Type::Ptr(RefKind::Mut, r)) => {
                let (l, r) = (l.get_type(), r.get_type());
                l.ref_kinds() == r.ref_kinds() && l.fn_kind() == r.fn_kind() && l.accepts(&r)
            }
            (Type::Ptr(..), Type::Ptr(..)) => false,
            (Type::Array(l, None), Type::Array(r, _)) => l == r,
            // `fn() + Send`は、`fn()`としても使える
            (Type::Fn(FnKind::Local, lparams, lret), Type::Fn(FnKind::Send, rparams, rret)) => {
                lparams == rparams && lret == rret
            }
            // `dyn Task + Send`も同じ
            (Type::Dyn(l), Type::Dyn(r)) => {
                l.is_same_definition(r)
                    && l.args == r.args
                    && (l.kind == r.kind || l.kind == FnKind::Local)
            }
            _ => self == value,
        }
    }

    /// この型の値を`to`型の場所に入れる時に、`dyn Shape`か`&dyn Shape`に変換する場合は、参照ではない値の型と、
    /// `dyn`のトレイト。トレイトを実装しているかどうかは調べない
    pub fn erased_as(&self, to: &Type) -> Option<(Type, Rc<DynTrait>)> {
        if to.accepts(self) {
            return None;
        }
        let (from, to) = match (self, to) {
            (Type::Ptr(_, from), Type::Ptr(RefKind::Shared, to)) => {
                (from.get_type().auto_deref(), to.get_type())
            }
            (Type::Ptr(..), _) => return None,
            (from, to) => (from.clone(), to.clone()),
        };
        let Type::Dyn(to) = to else { return None };
        let is_unknown = matches!(from, Type::Unknown | Type::Never | Type::RRIdent(_));
        (!is_unknown).then_some((from, to))
    }

    /// `value`型の値を、必要なら`dyn Shape`に変換して、この型の変数や引数に入れられるか
    pub fn accepts_erased(&self, value: &Type) -> bool {
        self.accepts(value) || value.erased_as(self).is_some()
    }

    /// `dyn Shape`か、それを含む型か
    pub fn has_dyn(&self) -> bool {
        self.has(&|ty| matches!(ty, Type::Dyn(_)))
    }

    /// この型に含まれる`dyn Shape`。参照の先にあるものは含まない
    pub fn find_dyn(&self) -> Option<Type> {
        match self {
            Type::Dyn(_) => Some(self.clone()),
            Type::Ptr(..) | Type::Fn(..) | Type::Action(..) => None,
            _ => (self.contents().iter()).find_map(|ty| ty.with_type(Type::find_dyn)),
        }
    }

    /// `dyn Shape`か`&dyn Shape`の場合は、`dyn`のトレイト
    pub fn as_dyn(&self) -> Option<Rc<DynTrait>> {
        match self {
            Type::Dyn(of) => Some(Rc::clone(of)),
            Type::Ptr(RefKind::Shared, ty) => match ty.get_type() {
                Type::Dyn(of) => Some(of),
                _ => None,
            },
            _ => None,
        }
    }

    /// この型の式を計算した後で、スタックに値が残るか
    pub fn has_value(&self) -> bool {
        !matches!(self, Type::Unit | Type::Never)
    }

    /// この型の値を捨てた後の型
    pub fn without_value(&self) -> RRType {
        RRType::new(if *self == Type::Never {
            Type::Never
        } else {
            Type::Unit
        })
    }

    /// 両方の型の値を入れられる型
    pub fn unify(&self, other: &Type) -> Option<Type> {
        if self.accepts(other) {
            Some(self.clone())
        } else if other.accepts(self) {
            Some(other.clone())
        } else {
            self.common_slice(other)
                .filter(|slice| slice.accepts(self) && slice.accepts(other))
        }
    }

    /// 片方が`&Vec<T>`で、もう片方が`&[T; N]`などの場合に、両方を変換できる`&[T]`。要素の型が同じかは調べない
    pub fn common_slice(&self, other: &Type) -> Option<Type> {
        let (item, l) = self.sliceable()?;
        let (_, r) = other.sliceable()?;
        let is_same = match (&l, &r) {
            (Type::Vec(_), Type::Vec(_)) => true,
            (Type::Array(_, l), Type::Array(_, r)) => l == r,
            _ => l.slice_item().is_some() && r.slice_item().is_some(),
        };
        (!is_same).then(|| Type::slice(item))
    }

    /// `&[T]`として使える参照の場合は、`T`と、参照先の`Vec`か配列かスライスの型
    fn sliceable(&self) -> Option<(RRType, Type)> {
        if let Some(item) = self.slice_item() {
            return Some((item.clone(), self.clone()));
        }
        let Type::Ptr(_, target) = self else {
            return None;
        };
        let target = target.get_type();
        match target.element() {
            Some(item) => Some((item, target)),
            None => target.sliceable(),
        }
    }

    /// `Option<&[T]>`の場所の、`Option<&Vec<T>>`型の値のように、中の値が`&[T]`なら入れられるか
    pub fn slices_inside(&self, value: &Type) -> bool {
        let (expect, actual) = (self.contents(), value.contents());
        expect.len() == actual.len()
            && expect.iter().zip(actual).any(|(expect, actual)| {
                let (expect, actual) = (expect.get_type(), actual.get_type());
                expect.slice_item().is_some() && expect != actual && expect.accepts(&actual)
                    || expect.slices_inside(&actual)
            })
    }

    /// `&[item]`
    pub fn slice(item: RRType) -> Type {
        let path = vec![STD_MODULE.to_string(), SLICE_MODULE.to_string()];
        let name = SLICE.to_string();
        Type::Class(ClassKind::Struct, None, path, name, None, vec![item])
    }

    /// `base`を継承している場合は、継承関係がどれだけ離れているかを返す
    pub fn distance_to_base(&self, base: &Type) -> Option<usize> {
        match (self, base) {
            (Type::Box(l), Type::Box(r))
            | (Type::Owned(l), Type::Owned(r))
            // `&mut T`の場合は、継承元の型の別の値を入れられてしまう
            | (Type::Ptr(_, l), Type::Ptr(RefKind::Shared, r)) => {
                l.get_type().distance_to_base(&r.get_type())
            }
            (Type::Class(..), Type::Class(..)) => {
                let parent = self.base()?;
                if parent == *base {
                    Some(1)
                } else {
                    parent.distance_to_base(base).map(|distance| distance + 1)
                }
            }
            _ => None,
        }
    }

    /// `base`を継承しているか
    pub fn is_derived_from(&self, base: &Type) -> bool {
        self.distance_to_base(base).is_some()
    }

    /// 参照の場合は、参照先の型。`&&A`も`A`になる
    pub fn auto_deref(self) -> Type {
        match self {
            Type::Ptr(_, ty) => ty.get_type().auto_deref(),
            ty => ty,
        }
    }

    /// `&mut T`か。使える場所は、`MUT_REF_USAGE`で説明する。ILでは.NETの参照になるので、`Vec`などの中には入れられない
    pub fn is_mut_ref(&self) -> bool {
        matches!(self, Type::Ptr(RefKind::Mut, _))
    }

    /// 何重もの参照の、それぞれの種類
    pub fn ref_kinds(&self) -> Vec<RefKind> {
        match self {
            Type::Ptr(kind, ty) => [vec![*kind], ty.get_type().ref_kinds()].concat(),
            _ => vec![],
        }
    }

    /// `fn`型か`dyn`型か、それを指す参照か`Box`の場合の、`+ Send`の有無
    fn fn_kind(&self) -> Option<FnKind> {
        match self {
            Type::Fn(kind, ..) | Type::Action(kind, _) => Some(*kind),
            Type::Dyn(of) => Some(of.kind),
            Type::Ptr(_, ty) | Type::Box(ty) => ty.get_type().fn_kind(),
            _ => None,
        }
    }

    /// 参照の場合は、参照先の値を変更できるか。参照の先にある参照もたどる
    pub fn ref_kind(&self) -> Option<RefKind> {
        let Type::Ptr(kind, ty) = self else {
            return None;
        };
        let inner = ty.get_type().ref_kind();
        Some(inner.map_or(*kind, |inner| kind.through(inner)))
    }

    /// 継承元クラス
    pub fn base(&self) -> Option<Type> {
        match self {
            Type::Class(.., base, _) => base.as_ref().map(|base| base.get_type()),
            _ => None,
        }
    }

    /// `Vec`か配列の場合は、要素の型
    pub fn element(&self) -> Option<RRType> {
        match self {
            Type::Vec(ty) | Type::Array(ty, _) => Some(ty.clone()),
            _ => None,
        }
    }

    /// `&[T]`の場合は、`T`。標準ライブラリの構造体の`std::slice::Slice<T>`として扱う
    pub fn slice_item(&self) -> Option<&RRType> {
        match self {
            Type::Class(ClassKind::Struct, None, path, name, _, args)
                if name == SLICE && is_std(path) && path[1..] == [SLICE_MODULE] =>
            {
                args.first()
            }
            _ => None,
        }
    }

    /// 参照の場合は、その種類と、参照先の値の型。`&[T]`の先の値は、`Vec<T>`として扱う
    pub fn referred(&self) -> Option<(RefKind, Type)> {
        match self {
            Type::Ptr(kind, target) => Some((*kind, target.get_type())),
            ty => Some((RefKind::Shared, Type::Vec(ty.slice_item()?.clone()))),
        }
    }

    /// `&T`か`&[T]`のように、参照先を表す値が、ILでは構造体になる参照か
    pub fn is_il_ref_struct(&self) -> bool {
        matches!(self, Type::Ptr(RefKind::Shared, _)) || self.slice_item().is_some()
    }

    /// `Vec`や配列、`HashMap`などの、値の型
    pub fn item_types(&self) -> Vec<RRType> {
        let item_ty = self.element().map(|ty| vec![ty]);
        item_ty.unwrap_or_else(|| self.type_args())
    }

    /// この型に直接含まれる型
    pub fn contents(&self) -> Vec<&RRType> {
        match self {
            Type::Box(ty)
            | Type::Owned(ty)
            | Type::Vec(ty)
            | Type::Array(ty, _)
            | Type::ForeignArray(ty)
            | Type::Ptr(_, ty) => vec![ty],
            Type::Fn(_, params, rettype) | Type::Closure(params, rettype) => {
                params.iter().chain([rettype]).collect()
            }
            Type::Class(.., args)
            | Type::Action(_, args)
            | Type::Tuple(args)
            | Type::Trait(.., args) => args.iter().collect(),
            Type::Dyn(of) => of.args.iter().collect(),
            _ => vec![],
        }
    }

    /// 含まれる型の数。上限を超えた場合は、そこで数えるのをやめる
    pub fn size(&self) -> usize {
        let mut count = 0;
        let mut rest = self.contents().into_iter().cloned().collect::<Vec<_>>();
        while let Some(ty) = rest.pop()
            && count <= MAX_TYPE_SIZE
        {
            count += 1;
            ty.with_type(|ty| rest.extend(ty.contents().into_iter().cloned()));
        }
        count
    }

    /// 含まれる型の数が、上限を超えるか
    pub fn is_too_large(&self) -> bool {
        self.size() > MAX_TYPE_SIZE
    }

    /// 型推論で決まらなかった部分があるか
    pub fn has_unknown(&self) -> bool {
        self.has(&|ty| *ty == Type::Unknown)
    }

    /// 型推論が終わるまでに、変わる可能性がある部分があるか
    pub fn is_undecided(&self) -> bool {
        self.has(&|ty| {
            matches!(
                ty,
                Type::Unknown
                    | Type::Numeric(Numeric::Integer)
                    | Type::Float(Float::F)
                    | Type::Closure(..)
            )
        })
    }

    /// `fn() + Send`型か、それを含む型か。実行時には、`fn()`型と区別できない
    pub fn has_sent_fn(&self) -> bool {
        self.has(&|ty| matches!(ty, Type::Fn(FnKind::Send, ..)))
    }

    /// この型か、含まれる型にある型引数
    pub fn find_param(&self) -> Option<Type> {
        match self {
            Type::Param(_) => Some(self.clone()),
            _ => (self.contents().iter()).find_map(|ty| ty.with_type(Type::find_param)),
        }
    }

    /// この型か、含まれる型のいずれかで、`is_matched`が成り立つか
    pub fn has(&self, is_matched: &dyn Fn(&Type) -> bool) -> bool {
        is_matched(self)
            || self
                .contents()
                .iter()
                .any(|ty| ty.with_type(|ty| ty.has(is_matched)))
    }

    /// .NETの型としての型引数
    pub fn type_args(&self) -> Vec<RRType> {
        match self {
            Type::Vec(ty) => vec![ty.clone()],
            Type::Class(.., args)
            | Type::Action(_, args)
            | Type::Tuple(args)
            | Type::Trait(.., args) => args.clone(),
            Type::Fn(_, params, rettype) => fn_types(params, rettype),
            _ => vec![],
        }
    }

    /// プログラムで、型の名前の後ろに書く型引数の数。`System::Action`には、`()`型の戻り値を書かない
    pub fn arity(&self) -> usize {
        match self {
            Type::Fn(_, params, rettype) if rettype.is_type(&Type::Unit) => params.len(),
            ty => ty.type_args().len(),
        }
    }

    /// 値を`of_trait`の演算子で計算した結果が、言語で決まっている型か
    pub fn has_builtin_operator(&self, of_trait: StdTrait) -> bool {
        match self {
            Type::Numeric(_) | Type::Float(_) => true,
            Type::String => of_trait == StdTrait::Add,
            Type::Bool => of_trait == StdTrait::Not,
            // .NETの`enum`は、値を組み合わせて使う
            Type::Enum(Some(_), ..) => matches!(
                of_trait,
                StdTrait::BitAnd | StdTrait::BitOr | StdTrait::BitXor
            ),
            _ => false,
        }
    }

    /// 宣言に含まれる型引数を、実際の型に置き換える
    pub fn substitute(&self, args: TypeArgs) -> Type {
        self.map_params(&|param| args.get(param).cloned())
    }

    /// 型の宣言の型引数を、`args`に置き換える
    pub fn instantiate(&self, args: &[RRType]) -> Type {
        let args = if matches!(self, Type::Class(_, Some(_), ..)) {
            args.iter().map(RRType::to_foreign_arg).collect()
        } else {
            args.to_vec()
        };
        self.substitute(TypeArgs {
            of_type: &args,
            of_method: &[],
        })
    }

    /// 型の名前の後ろに書く型引数を、`args`にした型
    pub fn with_type_args(&self, args: Vec<RRType>) -> Type {
        match self {
            Type::Vec(_) if let [ty] = &args[..] => Type::Vec(ty.clone()),
            Type::Class(kind, dll, path, name, base, _) => Type::Class(
                kind.clone(),
                dll.clone(),
                path.clone(),
                name.clone(),
                base.clone(),
                args,
            ),
            _ => self.clone(),
        }
    }

    /// 型に含まれる型引数を、`f`が返す型に置き換える。`None`の場合は置き換えない
    pub fn map_params(&self, f: &dyn Fn(&TypeParam) -> Option<RRType>) -> Type {
        let map = |ty: &RRType| ty.map_params(f);
        let map_all = |types: &[RRType]| types.iter().map(map).collect();
        match self {
            Type::Param(param) => f(param).map_or_else(|| self.clone(), |ty| ty.get_type()),
            Type::Box(ty) => Type::Box(map(ty)),
            Type::Owned(ty) => Type::Owned(map(ty)),
            Type::Vec(ty) => Type::Vec(map(ty)),
            Type::Array(ty, len) => Type::Array(map(ty), len.clone()),
            Type::ForeignArray(ty) => Type::ForeignArray(map(ty)),
            Type::Ptr(kind, ty) => Type::Ptr(*kind, map(ty)),
            Type::Action(kind, params) => Type::Action(*kind, map_all(params)),
            Type::Tuple(types) => Type::Tuple(map_all(types)),
            Type::Fn(kind, params, rettype) => Type::Fn(*kind, map_all(params), map(rettype)),
            Type::Class(kind, dll, path, name, base, types) => Type::Class(
                kind.clone(),
                dll.clone(),
                path.clone(),
                name.clone(),
                base.clone(),
                map_all(types),
            ),
            Type::Trait(path, name, args) => Type::Trait(path.clone(), name.clone(), map_all(args)),
            Type::Dyn(of) => of.with_args(map_all(&of.args)),
            ty => ty.clone(),
        }
    }

    /// 型の宣言の型引数が含まれるか。関数の型引数は含まない
    pub fn uses_type_param(&self) -> bool {
        matches!(self, Type::Param(param) if !param.is_method)
            || (self.contents().iter()).any(|ty| ty.get_type().uses_type_param())
    }

    /// 型の宣言か関数の型引数が含まれるか
    pub fn uses_any_param(&self) -> bool {
        matches!(self, Type::Param(_))
            || (self.contents().iter()).any(|ty| ty.get_type().uses_any_param())
    }

    /// 決まっていない部分を推論すると、`other`と同じ型になる可能性があるか
    pub fn may_equal(&self, other: &Type) -> bool {
        let may_equal = |l: &RRType, r: &RRType| l.get_type().may_equal(&r.get_type());
        let all_may_equal = |l: &[RRType], r: &[RRType]| {
            l.len() == r.len() && l.iter().zip(r).all(|(l, r)| may_equal(l, r))
        };
        match (self, other) {
            (Type::Unknown, _) | (_, Type::Unknown) => true,
            (Type::Numeric(l), Type::Numeric(r)) => l == r || [l, r].contains(&&Numeric::Integer),
            (Type::Float(l), Type::Float(r)) => l == r || [l, r].contains(&&Float::F),
            (Type::Box(l), Type::Box(r))
            | (Type::Owned(l), Type::Owned(r))
            | (Type::Vec(l), Type::Vec(r)) => may_equal(l, r),
            (Type::Ptr(lkind, l), Type::Ptr(rkind, r)) => lkind == rkind && may_equal(l, r),
            (Type::Array(l, llen), Type::Array(r, rlen)) => llen == rlen && may_equal(l, r),
            (
                Type::Fn(_, lparams, lret) | Type::Closure(lparams, lret),
                Type::Fn(_, rparams, rret) | Type::Closure(rparams, rret),
            ) => all_may_equal(lparams, rparams) && may_equal(lret, rret),
            (Type::Tuple(l), Type::Tuple(r)) => all_may_equal(l, r),
            (Type::Dyn(l), Type::Dyn(r)) => {
                l.kind == r.kind && l.is_same_definition(r) && all_may_equal(&l.args, &r.args)
            }
            (Type::Class(.., largs), Type::Class(.., rargs))
                if !largs.is_empty() && largs.len() == rargs.len() =>
            {
                self.is_same_definition(other) && all_may_equal(largs, rargs)
            }
            // `System.EventHandler`のように、名前の付いたデリゲートにもできる
            (Type::Closure(..), Type::Class(_, Some(_), ..))
            | (Type::Class(_, Some(_), ..), Type::Closure(..)) => true,
            _ => self == other,
        }
    }

    /// この型を定義したモジュール。.NETの型と、言語に組み込まれている型の場合は`None`
    pub fn definition_path(&self) -> Option<&[String]> {
        match self {
            Type::Class(_, None, path, ..) | Type::Enum(None, path, _) => Some(path),
            _ => None,
        }
    }

    /// 型引数を除いて、同じ型か
    pub fn is_same_definition(&self, other: &Type) -> bool {
        match (self, other) {
            (Type::Class(kl, rl, pl, nl, ..), Type::Class(kr, rr, pr, nr, ..)) => {
                kl == kr && rl == rr && pl == pr && nl == nr
            }
            (Type::Trait(pl, nl, _), Type::Trait(pr, nr, _)) => pl == pr && nl == nr,
            (Type::Dyn(l), Type::Dyn(r)) => l.kind == r.kind && l.is_same_definition(r),
            _ => false,
        }
    }

    /// メソッドを、.NETのライブラリから探せる型か
    pub fn is_foreign(&self) -> bool {
        matches!(
            self,
            Type::Class(_, Some(_), ..)
                | Type::Enum(Some(_), ..)
                | Type::Vec(_)
                | Type::Array(..)
                | Type::Tuple(_)
                | Type::Fn(..)
        ) || self.dotnet_name().is_some()
    }

    /// 値型かどうか。値型のメソッドやフィールドを使うには、値ではなくアドレスが必要になる
    pub fn is_valuetype(&self) -> bool {
        matches!(
            self,
            Type::Numeric(_)
                | Type::Float(_)
                | Type::Bool
                | Type::Char
                | Type::Unit
                | Type::Tuple(_)
                | Type::Enum(..)
                | Type::Owned(_)
                | Type::Class(ClassKind::Struct, ..)
        )
    }

    /// 値型の可能性があるか。型引数の場合は、値型と同じ命令で、どちらの型も扱える
    pub fn may_be_valuetype(&self) -> bool {
        self.is_valuetype() || matches!(self, Type::Param(_))
    }

    /// `System`名前空間にあるクラス
    pub fn system_class(name: &str) -> Type {
        Type::Class(
            ClassKind::Class,
            Some(Dll::new("System.Runtime", DllOrigin::Framework)),
            vec!["System".to_string()],
            name.to_string(),
            None,
            vec![],
        )
    }

    /// 言語に組み込まれている型の、.NETでの名前。名前空間は`System`になる
    pub fn dotnet_name(&self) -> Option<&'static str> {
        Some(match self {
            Type::Numeric(ty) => ty.dotnet_name(),
            Type::Float(Float::F64 | Float::F) => "Double",
            Type::Float(Float::F32) => "Single",
            Type::Bool => "Boolean",
            Type::Char => "Char",
            Type::String => "String",
            _ => return None,
        })
    }

    /// 言語に組み込まれている型の場合は、`System`名前空間にある`name`を表す型
    pub fn from_dotnet_name(name: &str) -> Option<Type> {
        let mut integers = Numeric::ALL.into_iter();
        if let Some(ty) = integers.find(|ty| ty.dotnet_name() == name) {
            return Some(Type::Numeric(ty));
        }
        Some(match name {
            "Double" => Type::Float(Float::F64),
            "Single" => Type::Float(Float::F32),
            "Boolean" => Type::Bool,
            "Char" => Type::Char,
            "String" => Type::String,
            "Action" => Type::Fn(FnKind::Local, vec![], RRType::new(Type::Unit)),
            _ => return None,
        })
    }

    /// 型の指定のない数値リテラルの型を、`to`型にする場合に、よく使う型からどれだけ離れているか。
    /// `i32`と`f64`、`i64`と`f32`、残りの型の順番に優先する
    pub fn literal_distance(&self, to: &Type) -> usize {
        match (self, to) {
            (Type::Numeric(Numeric::Integer), Type::Numeric(Numeric::I64))
            | (Type::Float(Float::F), Type::Float(Float::F32)) => 1,
            (Type::Numeric(Numeric::Integer), Type::Numeric(ty)) if *ty != Numeric::I32 => 2,
            _ => 0,
        }
    }

    /// 0から始まる値だけの整数の型か
    pub fn is_unsigned(&self) -> bool {
        matches!(self, Type::Numeric(ty) if ty.is_unsigned())
    }

    /// .NETの関数の宣言での型。値を返さない`fn`型は、`System.Action`を表す
    pub fn into_foreign(self) -> Type {
        match self {
            Type::Fn(kind, params, rettype) if rettype.is_type(&Type::Unit) => {
                Type::Action(kind, params)
            }
            ty => ty,
        }
    }

    /// `System.IDisposable`を実装している.NETのクラスの場合は、値を所有する型
    pub fn into_owned(self) -> Type {
        match self {
            Type::Class(ref kind, ..) if kind.is_disposable() => Type::Owned(RRType::new(self)),
            ty => ty,
        }
    }

    /// 値を所有する.NETのクラスの場合は、所有しない型
    pub fn into_shared(self) -> Type {
        match self {
            Type::Owned(ty) => ty.get_type(),
            ty => ty,
        }
    }

    /// .NETのジェネリックな型の型引数や、`extern`の中の型として使う場合の型。.NETには、値を所有する型はない
    pub fn into_foreign_arg(self) -> Type {
        let map = |ty: &RRType| ty.to_foreign_arg();
        let map_all = |types: &[RRType]| types.iter().map(map).collect();
        match &self {
            Type::Owned(ty) => ty.get_type(),
            Type::Vec(ty) => Type::Vec(map(ty)),
            Type::ForeignArray(ty) => Type::ForeignArray(map(ty)),
            Type::Ptr(kind, ty) => Type::Ptr(*kind, map(ty)),
            Type::Action(kind, params) => Type::Action(*kind, map_all(params)),
            Type::Tuple(types) => Type::Tuple(map_all(types)),
            Type::Fn(kind, params, rettype) => Type::Fn(*kind, map_all(params), map(rettype)),
            _ => self,
        }
    }

    /// `System.Object`か。全ての型の値を入れられる
    pub fn is_object(&self) -> bool {
        self.il_keyword() == Some("object")
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Numeric {
    /// 型の指定のない整数リテラル。決まらなかった場合は`i32`とする
    Integer,
    I8,
    I16,
    I32,
    I64,
    U8,
    U16,
    U32,
    U64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Float {
    F,
    F32,
    F64,
}

pub type FloatLit = String;

/// 配列の長さ。`[T; N]`のように定数を書いた場合は、全てのファイルを解析した後で、`N`の値に決まる
#[derive(Clone, Debug, Default)]
pub struct ArrayLen(Rc<Cell<Option<usize>>>);

impl ArrayLen {
    pub fn new(len: usize) -> Self {
        ArrayLen(Rc::new(Cell::new(Some(len))))
    }

    pub fn set(&self, len: usize) {
        self.0.set(Some(len));
    }

    /// まだ決まっていない場合と、エラーで決まらなかった場合は`0`
    pub fn get(&self) -> usize {
        self.0.get().unwrap_or_default()
    }
}

impl PartialEq for ArrayLen {
    fn eq(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.0, &other.0) || self.0.get().is_some_and(|len| Some(len) == other.0.get())
    }
}

impl Eq for ArrayLen {}

/// `{:#}`では、型があるモジュールか、自作の`.dll`も表示する
impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Type::Class(kind, ..) if kind.is_disposable() => {
                write!(f, "Shared<")?;
                self.fmt_name(f)?;
                write!(f, ">")
            }
            Type::Owned(ty) => ty.get_type().fmt_name(f),
            ty if let Some(item) = ty.slice_item() => {
                write!(f, "&[")?;
                fmt::Display::fmt(&item.get_type(), f)?;
                write!(f, "]")
            }
            Type::Class(..) | Type::Enum(..) => self.fmt_name(f),
            Type::Box(t) if f.alternate() => write!(f, "Box<{:#}>", t.get_type()),
            Type::Vec(t) if f.alternate() => write!(f, "Vec<{:#}>", t.get_type()),
            Type::Array(t, len) => {
                write!(f, "[")?;
                fmt::Display::fmt(&t.get_type(), f)?;
                match len {
                    Some(len) => write!(f, "; {}]", len.get()),
                    None => write!(f, "; _]"),
                }
            }
            Type::ForeignArray(t) if f.alternate() => write!(f, "[{:#}]", t.get_type()),
            Type::Ptr(kind, t) => {
                write!(f, "{kind}")?;
                fmt_no_bounds(&t.get_type(), f)
            }
            Type::Numeric(ty) => write!(f, "{}", ty.name()),
            Type::Float(Float::F) => write!(f, "{{float}}"),
            Type::Float(Float::F32) => write!(f, "f32"),
            Type::Float(Float::F64) => write!(f, "f64"),
            Type::Bool => write!(f, "bool"),
            Type::Char => write!(f, "char"),
            Type::String => write!(f, "string"),
            Type::Box(t) => write!(f, "Box<{}>", t.get_type()),
            Type::Vec(t) => write!(f, "Vec<{}>", t.get_type()),
            Type::ForeignArray(t) => write!(f, "[{}]", t.get_type()),
            Type::Fn(kind, params, rettype) => {
                write!(f, "fn(")?;
                fmt_types(params, f)?;
                write!(f, ")")?;
                fmt_rettype(&rettype.get_type(), f)?;
                write!(f, "{kind}")
            }
            Type::Action(kind, params) => {
                write!(f, "fn(")?;
                fmt_types(params, f)?;
                write!(f, "){kind}")
            }
            Type::Dyn(of) => {
                write!(f, "dyn ")?;
                if f.alternate() {
                    fmt_path(&of.path, f)?;
                }
                write!(f, "{}", of.name)?;
                if !of.args.is_empty() {
                    write!(f, "<")?;
                    fmt_types(&of.args[..of.arity()], f)?;
                    for (i, (name, ty)) in of.assoc_types().enumerate() {
                        let is_first = i == 0 && of.arity() == 0;
                        write!(f, "{}{name} = ", if is_first { "" } else { ", " })?;
                        fmt::Display::fmt(&ty.get_type(), f)?;
                    }
                    write!(f, ">")?;
                }
                write!(f, "{}", of.kind)
            }
            Type::Closure(params, rettype) => {
                write!(f, "|")?;
                fmt_types(params, f)?;
                write!(f, "|")?;
                match rettype.get_type() {
                    Type::Unit | Type::Never | Type::Unknown => write!(f, " .."),
                    rettype => fmt_rettype(&rettype, f),
                }
            }
            Type::Unit => write!(f, "()"),
            Type::Tuple(types) => {
                write!(f, "(")?;
                fmt_types(types, f)?;
                write!(f, "{})", if types.len() == 1 { "," } else { "" })
            }
            Type::Never => write!(f, "!"),
            Type::Unknown => write!(f, "_"),
            Type::Param(param) => write!(f, "{}", param.name),
            Type::Trait(_, name, args) => {
                write!(f, "{name}")?;
                fmt_type_args(args, f)
            }
            Type::RRIdent(n) => write!(f, "RRIdent<{}>", n),
        }
    }
}

impl Type {
    /// クラス、構造体、`enum`の名前
    fn fmt_name(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let (dll, path, name) = match self {
            Type::Enum(dll, path, name) => (dll, path, name.to_string()),
            Type::Class(kind, dll, path, name, ..) => (dll, path, kind.full_name(name)),
            _ => return Ok(()),
        };
        if f.alternate()
            && let Some(dll) = dll
        {
            if dll.is_linked() {
                write!(f, "[{}]", dll.name)?;
            }
            path.iter()
                .try_for_each(|segment| write!(f, "{segment}."))?;
        } else if f.alternate() {
            fmt_path(path, f)?;
        }
        write!(
            f,
            "{}",
            name.split('/')
                .map(strip_arity)
                .collect::<Vec<_>>()
                .join("::")
        )?;
        fmt_type_args(&self.type_args(), f)
    }
}

/// プログラムかライブラリの、モジュールの名前。e.g. `crate::shapes::`
fn fmt_path(path: &[String], f: &mut fmt::Formatter) -> fmt::Result {
    write!(f, "{}::", shown_crate(path))?;
    path[crate_root(path).len()..]
        .iter()
        .try_for_each(|segment| write!(f, "{segment}::"))
}

/// `<`と`>`で囲んだ型引数。ない場合は、何も出力しない
fn fmt_type_args(args: &[RRType], f: &mut fmt::Formatter) -> fmt::Result {
    if args.is_empty() {
        return Ok(());
    }
    write!(f, "<")?;
    fmt_types(args, f)?;
    write!(f, ">")
}

/// `, `で区切った型の並び
fn fmt_types(types: &[RRType], f: &mut fmt::Formatter) -> fmt::Result {
    for (i, ty) in types.iter().enumerate() {
        write!(f, "{}", if i == 0 { "" } else { ", " })?;
        fmt::Display::fmt(&ty.get_type(), f)?;
    }
    Ok(())
}

/// e.g. ` -> i32`
fn fmt_rettype(ty: &Type, f: &mut fmt::Formatter) -> fmt::Result {
    if *ty == Type::Unit {
        return Ok(());
    }
    write!(f, " -> ")?;
    fmt_no_bounds(ty, f)
}

/// `&`や`->`の後ろの型。`fn() + Send`や`dyn Task + Send`の場合は、どこまでが1つの型なのか分かるように、`()`で囲む
fn fmt_no_bounds(ty: &Type, f: &mut fmt::Formatter) -> fmt::Result {
    if ty.fn_kind() == Some(FnKind::Send)
        && matches!(ty, Type::Fn(..) | Type::Action(..) | Type::Dyn(_))
    {
        write!(f, "(")?;
        fmt::Display::fmt(ty, f)?;
        write!(f, ")")
    } else {
        fmt::Display::fmt(ty, f)
    }
}

/// `fn`型の仮引数と戻り値の型。戻らない場合は、戻り値の型は含まない
pub(super) fn fn_types(params: &[RRType], rettype: &RRType) -> Vec<RRType> {
    params
        .iter()
        .chain([rettype].into_iter().filter(|ty| !ty.is_type(&Type::Never)))
        .cloned()
        .collect()
}

/// 配列の長さの上限。.NETの`System.Array.MaxLength`と同じ
pub const MAX_ARRAY_LEN: usize = 0x7fff_ffc7;

/// 1つの型に含まれる型の数の上限。`let b = (a, a); let c = (b, b);`のように続けると、
/// 短いプログラムでも型が大きくなり、コンパイルが終わらなくなる
const MAX_TYPE_SIZE: usize = 1000;

/// `fn`型の仮引数の数の上限。`System.Action`などの、型引数の数で決まる
pub const MAX_FN_PARAMS: usize = 16;

/// タプルの値の数の上限。`System.ValueTuple`は、8個目からは別のタプルの中に入れるようになっている
pub const MAX_TUPLE_LEN: usize = 7;
/// `&mut T`を使える場所の説明
pub const MUT_REF_USAGE: &str =
    "a `&mut` reference can only be used as a variable, a parameter or a result";

impl Type {
    /// 言語に組み込まれている、値そのものを表す型か
    pub fn is_primitive(&self) -> bool {
        matches!(
            self,
            Type::Numeric(_) | Type::Float(_) | Type::Bool | Type::Char | Type::String
        )
    }

    /// `Copy`を実装しなくても、コピーして使う型か。自分で定義した型は、`Program::is_copy`で調べる
    pub fn copyable(&self) -> bool {
        match &self {
            Type::Numeric(_)                           |
            Type::Float(_)                             |
            Type::Bool                                 |
            Type::Char                                 |
            Type::String                               |
            Type::Class(ClassKind::Class, ..)          |
            Type::Class(ClassKind::Disposable, ..)     |
            Type::Class(ClassKind::NestedClass { .. }, ..) |
            // .NETの構造体と`enum`は、いつでもコピーできる
            Type::Class(ClassKind::Struct, Some(_), ..) |
            Type::Enum(Some(_), ..)                    |
            Type::Fn(..)                               |
            Type::Closure(..)                          |
            Type::Action(..)                           |
            Type::Unit                                 |
            Type::Never                                |
            Type::Ptr(..)                               => true,

            Type::Class(ClassKind::Struct, ..)         |
            Type::Enum(..)                             |
            Type::Box(_)                               |
            Type::Owned(_)                             |
            Type::Vec(_)                               |
            Type::Array(..)                            |
            // 中の値が、`Copy`を実装しているとは限らない
            Type::Dyn(_)                               |
            // 全ての値が`Copy`の場合は、`Copy`になる
            Type::Tuple(_)                             |
            Type::ForeignArray(_)                      |
            Type::Param(_)                             |
            Type::Trait(..)                            |
            Type::Unknown                              |
            Type::RRIdent(..)                          => false,
        }
    }
}

impl Numeric {
    /// `Integer`以外の型
    pub const ALL: [Numeric; 8] = [
        Numeric::I8,
        Numeric::I16,
        Numeric::I32,
        Numeric::I64,
        Numeric::U8,
        Numeric::U16,
        Numeric::U32,
        Numeric::U64,
    ];

    pub fn name(self) -> &'static str {
        match self {
            Numeric::Integer => "{integer}",
            Numeric::I8 => "i8",
            Numeric::I16 => "i16",
            Numeric::I32 => "i32",
            Numeric::I64 => "i64",
            Numeric::U8 => "u8",
            Numeric::U16 => "u16",
            Numeric::U32 => "u32",
            Numeric::U64 => "u64",
        }
    }

    /// 全ての値が、`other`型の範囲に入るか
    pub fn fits_in(self, other: Numeric) -> bool {
        let (from, to) = (self.shape(), other.shape());
        match (from.0, to.0) {
            (true, false) => false,
            (false, true) => from.1 < to.1,
            _ => from.1 <= to.1,
        }
    }

    /// 符号があるかと、ビット数
    fn shape(self) -> (bool, u32) {
        match self {
            Numeric::I8 => (true, 8),
            Numeric::I16 => (true, 16),
            Numeric::Integer | Numeric::I32 => (true, 32),
            Numeric::I64 => (true, 64),
            Numeric::U8 => (false, 8),
            Numeric::U16 => (false, 16),
            Numeric::U32 => (false, 32),
            Numeric::U64 => (false, 64),
        }
    }

    pub fn from_name(name: &str) -> Option<Numeric> {
        Self::ALL.into_iter().find(|ty| ty.name() == name)
    }

    fn dotnet_name(self) -> &'static str {
        match self {
            Numeric::Integer | Numeric::I32 => "Int32",
            Numeric::I8 => "SByte",
            Numeric::I16 => "Int16",
            Numeric::I64 => "Int64",
            Numeric::U8 => "Byte",
            Numeric::U16 => "UInt16",
            Numeric::U32 => "UInt32",
            Numeric::U64 => "UInt64",
        }
    }

    pub fn to_ilstr(self) -> &'static str {
        match self {
            Numeric::Integer | Numeric::I32 => "int32",
            Numeric::I8 => "int8",
            Numeric::I16 => "int16",
            Numeric::I64 => "int64",
            Numeric::U8 => "uint8",
            Numeric::U16 => "uint16",
            Numeric::U32 => "uint32",
            Numeric::U64 => "uint64",
        }
    }

    /// スタックにある整数を、この型にする命令。範囲に入らない部分は捨てる。`i64`と`u64`は、符号のある値として拡張する
    pub fn conv_inst(self) -> Inst {
        match self {
            Numeric::Integer | Numeric::I32 => Inst::ConvI4,
            Numeric::I8 => Inst::ConvI1,
            Numeric::I16 => Inst::ConvI2,
            Numeric::U8 => Inst::ConvU1,
            Numeric::U16 => Inst::ConvU2,
            Numeric::U32 => Inst::ConvU4,
            Numeric::I64 | Numeric::U64 => Inst::ConvI8,
        }
    }

    /// スタックにある整数を、上の桁を0で埋めて、64ビットにする命令
    pub fn zero_extend_insts(self) -> &'static [Inst] {
        match self {
            Numeric::I8 | Numeric::U8 => &[Inst::ConvU1, Inst::ConvU8],
            Numeric::I16 | Numeric::U16 => &[Inst::ConvU2, Inst::ConvU8],
            Numeric::Integer | Numeric::I32 | Numeric::U32 => &[Inst::ConvU4, Inst::ConvU8],
            Numeric::I64 | Numeric::U64 => &[],
        }
    }

    /// 最小値と最大値
    pub fn range(self) -> (i128, i128) {
        match self {
            Numeric::Integer | Numeric::I32 => (i32::MIN.into(), i32::MAX.into()),
            Numeric::I8 => (i8::MIN.into(), i8::MAX.into()),
            Numeric::I16 => (i16::MIN.into(), i16::MAX.into()),
            Numeric::I64 => (i64::MIN.into(), i64::MAX.into()),
            Numeric::U8 => (0, u8::MAX.into()),
            Numeric::U16 => (0, u16::MAX.into()),
            Numeric::U32 => (0, u32::MAX.into()),
            Numeric::U64 => (0, u64::MAX.into()),
        }
    }

    pub fn is_unsigned(self) -> bool {
        self.range().0 == 0
    }

    pub fn bits(self) -> i32 {
        match self {
            Numeric::I8 | Numeric::U8 => 8,
            Numeric::I16 | Numeric::U16 => 16,
            Numeric::Integer | Numeric::I32 | Numeric::U32 => 32,
            Numeric::I64 | Numeric::U64 => 64,
        }
    }

    /// 64ビットの整数か。それ以外の整数は、スタックでは32ビットになる
    pub fn is_long(self) -> bool {
        matches!(self, Numeric::I64 | Numeric::U64)
    }

    /// 32ビットより小さい整数か。スタックにある計算の結果は、範囲を超えることがある
    pub fn is_small(self) -> bool {
        matches!(
            self,
            Numeric::I8 | Numeric::I16 | Numeric::U8 | Numeric::U16
        )
    }
}

impl Float {
    pub fn to_ilstr(self) -> String {
        match self {
            Float::F32 => "float32".to_string(),
            Float::F64 => "float64".to_string(),
            Float::F => "float64".to_string(), // 指定のない浮動小数点数リテラルは`f64`とする
        }
    }
}

/// 式や変数の型。複製したものは、元と同じ型を表す。
/// 型推論で`set_same`を使うと、別々の型も同じ型になり、どれか1つの型が決まれば、全ての型が決まる
#[derive(Clone)]
pub struct RRType {
    inner: Rc<RefCell<TypeCell>>,
}

enum TypeCell {
    Type(Type),
    /// 別の型と同じ
    Same(RRType),
}

impl PartialEq for RRType {
    fn eq(&self, other: &Self) -> bool {
        self.is_same(other) || self.with_type(|l| other.with_type(|r| l == r))
    }
}

impl Eq for RRType {}

impl fmt::Debug for RRType {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        self.get_type().fmt(f)
    }
}

impl RRType {
    pub fn new(ty: Type) -> Self {
        RRType {
            inner: Rc::new(RefCell::new(TypeCell::Type(ty))),
        }
    }

    /// `Same`をたどった先にある、`Type`を持つもの
    fn root(&self) -> RRType {
        let next = match &*self.inner.borrow() {
            TypeCell::Type(_) => return self.clone(),
            TypeCell::Same(next) => next.clone(),
        };
        let root = next.root();
        // 次からは、たどらなくてもよいようにする
        self.inner.replace(TypeCell::Same(root.clone()));
        root
    }

    pub fn get_type(&self) -> Type {
        // TODO: cloneしないで参照を返す
        self.with_type(Type::clone)
    }

    /// 型を複製しないで、`f`に渡す。`f`の中では、型を変えられない
    pub fn with_type<T>(&self, f: impl FnOnce(&Type) -> T) -> T {
        match &*self.root().inner.borrow() {
            TypeCell::Type(ty) => f(ty),
            TypeCell::Same(_) => unreachable!(),
        }
    }

    /// `get_type() == *ty`と同じ。型を複製しないので、多くの型と比べる場合に使う
    pub fn is_type(&self, ty: &Type) -> bool {
        self.with_type(|own| own == ty)
    }

    pub fn set_type(&self, ty: Type) {
        self.root().inner.replace(TypeCell::Type(ty));
    }

    /// これまでに同じ型だと分かったものも含めて、`other`と同じ型にする
    pub fn set_same(&self, other: &RRType) {
        let (root, other) = (self.root(), other.root());
        if !Rc::ptr_eq(&root.inner, &other.inner) {
            root.inner.replace(TypeCell::Same(other));
        }
    }

    /// `set_same`で、`other`と同じ型になっているか
    pub fn is_same(&self, other: &RRType) -> bool {
        Rc::ptr_eq(&self.root().inner, &other.root().inner)
    }

    /// `other`と同じ型変数が、この型に含まれるか
    pub fn contains(&self, other: &RRType) -> bool {
        self.is_same(other)
            || self.with_type(|ty| ty.contents().iter().any(|ty| ty.contains(other)))
    }

    /// 宣言に含まれる型引数を、実際の型に置き換える。推論した結果で宣言が変わらないように、型引数以外は複製する
    pub fn substitute(&self, args: TypeArgs) -> RRType {
        self.map_params(&|param| args.get(param).cloned())
    }

    pub fn map_params(&self, f: &dyn Fn(&TypeParam) -> Option<RRType>) -> RRType {
        match self.get_type() {
            Type::Param(param) => f(&param).unwrap_or_else(|| self.clone()),
            ty => RRType::new(ty.map_params(f)),
        }
    }

    /// ILで、他の場所から宣言を指定する時の型。型引数は、名前ではなく番号で表す
    pub fn to_declared(&self) -> RRType {
        self.map_params(&|param| {
            Some(RRType::new(Type::Param(TypeParam {
                name: String::new(),
                ..param.clone()
            })))
        })
    }

    /// 参照の場合は、参照先の型
    pub fn auto_deref(self) -> RRType {
        match self.get_type() {
            Type::Ptr(_, ty) => ty.auto_deref(),
            _ => self,
        }
    }

    /// 後ろに進まない場合は、値がなければ`Never`にする
    pub fn or_never(self, diverges: bool) -> RRType {
        if diverges && self.get_type() == Type::Unit {
            RRType::new(Type::Never)
        } else {
            self
        }
    }

    /// `Type::into_foreign_arg`と同じ。決まっていない部分は、元と同じ型を表す
    pub fn to_foreign_arg(&self) -> RRType {
        match self.get_type() {
            Type::Owned(ty) => ty,
            ty if ty.contents().is_empty() => self.clone(),
            ty => RRType::new(ty.into_foreign_arg()),
        }
    }

    pub fn to_ilstr(&self) -> String {
        self.with_type(Type::to_ilstr)
    }
}
