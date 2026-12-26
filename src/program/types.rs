//! Adelieの型

use crate::dotnet::assembly::strip_arity;
use crate::program::class::ClassKind;
use crate::standard::is_std;
use std::cell::RefCell;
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

#[derive(Clone, Debug, Eq)]
pub enum Type {
    Numeric(Numeric),
    Float(Float),
    Bool,
    Char,
    String,
    // TODO: Classにする
    Enum(Option<String>, Vec<String>, String), // (dll, path, name)
    // TODO: Rc<RefCell<Class<'a>>>を持たせることを検討
    // ジェネリックな型の名前は、.NETと同じように、型引数の数を含む。e.g. `` Dictionary`2 ``
    Class(
        ClassKind,
        Option<String>,
        Vec<String>,
        String,
        Option<RRType>,
        Vec<RRType>,
    ), // (kind, dll, path, name, base, args)
    Box(RRType),
    Vec(RRType),
    /// .NETの配列。ライブラリの関数の引数と戻り値だけに使う。呼び出す時に、`Vec`と相互に変換する
    Array(RRType),
    /// .NETの`System.Action`。中身は、仮引数の型。ライブラリの関数の引数と戻り値だけに使う。
    /// 呼び出す時に、`fn`型と相互に変換する
    Action(Vec<RRType>),
    Ptr(RRType),
    /// `fn(i32) -> bool`のような関数の型。中身は、仮引数と戻り値の型。値は、.NETのデリゲートになる
    Fn(Vec<RRType>, RRType),
    /// どのデリゲートにするかが決まっていない、クロージャか関数。中身は、仮引数と戻り値の型
    Closure(Vec<RRType>, RRType),
    /// 値が1つしかない`()`型。値を返さない関数や式の型になる。ILでの表し方は、`codegen/unit.rs`で説明している
    Unit,
    /// `return`や`panic!`のように、後ろに進まない式の型
    Never,
    Unknown,
    Param(TypeParam),
    /// トレイト。`T: Show`などの条件だけに使い、値の型にはならない
    Trait(Vec<String>, String), // (path, name)

    /// 名前で指定した型。構文解析が終わった時に、名前が指す型に置き換える
    RRIdent(String),
}

// dllと継承元クラスは無視して比較する
impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Type::Numeric(nl), Type::Numeric(nr)) => nl == nr,
            (Type::Float(fl), Type::Float(fr)) => fl == fr,
            (Type::Bool, Type::Bool) => true,
            (Type::Char, Type::Char) => true,
            (Type::String, Type::String) => true,
            // .NETの型は、同じ型を別の名前の`.dll`からも参照できるので、`.dll`の名前は比べない
            (Type::Enum(rl, pl, nl), Type::Enum(rr, pr, nr)) => {
                rl.is_some() == rr.is_some() && pl == pr && nl == nr
            }
            (Type::Class(kl, rl, pl, nl, _, al), Type::Class(kr, rr, pr, nr, _, ar)) => {
                kl == kr && rl.is_some() == rr.is_some() && pl == pr && nl == nr && al == ar
            }
            (Type::Box(l), Type::Box(r)) => l == r,
            (Type::Vec(l), Type::Vec(r)) => l == r,
            (Type::Array(l), Type::Array(r)) => l == r,
            (Type::Ptr(l), Type::Ptr(r)) => l == r,
            (Type::Fn(lparams, lret), Type::Fn(rparams, rret))
            | (Type::Closure(lparams, lret), Type::Closure(rparams, rret)) => {
                lparams == rparams && lret == rret
            }
            (Type::Action(lparams), Type::Action(rparams)) => lparams == rparams,
            (Type::Unit, Type::Unit) => true,
            (Type::Never, Type::Never) => true,
            (Type::Unknown, Type::Unknown) => true,
            (Type::Param(l), Type::Param(r)) => l == r,
            (Type::Trait(pl, nl), Type::Trait(pr, nr)) => pl == pr && nl == nr,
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
            (Type::Box(l), Type::Box(r)) | (Type::Ptr(l), Type::Ptr(r)) => {
                l.get_type().accepts(&r.get_type())
            }
            _ => self == value,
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
            None
        }
    }

    /// `base`を継承している場合は、継承関係がどれだけ離れているかを返す
    pub fn distance_to_base(&self, base: &Type) -> Option<usize> {
        match (self, base) {
            (Type::Box(l), Type::Box(r)) | (Type::Ptr(l), Type::Ptr(r)) => {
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
            Type::Ptr(ty) => ty.get_type().auto_deref(),
            ty => ty,
        }
    }

    /// 継承元クラス
    pub fn base(&self) -> Option<Type> {
        match self {
            Type::Class(.., base, _) => base.as_ref().map(|base| base.get_type()),
            _ => None,
        }
    }

    /// この型に直接含まれる型
    pub fn contents(&self) -> Vec<&RRType> {
        match self {
            Type::Box(ty) | Type::Vec(ty) | Type::Array(ty) | Type::Ptr(ty) => vec![ty],
            Type::Fn(params, rettype) | Type::Closure(params, rettype) => {
                params.iter().chain([rettype]).collect()
            }
            Type::Class(.., args) | Type::Action(args) => args.iter().collect(),
            _ => vec![],
        }
    }

    /// 型推論で決まらなかった部分があるか
    pub fn has_unknown(&self) -> bool {
        *self == Type::Unknown || self.contents().iter().any(|ty| ty.get_type().has_unknown())
    }

    /// .NETの型としての型引数
    pub fn type_args(&self) -> Vec<RRType> {
        match self {
            Type::Vec(ty) => vec![ty.clone()],
            Type::Class(.., args) | Type::Action(args) => args.clone(),
            Type::Fn(params, rettype) => fn_types(params, rettype),
            _ => vec![],
        }
    }

    /// プログラムで、型の名前の後ろに書く型引数の数。`System::Action`には、`()`型の戻り値を書かない
    pub fn arity(&self) -> usize {
        match self {
            Type::Fn(params, rettype) if rettype.is_type(&Type::Unit) => params.len(),
            ty => ty.type_args().len(),
        }
    }

    /// 宣言に含まれる型引数を、実際の型に置き換える
    pub fn substitute(&self, args: TypeArgs) -> Type {
        self.map_params(&|param| args.get(param).cloned())
    }

    /// 型に含まれる型引数を、`f`が返す型に置き換える。`None`の場合は置き換えない
    pub fn map_params(&self, f: &dyn Fn(&TypeParam) -> Option<RRType>) -> Type {
        let map = |ty: &RRType| ty.map_params(f);
        let map_all = |types: &[RRType]| types.iter().map(map).collect();
        match self {
            Type::Param(param) => f(param).map_or_else(|| self.clone(), |ty| ty.get_type()),
            Type::Box(ty) => Type::Box(map(ty)),
            Type::Vec(ty) => Type::Vec(map(ty)),
            Type::Array(ty) => Type::Array(map(ty)),
            Type::Ptr(ty) => Type::Ptr(map(ty)),
            Type::Action(params) => Type::Action(map_all(params)),
            Type::Fn(params, rettype) => Type::Fn(map_all(params), map(rettype)),
            Type::Class(kind, dll, path, name, base, types) => Type::Class(
                kind.clone(),
                dll.clone(),
                path.clone(),
                name.clone(),
                base.clone(),
                map_all(types),
            ),
            ty => ty.clone(),
        }
    }

    /// 決まっていない部分を推論すると、`other`と同じ型になる可能性があるか
    pub fn may_equal(&self, other: &Type) -> bool {
        let may_equal = |l: &RRType, r: &RRType| l.get_type().may_equal(&r.get_type());
        match (self, other) {
            (Type::Unknown, _) | (_, Type::Unknown) => true,
            (Type::Numeric(l), Type::Numeric(r)) => l == r || [l, r].contains(&&Numeric::Integer),
            (Type::Float(l), Type::Float(r)) => l == r || [l, r].contains(&&Float::F),
            (Type::Box(l), Type::Box(r))
            | (Type::Vec(l), Type::Vec(r))
            | (Type::Ptr(l), Type::Ptr(r)) => may_equal(l, r),
            (
                Type::Fn(lparams, lret) | Type::Closure(lparams, lret),
                Type::Fn(rparams, rret) | Type::Closure(rparams, rret),
            ) => {
                lparams.len() == rparams.len()
                    && lparams.iter().zip(rparams).all(|(l, r)| may_equal(l, r))
                    && may_equal(lret, rret)
            }
            (Type::Class(.., largs), Type::Class(.., rargs))
                if !largs.is_empty() && largs.len() == rargs.len() =>
            {
                self.is_same_definition(other)
                    && largs.iter().zip(rargs).all(|(l, r)| may_equal(l, r))
            }
            // `System.EventHandler`のように、名前の付いたデリゲートにもできる
            (Type::Closure(..), Type::Class(_, Some(_), ..))
            | (Type::Class(_, Some(_), ..), Type::Closure(..)) => true,
            _ => self == other,
        }
    }

    /// 型引数を除いて、同じ型か
    pub fn is_same_definition(&self, other: &Type) -> bool {
        match (self, other) {
            (Type::Class(kl, rl, pl, nl, ..), Type::Class(kr, rr, pr, nr, ..)) => {
                kl == kr && rl.is_some() == rr.is_some() && pl == pr && nl == nr
            }
            _ => false,
        }
    }

    /// メソッドを、.NETのライブラリから探せる型か
    pub fn is_foreign(&self) -> bool {
        matches!(
            self,
            Type::Class(_, Some(_), ..) | Type::Enum(Some(_), ..) | Type::Vec(_) | Type::Fn(..)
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
                | Type::Enum(..)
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
            Some("System.Runtime".to_string()),
            vec!["System".to_string()],
            name.to_string(),
            None,
            vec![],
        )
    }

    /// 言語に組み込まれている型の、.NETでの名前。名前空間は`System`になる
    pub fn dotnet_name(&self) -> Option<&'static str> {
        Some(match self {
            Type::Numeric(Numeric::I32 | Numeric::Integer) => "Int32",
            Type::Numeric(Numeric::I64) => "Int64",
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
        Some(match name {
            "Int32" => Type::Numeric(Numeric::I32),
            "Int64" => Type::Numeric(Numeric::I64),
            "Double" => Type::Float(Float::F64),
            "Single" => Type::Float(Float::F32),
            "Boolean" => Type::Bool,
            "Char" => Type::Char,
            "String" => Type::String,
            "Action" => Type::Fn(vec![], RRType::new(Type::Unit)),
            _ => return None,
        })
    }

    /// .NETの関数の宣言での型。値を返さない`fn`型は、`System.Action`を表す
    pub fn into_foreign(self) -> Type {
        match self {
            Type::Fn(params, rettype) if rettype.is_type(&Type::Unit) => Type::Action(params),
            ty => ty,
        }
    }

    /// `System.Object`か。全ての型の値を入れられる
    pub fn is_object(&self) -> bool {
        self.il_keyword() == Some("object")
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Numeric {
    Integer,
    I32,
    I64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Float {
    F,
    F32,
    F64,
}

pub type FloatLit = String;

/// `{:#}`では、型があるモジュールも表示する
impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Type::Enum(dll, path, name) | Type::Class(_, dll, path, name, ..) => {
                if f.alternate() && dll.is_some() {
                    path.iter()
                        .try_for_each(|segment| write!(f, "{segment}."))?;
                } else if f.alternate() {
                    let is_std = is_std(path);
                    write!(f, "{}::", if is_std { "std" } else { "crate" })?;
                    path[is_std as usize..]
                        .iter()
                        .try_for_each(|segment| write!(f, "{segment}::"))?;
                }
                write!(
                    f,
                    "{}",
                    name.split('/')
                        .map(strip_arity)
                        .collect::<Vec<_>>()
                        .join("::")
                )?;
                let args = self.type_args();
                if !args.is_empty() {
                    write!(f, "<")?;
                    fmt_types(&args, f)?;
                    write!(f, ">")?;
                }
                Ok(())
            }
            Type::Box(t) if f.alternate() => write!(f, "Box<{:#}>", t.get_type()),
            Type::Vec(t) if f.alternate() => write!(f, "Vec<{:#}>", t.get_type()),
            Type::Array(t) if f.alternate() => write!(f, "[{:#}]", t.get_type()),
            Type::Ptr(t) if f.alternate() => write!(f, "&{:#}", t.get_type()),
            Type::Numeric(Numeric::Integer) => write!(f, "{{integer}}"),
            Type::Numeric(Numeric::I32) => write!(f, "i32"),
            Type::Numeric(Numeric::I64) => write!(f, "i64"),
            Type::Float(Float::F) => write!(f, "{{float}}"),
            Type::Float(Float::F32) => write!(f, "f32"),
            Type::Float(Float::F64) => write!(f, "f64"),
            Type::Bool => write!(f, "bool"),
            Type::Char => write!(f, "char"),
            Type::String => write!(f, "string"),
            Type::Box(t) => write!(f, "Box<{}>", t.get_type()),
            Type::Vec(t) => write!(f, "Vec<{}>", t.get_type()),
            Type::Array(t) => write!(f, "[{}]", t.get_type()),
            Type::Ptr(t) => write!(f, "&{}", t.get_type()),
            Type::Fn(params, rettype) => {
                write!(f, "fn(")?;
                fmt_types(params, f)?;
                write!(f, ")")?;
                fmt_rettype(&rettype.get_type(), f)
            }
            Type::Action(params) => {
                write!(f, "fn(")?;
                fmt_types(params, f)?;
                write!(f, ")")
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
            Type::Never => write!(f, "!"),
            Type::Unknown => write!(f, "_"),
            Type::Param(param) => write!(f, "{}", param.name),
            Type::Trait(_, name) => write!(f, "{name}"),
            Type::RRIdent(n) => write!(f, "RRIdent<{}>", n),
        }
    }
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
    fmt::Display::fmt(ty, f)
}

/// `fn`型の仮引数と戻り値の型。戻らない場合は、戻り値の型は含まない
pub(super) fn fn_types(params: &[RRType], rettype: &RRType) -> Vec<RRType> {
    params
        .iter()
        .chain([rettype].into_iter().filter(|ty| !ty.is_type(&Type::Never)))
        .cloned()
        .collect()
}

/// `fn`型の仮引数の数の上限。`System.Action`などの、型引数の数で決まる
pub const MAX_FN_PARAMS: usize = 16;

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
            Type::Class(ClassKind::NestedClass(_), ..) |
            // .NETの構造体と`enum`は、いつでもコピーできる
            Type::Class(ClassKind::Struct, Some(_), ..) |
            Type::Enum(Some(_), ..)                    |
            Type::Fn(..)                               |
            Type::Closure(..)                          |
            Type::Action(_)                            |
            Type::Unit                                 |
            Type::Never                                |
            Type::Ptr(_)                               => true,

            Type::Class(ClassKind::Struct, ..)         |
            Type::Enum(..)                             |
            Type::Box(_)                               |
            Type::Vec(_)                               |
            Type::Array(_)                             |
            Type::Param(_)                             |
            Type::Trait(..)                            |
            Type::Unknown                              |
            Type::RRIdent(..)                          => false,
        }
    }
}

impl Numeric {
    pub fn to_ilstr(&self) -> String {
        match self {
            Numeric::I32 => "int32".to_string(),
            Numeric::I64 => "int64".to_string(),
            Numeric::Integer => "int32".to_string(), // 指定のない整数リテラルは`i32`とする
        }
    }
}

impl Float {
    pub fn to_ilstr(&self) -> String {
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
        self.get_type() == other.get_type()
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
        match &*self.root().inner.borrow() {
            TypeCell::Type(ty) => ty.clone(),
            TypeCell::Same(_) => unreachable!(),
        }
    }

    /// `get_type() == *ty`と同じ。型を複製しないので、多くの型と比べる場合に使う
    pub fn is_type(&self, ty: &Type) -> bool {
        matches!(&*self.root().inner.borrow(), TypeCell::Type(own) if own == ty)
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
            || self
                .get_type()
                .contents()
                .iter()
                .any(|ty| ty.contains(other))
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
            Type::Ptr(ty) => ty.auto_deref(),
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

    pub fn to_ilstr(&self) -> String {
        self.get_type().to_ilstr()
    }
}
