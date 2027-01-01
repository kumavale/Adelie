//! 構造体と`enum`

use crate::error::Place;
use crate::program::assoc::{AssocItem, AssocType};
use crate::program::dll::Dll;
use crate::program::function::Function;
use crate::program::namespace::Visibility;
use crate::program::object::{EnumObject, FindSymbol, Object, SymbolTable};
use crate::program::traits::Bound;
use crate::program::types::{RRType, Type, TypeParam};
use crate::syntax::ast::Path;
use crate::syntax::token::{Delimiter, Token};
use std::cell::RefCell;
use std::rc::Rc;

#[derive(Clone, Debug, Eq)]
pub enum ClassKind {
    Struct,
    Class,
    /// `System.IDisposable`を実装している、.NETのクラス。値を所有する型は、`Type::Owned`で表す
    Disposable,
    /// 他のクラスの中にあるクラス
    NestedClass {
        /// 外側のクラスの名前。外側も入れ子の場合は、`A/B`のようにつなぐ
        parent: String,
        /// `Disposable`と同じように、`System.IDisposable`を実装しているか
        is_disposable: bool,
    },
}

// `extern`で宣言した型の場合は、`IDisposable`を実装しているかどうかが分からないので、区別しない
impl PartialEq for ClassKind {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (ClassKind::Struct, ClassKind::Struct) => true,
            (
                ClassKind::Class | ClassKind::Disposable,
                ClassKind::Class | ClassKind::Disposable,
            ) => true,
            (
                ClassKind::NestedClass { parent: l, .. },
                ClassKind::NestedClass { parent: r, .. },
            ) => l == r,
            _ => false,
        }
    }
}

impl ClassKind {
    /// 外側の型の名前も含む名前
    pub fn full_name(&self, name: &str) -> String {
        match self {
            ClassKind::NestedClass { parent, .. } => format!("{parent}/{name}"),
            _ => name.to_string(),
        }
    }

    /// `System.IDisposable`を実装しているクラスか
    pub fn is_disposable(&self) -> bool {
        match self {
            ClassKind::Disposable => true,
            ClassKind::NestedClass { is_disposable, .. } => *is_disposable,
            _ => false,
        }
    }
}

/// 標準ライブラリで`#[lang(name="..")]`を付けて宣言する、中身がコンパイラにある型。型引数を1つ受け取る
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LangType {
    Box,
    Shared,
    Vec,
}

impl LangType {
    pub fn from_name(name: &str) -> Option<Self> {
        match name {
            "Box" => Some(LangType::Box),
            "Shared" => Some(LangType::Shared),
            "Vec" => Some(LangType::Vec),
            _ => None,
        }
    }

    pub fn ty(self, arg: RRType) -> Type {
        match self {
            LangType::Box => Type::Box(arg),
            LangType::Shared => arg.get_type().into_shared(),
            LangType::Vec => Type::Vec(arg),
        }
    }

    /// `ty`が返した型の、元の`LangType`。`Shared`は、中の型と区別できないので含まない
    pub fn of(ty: &Type) -> Option<Self> {
        match ty {
            Type::Box(_) => Some(LangType::Box),
            Type::Vec(_) => Some(LangType::Vec),
            _ => None,
        }
    }

    /// 値を作る関数の名前
    pub fn functions(self) -> &'static [&'static str] {
        match self {
            LangType::Box | LangType::Vec => &["new"],
            LangType::Shared => &["new", "leak"],
        }
    }
}

/// フィールドのある`enum`の値か、`struct Meters(f64);`の値
#[derive(Clone, Debug, PartialEq)]
pub struct Variant<'a> {
    pub name: String,
    /// フィールドを囲む括弧。フィールドがない場合は`None`
    pub delimiter: Option<Delimiter>,
    /// `( .. )`の場合は、名前の代わりに番号になる
    pub fields: Vec<Rc<RefCell<Object>>>,
    /// 名前のないフィールドが1つだけある場合の、そのフィールドの型。`#[derive(..)]`で使う
    pub inner: Option<&'a [Token]>,
    /// フィールドの値を受け取って、値を作る関数
    pub constructor: Rc<Function<'a>>,
    /// `#[default]`を付けた値か
    pub is_default: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Class<'a> {
    pub kind: ClassKind,
    pub name: String,
    /// `struct S<T>`の`T`
    pub generics: Vec<TypeParam>,
    pub field: SymbolTable,
    /// フィールドのある`enum`の場合は、その値。フィールドのない`enum`は、`EnumDef`で表す
    pub variants: Option<Vec<Variant<'a>>>,
    /// `struct Meters(f64);`の場合の、`Meters(..)`。フィールドは、`field`にもある
    pub newtype: Option<Variant<'a>>,
    pub path: Vec<String>,
    pub reference: Option<Dll>,
    pub impls: Vec<Rc<Impl<'a>>>,
    /// 継承元クラス
    pub base: Option<RRType>,
    pub nested_class: Vec<Class<'a>>,
    pub vis: Visibility,
    pub lang: Option<LangType>,
    /// 宣言に書いた名前の場所。.NETのものは`None`
    pub declared_at: Option<Place>,
}

impl<'a> Class<'a> {
    pub fn new(kind: ClassKind, name: String, path: Vec<String>, reference: Option<Dll>) -> Self {
        Class {
            kind,
            name,
            generics: vec![],
            field: SymbolTable::new(),
            variants: None,
            newtype: None,
            path,
            reference,
            impls: vec![],
            base: None,
            nested_class: vec![],
            vis: Visibility::PUBLIC,
            lang: None,
            declared_at: None,
        }
    }

    /// 外側のクラスの名前も含む名前
    pub fn full_name(&self) -> String {
        self.kind.full_name(&self.name)
    }

    pub fn is_nested(&self) -> bool {
        matches!(self.kind, ClassKind::NestedClass { .. })
    }

    /// このクラスの値の型。型引数は、`Type::Param`になっている
    pub fn ty(&self) -> Type {
        if self.reference.is_some()
            && !self.is_nested()
            && self.path == ["System"]
            && let Some(ty) = Type::from_dotnet_name(&self.name)
        {
            return ty;
        }
        let args = self
            .generics
            .iter()
            .map(|param| RRType::new(Type::Param(param.clone())))
            .collect();
        Type::Class(
            self.kind.clone(),
            self.reference.clone(),
            self.path.clone(),
            self.name.clone(),
            self.base.clone(),
            args,
        )
    }

    /// `impl`にある関数
    pub fn find_fn(&self, name: &str) -> Option<Rc<Function<'a>>> {
        self.impls
            .iter()
            .find_map(|im| im.functions.find(name).map(Rc::clone))
    }

    /// 値の中に入るフィールド。`enum`の場合は、全ての値のフィールド
    pub fn fields(&self) -> Vec<Rc<RefCell<Object>>> {
        match &self.variants {
            Some(variants) => variants
                .iter()
                .flat_map(|variant| variant.fields.iter().cloned())
                .collect(),
            None => self.field.objs.clone(),
        }
    }

    /// エラーに表示する、`fields`の名前
    pub fn field_names(&self) -> Vec<String> {
        match &self.variants {
            Some(variants) => variants
                .iter()
                .flat_map(|variant| {
                    variant
                        .fields
                        .iter()
                        .map(|field| format!("{}.{}", variant.name, field.borrow().name))
                })
                .collect(),
            None => self
                .field
                .objs
                .iter()
                .map(|field| field.borrow().name.clone())
                .collect(),
        }
    }

    /// `Def::Constructor`の、`index`番目の値。`struct Meters(f64);`の場合は、1つだけある
    pub fn variant(&self, index: usize) -> &Variant<'a> {
        let variants = self.variants.as_deref().unwrap_or_default();
        self.newtype.as_ref().unwrap_or_else(|| &variants[index])
    }

    /// エラーに表示する、`variant`の種類
    pub fn variant_kind(&self) -> &'static str {
        if self.newtype.is_some() {
            "struct"
        } else {
            "enum value"
        }
    }

    pub fn find_variant(&self, name: &str) -> Option<usize> {
        self.variants
            .as_ref()?
            .iter()
            .position(|variant| variant.name == name)
    }

    /// `enum`のフィールドを入れる、ILでのフィールドの型と、それぞれの値のフィールドを入れるILのフィールドの番号。
    /// 使うのは1つの値のフィールドだけなので、別の値にある同じ型のフィールドは、同じ場所に入れる
    pub fn slots(&self) -> (Vec<RRType>, Vec<Vec<usize>>) {
        let mut slots: Vec<RRType> = vec![];
        let indexes = self
            .variants
            .iter()
            .flatten()
            .map(|variant| {
                let mut used = vec![];
                for field in &variant.fields {
                    let ty = field.borrow().stored_ty();
                    let index = (0..slots.len())
                        .find(|i| !used.contains(i) && slots[*i].to_ilstr() == ty.to_ilstr())
                        .unwrap_or_else(|| {
                            slots.push(ty);
                            slots.len() - 1
                        });
                    used.push(index);
                }
                used
            })
            .collect();
        (slots, indexes)
    }
}

/// ILで、`enum`のどの値かを表す番号を入れるフィールドの名前
pub const VARIANT_TAG: &str = "<tag>";

/// ILで、`Class::slots`の`index`番目の型の値を入れるフィールドの名前
pub fn slot_name(index: usize) -> String {
    format!("<value>{index}")
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ImplKind {
    /// `impl S { .. }`
    Inherent,
    /// `impl Show for S { .. }`
    Trait,
    /// `trait Show { .. }`。中の関数を、`Self`型の`impl`として解析する
    TraitDef,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Impl<'a> {
    pub kind: ImplKind,
    /// 対象の型
    pub path: Path,
    /// 対象の型。`Self`が表す型
    pub self_ty: RRType,
    /// `extern`の中にあるか
    pub is_foreign: bool,
    /// 言語に組み込まれている型か、`impl<T> Stack<Vec<T>>`のような特定の型だけの`impl`の場合は、その型引数の数。
    /// 関数は、`impl`の型引数も受け取る。詳しくは、`Function::extends`で説明している
    pub extension_params: Option<usize>,
    /// `impl<T: Show> S<T>`の`T: Show`
    pub bounds: Vec<Bound>,
    /// トレイトと、トレイトの`impl`の場合の、`type Item = i32;`
    pub assoc: Vec<AssocItem<'a>>,
    /// 関数以外の部分に書いた、`I::Item`
    pub assoc_types: Vec<AssocType<'a>>,
    pub functions: Vec<Rc<Function<'a>>>,
}

/// フィールドのある値がない`enum`。.NETの`enum`になる
#[derive(Clone, Debug, PartialEq)]
pub struct EnumDef {
    pub name: String,
    pub path: Vec<String>,
    pub reference: Option<Dll>,
    pub fields: Vec<EnumObject>,
    /// `#[default]`を付けた値の名前
    pub default: Option<String>,
    pub vis: Visibility,
    /// 宣言に書いた名前の場所。.NETのものは`None`
    pub declared_at: Option<Place>,
}

impl EnumDef {
    pub fn new(name: String, path: Vec<String>, reference: Option<Dll>) -> Self {
        EnumDef {
            name,
            path,
            reference,
            fields: vec![],
            default: None,
            vis: Visibility::PUBLIC,
            declared_at: None,
        }
    }

    /// この`enum`の値の型
    pub fn ty(&self) -> Type {
        Type::Enum(self.reference.clone(), self.path.clone(), self.name.clone())
    }
}
