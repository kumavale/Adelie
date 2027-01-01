//! 構文木の、関数や型などの項目

use crate::error::Place;
use crate::program::alias::TypeAlias;
use crate::program::class::{Class, EnumDef};
use crate::program::function::Function;
use crate::program::namespace::Visibility;
use crate::program::traits::TraitDef;
use crate::syntax::token::Token;

#[derive(Clone, Debug)]
pub struct Item<'a> {
    pub attrs: Vec<Attribute>,
    pub vis: Visibility,
    pub kind: ItemKind<'a>,
    pub token: &'a [Token],
}

#[derive(Clone, Debug)]
pub struct Module<'a> {
    pub name: String,
    pub items: Vec<Item<'a>>,
    /// `NameSpace::declared_at`
    pub declared_at: Option<Place>,
}

#[derive(Clone, Debug)]
pub struct Attribute {
    pub item: AttrItem,
}

impl Attribute {
    pub fn find_item(&self, name: &str) -> Option<&AttrItem> {
        match &self.item {
            AttrItem::Delimited(n, _) /*| AttrItem::Eq(n, _)*/ => {
                if n == name { Some(&self.item) } else { None }
            }
            AttrItem::Derive(..) | AttrItem::Test(..) => None,
        }
    }

    /// `#[derive(..)]`に、`name`というトレイトを書いたか
    pub fn derives(&self, name: &str) -> bool {
        matches!(&self.item, AttrItem::Derive(_, traits) if traits.iter().any(|(of_trait, _)| of_trait == name))
    }

    pub fn find_value(&self, key: &str) -> Option<&str> {
        match &self.item {
            AttrItem::Delimited(_, kvs) /*| AttrItem::Eq(k, v)*/ => {
                for (k, v) in kvs {
                    if k == key { return Some(v) }
                }
                None
            }
            AttrItem::Derive(..) | AttrItem::Test(..) => None,
        }
    }
}

#[derive(Clone, Debug)]
pub enum AttrItem {
    ///// No arguments: `#[attr]`.
    //Value(String),
    /// Delimited arguments: `#[attr(key = "value")]`.
    Delimited(String, Vec<(String, String)>),
    /// `#[derive(Copy, Eq)]`。`derive`のトークンの位置と、トレイトの名前とその位置
    Derive(usize, Vec<(String, usize)>),
    /// `#[test]`か`#[test(panics = "..")]`。`test`のトークンの位置と、表示するはずの文
    Test(usize, Option<String>),
    ///// Arguments of a key-value attribute: `#[attr = "value"]`.
    //Eq(String, String),
}

#[derive(Clone, Debug)]
pub enum ItemKind<'a> {
    /// A function declaration (`fn`).
    ///
    /// E.g., `fn foo(bar: usize) -> usize { .. }`.
    Fn(Box<Function<'a>>),
    /// A module declaration (`mod`).
    ///
    /// E.g., `mod foo;` or `mod foo { .. }`.
    Mod(Module<'a>),
    /// An external module (`extern`).
    ///
    /// E.g., `extern {}`.
    ForeignMod(Vec<Item<'a>>),
    /// An enum definition (`enum`).
    ///
    /// E.g., `enum Foo<A, B> { C<A>, D<B> }`.
    Enum(EnumDef),
    /// A struct definition (`struct`).
    ///
    /// E.g., `struct Foo<A> { x: A }` or `struct Foo<A>(A);`.
    Class(Class<'a>),
    /// A trait definition (`trait`).
    ///
    /// E.g., `trait Foo { .. }`.
    Trait(TraitDef<'a>),
    /// A type alias (`type`).
    ///
    /// E.g., `type Foo<A> = Bar<A>;`.
    Alias(TypeAlias<'a>),
    /// An implementation.
    ///
    /// E.g., `impl<A> Foo<A> { .. }` or `impl<A> Trait for Foo<A> { .. }`.
    Impl, // 中身は、対象の型が分かるまで`Parser::impls`に入れておく
    /// A use declaration (`use`).
    ///
    /// E.g., `use foo;`, `use foo::bar;` or `use foo::bar as FooBar;`.
    Use, // 中身は`Parser::imports`に入れておく
}

impl ItemKind<'_> {
    /// 名前のないフィールドを1つだけ持つ値がある`enum`か
    pub fn has_inner(&self) -> bool {
        matches!(self, ItemKind::Class(cl) if cl.variants.iter().flatten().any(|variant| variant.inner.is_some()))
    }

    /// `enum`の名前と、`#[default]`を付けた値の名前
    pub fn default_variant(&self) -> Option<(&str, &str)> {
        match self {
            ItemKind::Enum(ed) => Some((&ed.name, ed.default.as_deref()?)),
            ItemKind::Class(cl) => cl
                .variants
                .iter()
                .flatten()
                .find(|variant| variant.is_default)
                .map(|variant| (cl.name.as_str(), variant.name.as_str())),
            _ => None,
        }
    }
}
