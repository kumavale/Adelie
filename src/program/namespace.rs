//! モジュールと、見える範囲

use crate::error::Place;
use crate::program::alias::TypeAlias;
use crate::program::class::{Class, EnumDef};
use crate::program::function::Function;
use crate::program::resolve::{Def, NameKind};
use crate::program::traits::TraitDef;
use crate::syntax::ast::Path;
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::{Rc, Weak};

/// `extern`の中のものを入れるモジュールの名前。予約語なので、他のモジュールの名前と重ならない
pub const FOREIGN_MODULE: &str = "extern";

/// `extern`の中のモジュール`path`が表す、.NETの名前空間
pub fn foreign_namespace(path: &[String]) -> String {
    let begin = (path.iter())
        .rposition(|segment| segment == FOREIGN_MODULE)
        .map_or(0, |i| i + 1);
    path[begin..].join(".")
}

/// `use`か関数を書いたブロックの名前。`function`は、ブロックがある関数の名前。`n`は、ブロックごとの番号
pub fn block_name(function: &str, n: usize) -> String {
    format!("{{{function}:{n}}}")
}

/// `block_name`で付けた名前か
pub fn is_block(name: &str) -> bool {
    name.starts_with('{')
}

/// `text`の中にある、`block_name`で付けた名前を、関数の名前にする。e.g. `crate::{main:0}::S` -> `crate::main::S`
pub fn show_block_names(text: &str) -> String {
    let function = |name: &str| {
        let (function, n) = name.rsplit_once(':')?;
        n.parse::<usize>().is_ok().then(|| function.to_string())
    };
    let mut result = String::new();
    let mut rest = text;
    while let Some((before, name, after)) = rest.split_once('{').and_then(|(before, rest)| {
        let (name, after) = rest.split_once('}')?;
        Some((before, name, after))
    }) {
        result += before;
        result += &function(name).unwrap_or_else(|| format!("{{{name}}}"));
        rest = after;
    }
    result + rest
}

/// `path`がブロックの場合は、そのブロックがある関数を書いたモジュール。それ以外の場合は、`path`そのもの
pub fn enclosing_module(path: &[String]) -> &[String] {
    let blocks = (path.iter().rev())
        .take_while(|name| is_block(name))
        .count();
    &path[..path.len() - blocks]
}

pub type Module<'a> = Rc<RefCell<NameSpace<'a>>>;

/// 公開範囲。名前を使えるモジュールで、その中にあるモジュールでも使える
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Visibility(Vec<String>);

impl Visibility {
    /// どこからでも使える
    pub const PUBLIC: Visibility = Visibility(vec![]);

    pub fn within(module: &[String]) -> Self {
        Visibility(module.to_vec())
    }

    /// `module`から使えるか
    pub fn is_visible_from(&self, module: &[String]) -> bool {
        module.starts_with(&self.0)
    }

    /// `other`で使える場所の全てで使えるか
    pub fn includes(&self, other: &Visibility) -> bool {
        other.0.starts_with(&self.0)
    }
}

/// NameSpace {
///     name: crate,
///     parent: None
///     children: [
///         NameSpace {
///             name: module1,
///             parent: Some(NameSpace { name: crate, ... } ),
///             children: [],
///             items: [
///                 fn bar();
///             ],
///         }
///     ],
///     items: [
///         fn main();
///         fn foo();
///     ],
/// }
#[derive(Clone, Debug)]
pub struct NameSpace<'a> {
    pub name: String,
    /// 最も外側のモジュールから、このモジュールまでの名前
    pub path: Vec<String>,
    pub parent: Weak<RefCell<NameSpace<'a>>>,
    pub children: Vec<Rc<RefCell<NameSpace<'a>>>>,
    pub classes: Vec<Rc<RefCell<Class<'a>>>>,
    pub enums: Vec<Rc<EnumDef>>,
    pub traits: Vec<Rc<TraitDef<'a>>>,
    pub aliases: Vec<Rc<TypeAlias<'a>>>,
    pub functions: Vec<Rc<Function<'a>>>,
    pub imports: Vec<Import<'a>>,
    pub is_foreign: bool,
    pub vis: Visibility,
    /// 中身の始まりか、`mod foo { .. }`の`foo`の場所。.NETの名前空間と、ブロックの場合は`None`
    pub declared_at: Option<Place>,
}

impl<'a> NameSpace<'a> {
    pub fn new(name: &str, parent: Option<Rc<RefCell<NameSpace<'a>>>>) -> Self {
        NameSpace {
            name: name.to_string(),
            path: parent.as_ref().map_or(vec![], |parent| {
                [parent.borrow().path.as_slice(), &[name.to_string()]].concat()
            }),
            parent: if let Some(parent) = parent {
                Rc::downgrade(&parent)
            } else {
                Weak::new()
            },
            children: vec![],
            classes: vec![],
            enums: vec![],
            traits: vec![],
            aliases: vec![],
            functions: vec![],
            imports: vec![],
            is_foreign: false,
            vis: Visibility::PUBLIC,
            declared_at: None,
        }
    }

    /// このモジュールに書いた`name`
    pub fn find_item(&self, name: &str, kind: NameKind) -> Option<Def<'a>> {
        match kind {
            NameKind::Type => self
                .find_child(name)
                .map(Def::Module)
                .or_else(|| self.find_class(name).map(Def::Class))
                .or_else(|| self.find_enum(name).map(Def::Enum))
                .or_else(|| self.find_trait(name).map(Def::Trait))
                .or_else(|| self.find_alias(name).map(Def::Alias)),
            NameKind::Value => self
                .find_fn(name)
                .map(Def::Fn)
                .or_else(|| self.find_newtype(name).map(|cl| Def::Constructor(cl, 0))),
        }
    }

    /// `struct Meters(f64);`
    fn find_newtype(&self, name: &str) -> Option<Rc<RefCell<Class<'a>>>> {
        self.find_class(name)
            .filter(|cl| cl.borrow().newtype.is_some())
    }

    pub fn find_child(&self, name: &str) -> Option<Rc<RefCell<Self>>> {
        self.children
            .iter()
            .find(|child| child.borrow().name == name)
            .map(Rc::clone)
    }

    pub fn find_fn(&self, name: &str) -> Option<Rc<Function<'a>>> {
        self.functions
            .iter()
            .find(|item| item.name == name)
            .map(Rc::clone)
    }

    pub fn find_trait(&self, name: &str) -> Option<Rc<TraitDef<'a>>> {
        self.traits
            .iter()
            .find(|item| item.name == name)
            .map(Rc::clone)
    }

    pub fn find_alias(&self, name: &str) -> Option<Rc<TypeAlias<'a>>> {
        self.aliases
            .iter()
            .find(|item| item.name == name)
            .map(Rc::clone)
    }

    /// 入れ子のクラスは、外側のクラスから探す
    pub fn find_class(&self, name: &str) -> Option<Rc<RefCell<Class<'a>>>> {
        self.classes
            .iter()
            .find(|cl| cl.borrow().name == name && !cl.borrow().is_nested())
            .map(Rc::clone)
    }

    pub fn find_enum(&self, name: &str) -> Option<Rc<EnumDef>> {
        self.enums
            .iter()
            .find(|item| item.name == name)
            .map(Rc::clone)
    }

    pub fn push_class(&mut self, c: Rc<RefCell<Class<'a>>>) {
        self.classes.push(c);
    }

    pub fn push_enum(&mut self, e: EnumDef) {
        self.enums.push(Rc::new(e));
    }

    pub fn push_fn(&mut self, f: Function<'a>) {
        self.functions.push(Rc::new(f));
    }
}

/// `use`で取り込む名前
#[derive(Clone, Debug)]
pub struct Import<'a> {
    pub path: Path,
    /// 取り込んだ場所での名前。`*`の場合は`None`
    pub name: Option<String>,
    /// `use a::{self};`のように、モジュールか型だけを取り込むか
    pub is_self: bool,
    pub vis: Visibility,
    pub token: &'a [Token],
}
