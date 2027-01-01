//! 名前解決
//!
//! パスの先頭の名前は、パスを書いたモジュールから探す。別のモジュールにあるものは、
//! - `use`で取り込む
//! - `crate`(最も外側のモジュール)、`self`(パスを書いたモジュール)、`super`(1つ外側のモジュール)から始まるパスを書く
//!
//! のどちらかで使える。関数の中に`use`か関数を書いた場合は、そのブロックを、それだけがあるモジュールとして扱う
//!
//! モジュールで見つからない名前は、`adelie.toml`に書いたライブラリ、標準ライブラリの`prelude`にある名前と`std`、
//! .NETのライブラリの名前空間と型の順に探す。
//! `extern`に書いた名前空間と型の中で見つからない名前も、同じ名前の.NETのものから探す

pub mod candidates;
pub mod named_type;
mod other_method;
mod resolver;
pub mod suggest;

use crate::error::{
    Code, Failure, Fix, Help, Location, count_noun, duplicate_name, private_item, report_error,
    supplied, unresolved_import,
};
use crate::program::Program;
use crate::program::alias::TypeAlias;
use crate::program::class::{Class, ClassKind, EnumDef, LangType};
use crate::program::function::Function;
use crate::program::krate::{crate_root, is_library_root};
use crate::program::library::LibraryItem;
use crate::program::library::member::StaticField;
use crate::program::namespace::{FOREIGN_MODULE, Import, Module, NameSpace, Visibility, is_block};
use crate::program::object::EnumObject;
use crate::program::resolve::resolver::{Resolver, find_own_item};
use crate::program::resolve::suggest::{NameUse, suggest_type};
use crate::program::traits::TraitDef;
use crate::program::types::{RRType, Type};
use crate::standard::{STD_MODULE, is_std};
use crate::syntax::ast::{CONSTRUCTOR, Path};
use std::cell::RefCell;
use std::rc::Rc;

/// 名前の種類。種類が違う場合は、同じ名前を付けられる
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum NameKind {
    /// モジュールと型
    Type,
    /// 関数、定数、`enum`の値
    Value,
}

/// 名前が指すもの
#[derive(Clone, Debug)]
pub enum Def<'a> {
    Module(Module<'a>),
    Class(Rc<RefCell<Class<'a>>>),
    Enum(Rc<EnumDef>),
    Fn(Rc<Function<'a>>),
    /// 型に属する関数
    AssociatedFn(Rc<RefCell<Class<'a>>>, Rc<Function<'a>>),
    /// 中身がコンパイラにある型の`new`
    LangFn(LangType),
    /// `enum`の値
    Variant(Rc<EnumDef>, EnumObject),
    /// フィールドのある`enum`の、値の番号。`struct Meters(f64);`の`Meters(..)`の場合は0
    Constructor(Rc<RefCell<Class<'a>>>, usize),
    /// .NETの名前空間
    Namespace(String),
    /// .NETの、`enum`ではない型。同じ名前で、型引数の数が違う型を指すことがある
    LibraryType(Vec<Type>),
    /// .NETの型に属する関数。同じ名前の複数の関数を指すことがある。型の型引数は、`Type::Param`になっている
    LibraryFn(Type, String),
    /// .NETの型に属するフィールド。型の型引数は、`Type::Param`になっている
    StaticField(StaticField),
    Trait(Rc<TraitDef<'a>>),
    /// 型の別名
    Alias(Rc<TypeAlias<'a>>),
    /// トレイトの関数と、`Self`が表す型。`Show::f`のように、トレイトの名前で指定した場合は、型は型推論で決める
    TraitFn(Rc<TraitDef<'a>>, Rc<Function<'a>>, Option<RRType>),
}

impl<'a> Def<'a> {
    /// 型に属する関数か、型に属さない関数の場合は、その関数
    pub fn function(&self) -> Option<&Rc<Function<'a>>> {
        match self {
            Def::Fn(func) | Def::AssociatedFn(_, func) => Some(func),
            _ => None,
        }
    }

    fn is_same(&self, other: &Def) -> bool {
        match (self, other) {
            (Def::Module(l), Def::Module(r)) => std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)),
            (Def::Class(l), Def::Class(r)) => std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)),
            (Def::Enum(l), Def::Enum(r)) => std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)),
            (Def::Fn(l), Def::Fn(r)) => std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)),
            (Def::Variant(l, lf), Def::Variant(r, rf)) => {
                std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)) && lf == rf
            }
            (Def::Constructor(l, li), Def::Constructor(r, ri)) => {
                std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)) && li == ri
            }
            (Def::Namespace(l), Def::Namespace(r)) => l == r,
            (Def::LibraryType(l), Def::LibraryType(r)) => l == r,
            (Def::LibraryFn(l, lname), Def::LibraryFn(r, rname)) => l == r && lname == rname,
            (Def::StaticField(l), Def::StaticField(r)) => l == r,
            (Def::Trait(l), Def::Trait(r)) => std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)),
            (Def::Alias(l), Def::Alias(r)) => std::ptr::addr_eq(Rc::as_ptr(l), Rc::as_ptr(r)),
            _ => false,
        }
    }

    /// 定義した時に指定した公開範囲
    fn vis(&self) -> Visibility {
        match self {
            Def::Module(module) => module.borrow().vis.clone(),
            Def::Class(cl) | Def::Constructor(cl, _) => cl.borrow().vis.clone(),
            Def::Enum(ed) | Def::Variant(ed, _) => ed.vis.clone(),
            Def::Fn(func) | Def::AssociatedFn(_, func) => func.vis.clone(),
            Def::Trait(tr) => tr.vis.clone(),
            Def::Alias(alias) => alias.vis.clone(),
            // トレイトを使える場所では、その関数も使える
            Def::TraitFn(..) => Visibility::PUBLIC,
            // 公開されているものだけを読み込んでいる
            Def::LangFn(_)
            | Def::Namespace(_)
            | Def::LibraryType(_)
            | Def::LibraryFn(..)
            | Def::StaticField(_) => Visibility::PUBLIC,
        }
    }

    pub fn kind_name(&self) -> &'static str {
        match self {
            Def::Module(_) => "module",
            Def::Class(cl) if cl.borrow().variants.is_some() => "enum",
            Def::Class(cl) if cl.borrow().kind == ClassKind::Struct => "struct",
            Def::Class(_) => "class",
            Def::Enum(_) => "enum",
            Def::Fn(func) | Def::AssociatedFn(_, func) if func.is_const => "constant",
            Def::Fn(_) => "function",
            Def::Trait(_) => "trait",
            Def::Alias(_) => "type alias",
            Def::AssociatedFn(..) | Def::LangFn(_) | Def::LibraryFn(..) | Def::TraitFn(..) => {
                "associated function"
            }
            Def::Constructor(cl, _) if cl.borrow().newtype.is_some() => "struct",
            Def::Variant(..) | Def::Constructor(..) => "variant",
            Def::Namespace(_) => "namespace",
            Def::LibraryType(types) if types[0].is_valuetype() => "struct",
            Def::LibraryType(_) => "class",
            Def::StaticField(_) => "static field",
        }
    }

    /// 型かトレイトの場合は、受け取る型引数の数。同じ名前で、型引数の数が違う型もある
    pub fn arities(&self) -> Vec<usize> {
        match self {
            Def::Class(cl) if cl.borrow().lang.is_some() => vec![1],
            Def::Class(cl) => vec![cl.borrow().generics.len()],
            Def::LibraryType(types) => types.iter().map(Type::arity).collect(),
            Def::Alias(alias) => vec![alias.generics.len()],
            Def::Trait(tr) => tr.arities(),
            _ => vec![0],
        }
    }
}

/// `name`の型引数の数が誤っている場合のエラー。`expect`は、正しい数の候補
pub fn wrong_arity(name: &str, expect: &[usize], actual: usize) -> Failure {
    let supplied = supplied(actual, "generic argument");
    let message = match expect {
        [0] => format!("`{name}` takes no generic arguments"),
        _ if actual == 0 => format!("missing generics for `{name}`"),
        [expect] => format!(
            "`{name}` takes {} but {supplied}",
            count_noun(*expect, "generic argument")
        ),
        _ => {
            let expect = expect
                .iter()
                .map(|count| count.to_string())
                .collect::<Vec<_>>()
                .join(" or ");
            format!("`{name}` takes {expect} generic arguments but {supplied}")
        }
    };
    Failure::new(Code::WrongGenericArgCount, message)
}

/// 見つかった名前
#[derive(Clone, Debug)]
struct Found<'a> {
    def: Def<'a>,
    /// この名前の公開範囲。`use`で取り込んだものは、定義とは違う公開範囲になる
    vis: Visibility,
    is_import: bool,
}

impl From<LibraryItem> for Def<'_> {
    fn from(item: LibraryItem) -> Self {
        match item {
            LibraryItem::Namespace(name) => Def::Namespace(name),
            LibraryItem::Types(types) => Def::LibraryType(types),
            LibraryItem::Enum(ed) => Def::Enum(ed),
        }
    }
}

impl<'a> From<Def<'a>> for Found<'a> {
    fn from(def: Def<'a>) -> Self {
        Found {
            vis: def.vis(),
            def,
            is_import: false,
        }
    }
}

impl<'a> Found<'a> {
    /// `import`で取り込んだもの。公開範囲を、元の名前よりも広げることはできない
    fn imported(self, import: &Import) -> Self {
        let vis = if self.vis.includes(&import.vis) {
            import.vis.clone()
        } else {
            self.vis
        };
        Found {
            def: self.def,
            vis,
            is_import: true,
        }
    }

    fn describe(&self, name: &str) -> String {
        format!(
            "{}{} `{name}`",
            self.def.kind_name(),
            if self.is_import { " import" } else { "" }
        )
    }
}

#[derive(Clone, Debug, PartialEq)]
enum Cause {
    /// パスの最後の名前が見つからない。型の中を探した場合は、その型の名前
    NotFound(Option<String>),
    /// パスの途中の名前が見つからない場合など
    Other(Failure),
    /// 複数の`*`で、違うものを取り込んでいる
    Ambiguous(Failure),
    /// 名前を使う場所から見えない
    Private(String),
    /// 名前を取り込む`use`が誤っている。`check_imports`で報告する
    InvalidImport,
    /// 名前を調べるために、同じ名前を調べる必要がある
    Cyclic,
}

#[derive(Clone, Debug)]
pub struct ResolveError {
    cause: Cause,
    help: Option<Help>,
}

impl ResolveError {
    /// どこにもない名前で、案内することもないか。型の中を探した場合は含まない
    pub fn is_unknown_name(&self) -> bool {
        self.cause == Cause::NotFound(None) && self.help.is_none()
    }

    /// 名前を使えない理由か、使う方法が分かっているか
    pub fn is_helpful(&self) -> bool {
        self.help.is_some() || !matches!(self.cause, Cause::NotFound(_))
    }

    /// 名前が見つからない場合の案内を、`help`に変える
    pub fn with_help(self, help: Option<Help>) -> Self {
        match self.cause {
            Cause::NotFound(_) if help.is_some() => ResolveError { help, ..self },
            _ => self,
        }
    }

    /// `not_found`は、パスの最後の名前が見つからない場合のエラーを報告する関数。
    /// `suggest`は、他に案内することがない場合に、似ている名前などを探す関数
    #[track_caller]
    pub fn report(
        self,
        at: Location,
        not_found: impl FnOnce(Location, Option<String>),
        suggest: impl FnOnce() -> Option<Help>,
    ) {
        let is_missing = matches!(self.cause, Cause::NotFound(_) | Cause::Other(_));
        match self.cause {
            Cause::NotFound(class) => not_found(at, class),
            Cause::Other(failure) | Cause::Ambiguous(failure) => report_error(
                at,
                failure.code,
                &format!("failed to resolve: {}", failure.message),
            ),
            Cause::Private(item) => private_item(at, &item),
            Cause::InvalidImport | Cause::Cyclic if at.any_deny() => return,
            Cause::InvalidImport | Cause::Cyclic => not_found(at, None),
        }
        if let Some(help) = (self.help).or_else(|| is_missing.then(suggest).flatten()) {
            at.suggest(help);
        }
    }
}

type Result<T> = std::result::Result<T, Cause>;

/// パスの途中の名前が見つからない場合などの説明
fn unresolved(message: &str) -> Failure {
    Failure::new(Code::UnresolvedPath, message)
}

impl<'a> Program<'a> {
    /// `path`が指すもの。標準ライブラリのものの場合は、プログラムに出力する
    pub fn resolve(
        &self,
        path: &Path,
        kind: NameKind,
    ) -> std::result::Result<Def<'a>, ResolveError> {
        let def = self.find_def(path, kind)?;
        if !is_std(&path.scope)
            && let Some(library) = self.loaded_library()
        {
            match &def {
                Def::LibraryType(_) | Def::LibraryFn(..) | Def::StaticField(_) => {
                    library.set_used()
                }
                Def::Enum(ed) | Def::Variant(ed, _) if library.has_enum(ed) => library.set_used(),
                _ => (),
            }
        }
        self.reach(&def);
        Ok(def)
    }

    /// `path`が指すもの
    pub fn find_def(
        &self,
        path: &Path,
        kind: NameKind,
    ) -> std::result::Result<Def<'a>, ResolveError> {
        self.lookup(path, kind).map_err(|(cause, help)| {
            if path.base.is_some() || help.is_some() {
                return ResolveError { cause, help };
            }
            let found = Resolver::new(self).find_from(&path.scope, &path.segments, kind);
            let is_missing = !matches!(found, Ok(_) | Err(Cause::Other(_)));
            let kind = if path.segments.len() == 1 {
                kind
            } else {
                NameKind::Type
            };
            let help = match kind {
                _ if !is_missing => None,
                NameKind::Value if path.is_outer => Some(
                    "an item in a function cannot use the variables of the function: \
                     pass the value as an argument, or use a closure"
                        .into(),
                ),
                NameKind::Type if path.is_outer => Some(
                    format!(
                        "an item in a function cannot use the generic parameters of the function: \
                         declare `{}` again",
                        path.segments[0]
                    )
                    .into(),
                ),
                NameKind::Type if let Some(help) = suggest_type(&path.segments) => Some(help),
                _ => self.suggest_import(&path.scope, &path.segments[0], kind),
            };
            ResolveError {
                cause,
                help: help
                    .or_else(|| Some(self.explain_missing_library(&path.segments)?.into()))
                    .or_else(|| {
                        let is_last = |index| index + 1 == path.segments.len();
                        self.suggest_nested_class(path.name())
                            .filter(|_| self.find_missing(path, NameUse::Type).is_some_and(is_last))
                            .map(Help::from)
                    }),
            }
        })
    }

    /// `path`が指すものがあるか。見えないものや、1つに決まらないものも含む
    pub fn has_name(&self, path: &Path, kind: NameKind) -> bool {
        !matches!(self.lookup(path, kind), Err((Cause::NotFound(_), _)))
    }

    /// 標準ライブラリの、`use`なしで使える型かモジュールの名前か
    pub fn is_in_prelude(&self, name: &str) -> bool {
        let prelude = self.std_module().borrow().find_child("prelude");
        prelude.is_some_and(|prelude| {
            let found = Resolver::new(self).find_in_module(&prelude, name, NameKind::Type);
            found.is_ok()
        })
    }

    /// `path`が、.NETのクラスか構造体か、その別名の場合は、コンストラクタを指すパス。
    /// 使えない型の場合も、その理由を、コンストラクタを探す時に報告する
    pub fn constructor_path(&self, path: &Path) -> Option<Path> {
        if path.base.is_some() {
            return None;
        }
        let mut resolver = Resolver::new(self);
        let is_foreign = match resolver.resolve(path, NameKind::Type) {
            Ok(found) => resolver.is_foreign_type(&found.def),
            Err(cause) => matches!(cause, Cause::Other(_)),
        };
        is_foreign.then(|| {
            let mut path = path.clone();
            path.segments.push(CONSTRUCTOR.to_string());
            path
        })
    }

    /// `path`が指すもの。見つからない場合は、その原因と、分かっている場合は見つかるようにする方法を返す
    fn lookup(
        &self,
        path: &Path,
        kind: NameKind,
    ) -> std::result::Result<Def<'a>, (Cause, Option<Help>)> {
        if let Some(base) = &path.base {
            return match &path.segments[..] {
                [_, name] if kind == NameKind::Value => {
                    self.find_associated_fn(base, name, &path.scope)
                }
                _ => Err((Cause::NotFound(Some(base.get_type().to_string())), None)),
            };
        }
        match (Resolver::new(self).resolve(path, kind), &path.segments[..]) {
            (Ok(found), _) => Ok(found.def),
            // 型に属する関数がないか、見えない場合は、トレイトの関数からも探す
            (Err(cause @ (Cause::NotFound(_) | Cause::Private(_))), [owner @ .., name])
                if kind == NameKind::Value && !owner.is_empty() =>
            {
                let owner = Path {
                    segments: owner.to_vec(),
                    ..path.clone()
                };
                let ty = Resolver::new(self)
                    .resolve(&owner, NameKind::Type)
                    .ok()
                    .and_then(|found| self.def_type(path, &found.def));
                let found = ty.map(|ty| self.find_associated_fn(&ty, name, &path.scope));
                found
                    .unwrap_or(Err((Cause::NotFound(None), None)))
                    .map_err(|(other, help)| match (other, cause) {
                        // 型引数を書いた場合は、書いたとおりに表示する
                        (Cause::NotFound(ty), Cause::NotFound(Some(_)))
                            if path.generics_from_end(1).is_some() =>
                        {
                            (Cause::NotFound(ty), help)
                        }
                        (Cause::NotFound(_) | Cause::Private(_), cause) => (cause, help),
                        (other, _) => (other, help),
                    })
            }
            (Err(cause), _) => Err((cause, None)),
        }
    }

    /// `path`の最後の名前の前にある`def`が型の場合は、その型。省略した型引数は、型推論で決める
    fn def_type(&self, path: &Path, def: &Def) -> Option<RRType> {
        let args = path.generics_from_end(1);
        let ty = match def {
            Def::Alias(alias) => return Some(RRType::new(alias.instantiate(args))),
            Def::Class(cl) => match cl.borrow().lang {
                Some(lang) => {
                    lang.ty(args.map_or_else(|| RRType::new(Type::Unknown), |args| args[0].clone()))
                }
                None => cl.borrow().ty(),
            },
            Def::Enum(ed) => ed.ty(),
            Def::LibraryType(types) => {
                let has_same_arity = |ty: &&Type| args.is_some_and(|args| args.len() == ty.arity());
                types
                    .iter()
                    .find(has_same_arity)
                    .unwrap_or(&types[0])
                    .clone()
            }
            _ => return None,
        };
        let ty = ty.instantiate(&self.owner_args(path, &ty));
        // `Shared<T>`は、所有する型に戻さない
        Some(RRType::new(if matches!(def, Def::LibraryType(_)) {
            ty.into_owned()
        } else {
            ty
        }))
    }

    /// `ty`型に属する、`name`という名前の関数。モジュールの中から探せる型の場合は、トレイトの関数だけを探す
    fn find_associated_fn(
        &self,
        ty: &RRType,
        name: &str,
        scope: &[String],
    ) -> std::result::Result<Def<'a>, (Cause, Option<Help>)> {
        let own_ty = ty.get_type();
        if let Some(failure) = self.describe_ambiguity(&own_ty, name) {
            return Err((Cause::Other(failure), None));
        }
        let own = self
            .find_extension(&own_ty, name)
            .map(|func| Found::from(Def::Fn(Rc::clone(func))));
        let own = match own {
            Some(own) if own.vis.is_visible_from(scope) => return Ok(own.def),
            own => own,
        };
        let found = self.find_trait_fn(&own_ty, name, scope, false);
        // 満たしていない条件は、`check_callee`で報告する
        let found = found
            .map(|found| found.or_else(|| self.find_unsatisfied_fn(&own_ty, name, scope, false)));
        match found {
            Ok(Some((tr, func))) => Ok(Def::TraitFn(tr, func, Some(ty.clone()))),
            Ok(None) if let Some(own) = own => Err((Cause::Private(own.describe(name)), None)),
            Ok(None) => Err((
                Cause::NotFound(Some(own_ty.to_string())),
                (self.suggest_extension(&own_ty, name))
                    .map(Help::from)
                    .or_else(|| self.suggest_trait(&own_ty, name, scope, false)),
            )),
            Err(failure) => Err((Cause::Other(failure), None)),
        }
    }

    /// `scope`で、`tr`のメソッドを使えるか。トレイトを定義したか、`use`で取り込んだ場所で使える
    pub fn is_trait_in_scope(&self, tr: &Rc<TraitDef<'a>>, scope: &[String]) -> bool {
        let has_trait = |module: &Module<'a>| Resolver::new(self).has_trait(module, tr);
        let mut scope = scope;
        loop {
            if self
                .find_namespace(scope)
                .is_some_and(|module| has_trait(&module))
            {
                return true;
            }
            if !scope.last().is_some_and(|name| is_block(name)) {
                break;
            }
            scope = &scope[..scope.len() - 1];
        }
        has_trait(&self.std_module().borrow().find_child("prelude").unwrap())
    }

    /// `path`が、戻り値の型が`!`の関数か
    pub fn is_diverging(&self, path: &Path) -> bool {
        match self.lookup(path, NameKind::Value) {
            Ok(Def::Fn(func) | Def::AssociatedFn(_, func) | Def::TraitFn(_, func, _)) => {
                func.rettype.get_type() == Type::Never
            }
            _ => false,
        }
    }

    /// .NETのライブラリがインストールされていないために、`segments`が見つからない場合の説明
    fn explain_missing_library(&self, segments: &[String]) -> Option<String> {
        let is_library = |names: &[&str]| {
            segments
                .iter()
                .zip(names)
                .all(|(segment, name)| segment == name)
        };
        match self.library() {
            Err(failure) if is_library(&["System"]) || is_library(&["Microsoft"]) => {
                Some(failure.message.clone())
            }
            Ok(library)
                if !library.assemblies().has_windows_desktop()
                    && is_library(&["System", "Windows"]) =>
            {
                Some(
                    "Windows Forms and WPF are included only in the .NET SDK for Windows"
                        .to_string(),
                )
            }
            _ => None,
        }
    }

    /// `extern`で宣言した入れ子のクラス`name`の、外側のクラスからのパス
    fn suggest_nested_class(&self, name: &str) -> Option<String> {
        let nested = (self.foreign_classes.iter())
            .find(|cl| cl.borrow().is_nested() && cl.borrow().name == name)?;
        let path = nested.borrow().full_name().replace('/', "::");
        Some(format!("write the class that contains it: `{path}`"))
    }

    /// 別のモジュールにある`name`を、`scope`で使う方法
    fn suggest_import(&self, scope: &[String], name: &str, kind: NameKind) -> Option<Help> {
        let mut found = vec![];
        let own = self.find_namespace(crate_root(scope));
        let libraries = self.library_names(scope).iter().rev();
        let mut modules = [("std".to_string(), self.std_module())]
            .into_iter()
            .chain(libraries.filter_map(|library| {
                Some((library.segments.join("::"), self.library_module(library)?))
            }))
            .chain(own.map(|own| ("crate".to_string(), own)))
            .collect::<Vec<_>>();
        while let Some((path, module)) = modules.pop() {
            let module = module.borrow();
            if module
                .find_item(name, kind)
                .is_some_and(|def| def.vis().is_visible_from(scope))
            {
                found.push(format!("{path}::{name}"));
            }
            for child in module.children.iter().rev() {
                let NameSpace { name, vis, .. } = &*child.borrow();
                if name == FOREIGN_MODULE {
                    modules.push((path.clone(), Rc::clone(child)));
                } else if !is_library_root(name) && !is_block(name) && vis.is_visible_from(scope) {
                    modules.push((format!("{path}::{name}"), Rc::clone(child)));
                }
            }
        }
        if found.is_empty()
            && kind == NameKind::Type
            && let Ok(library) = self.library()
        {
            // 同じ名前の型が多い場合もあるので、いくつかだけを表示する
            found.extend(
                library
                    .suggest(name)
                    .iter()
                    .take(3)
                    .map(|path| path.to_string()),
            );
        }
        let shown = found.iter().map(|path| format!("`use {path};`"));
        let shown = shown.collect::<Vec<_>>().join(", ");
        let message = match found.len() {
            0 => return None,
            1 => format!("consider importing it: {shown}"),
            _ => format!("consider importing one of these: {shown}"),
        };
        Some(Help {
            message,
            fixes: found.into_iter().map(Fix::Import).collect(),
        })
    }

    /// `module`に、`name`という名前の関数などが取り込まれている場合は、その種類
    pub fn imported_value(&self, module: &[String], name: &str) -> Option<&'static str> {
        let found = Resolver::new(self)
            .find_in_module(&self.find_namespace(module)?, name, NameKind::Value)
            .ok()?;
        Some(found.def.kind_name())
    }

    /// 全ての`use`が正しいかを調べる。標準ライブラリの`use`は、テストで調べているので、毎回は調べない
    pub fn check_imports(&self) {
        self.check_imports_of(&self.namespace);
    }

    pub fn check_imports_of(&self, module: &Module<'a>) {
        let mut invalid = vec![];
        self.check_imports_in(module, &mut invalid);
        // 誤っている`use`どうしが、互いに参照している場合
        if let Some((at, path)) = invalid.first()
            && !at.any_deny()
        {
            unresolved_import(*at, &path.segments.join("::"), None);
            if let Some(help) = self.suggest_name(path, NameUse::Import) {
                at.suggest(help);
            }
        }
    }

    /// `invalid`は、別の`use`が誤っているために、取り込めないもの
    fn check_imports_in<'s>(
        &'s self,
        module: &Module<'a>,
        invalid: &mut Vec<(Location<'s>, Path)>,
    ) {
        let module = module.borrow();
        let mut imported: Vec<(&str, NameKind)> = vec![];
        for import in &module.imports {
            let at = self.at(import.token);
            let mut report = |cause| {
                let path = import.path.segments.join("::");
                let help = match cause {
                    Cause::NotFound(_) | Cause::Other(_) => self
                        .explain_missing_library(&import.path.segments)
                        .map(Help::from)
                        .or_else(|| self.suggest_name(&import.path, NameUse::Import)),
                    Cause::Ambiguous(_) => self
                        .explain_missing_library(&import.path.segments)
                        .map(Help::from),
                    _ => None,
                };
                match cause {
                    Cause::NotFound(Some(class)) => unresolved_import(
                        at,
                        &path,
                        Some(&unresolved(&format!(
                            "`{class}` is not a module or an enum"
                        ))),
                    ),
                    Cause::NotFound(None) => unresolved_import(at, &path, None),
                    Cause::Cyclic => {
                        unresolved_import(at, &path, Some(&unresolved("it refers to itself")))
                    }
                    Cause::Other(failure) | Cause::Ambiguous(failure) => {
                        unresolved_import(at, &path, Some(&failure))
                    }
                    Cause::Private(item) => private_item(at, &item),
                    Cause::InvalidImport => invalid.push((at, import.path.clone())),
                }
                if let Some(help) = help {
                    at.suggest(help);
                }
            };
            let Some(name) = &import.name else {
                match Resolver::new(self).resolve_import_path(import, NameKind::Type) {
                    Ok(Found {
                        def: Def::Module(_) | Def::Enum(_) | Def::Namespace(_),
                        ..
                    }) => (),
                    Ok(Found {
                        def: Def::Class(cl),
                        ..
                    }) if cl.borrow().variants.is_some() => (),
                    Ok(Found {
                        def: Def::Alias(alias),
                        ..
                    }) if Resolver::new(self).is_enum_alias(&alias) => (),
                    Ok(_) => report_error(
                        at,
                        Code::UnresolvedPath,
                        &format!("`{}` is not a module or an enum", import.path.name()),
                    ),
                    Err(cause) => report(cause),
                }
                continue;
            };
            let mut causes = vec![];
            let mut hidden = vec![];
            for kind in [NameKind::Type, NameKind::Value] {
                match Resolver::new(self).resolve_import(import, kind) {
                    Ok(found) => {
                        if !found.vis.includes(&import.vis) {
                            hidden.push(found.describe(import.path.name()));
                        }
                        let is_duplicated = imported.contains(&(name, kind))
                            || find_own_item(&module, name, kind).is_some();
                        if is_duplicated && name != "_" {
                            duplicate_name(at, name);
                            break;
                        }
                        imported.push((name, kind));
                    }
                    Err(cause) => causes.push(cause),
                }
            }
            if causes.len() == 2 {
                // 関数が見つからないことよりも、途中のモジュールが見つからないことなどを優先する
                let i = causes
                    .iter()
                    .position(|cause| !matches!(cause, Cause::NotFound(None) | Cause::Cyclic))
                    .unwrap_or(0);
                report(causes.swap_remove(i));
            } else if hidden.len() + causes.len() == 2 {
                report_error(
                    at,
                    Code::PrivateItem,
                    &format!("{} is private, and cannot be re-exported", hidden[0]),
                );
            }
        }
        for child in module
            .children
            .iter()
            .filter(|child| child.borrow().name != STD_MODULE)
        {
            self.check_imports_in(child, invalid);
        }
    }
}
