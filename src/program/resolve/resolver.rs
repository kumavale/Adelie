//! 名前が指すものを、モジュールや`use`をたどって探す

use crate::error::{Code, Failure};
use crate::program::Program;
use crate::program::alias::{MAX_ALIAS_DEPTH, TOO_DEEP_MESSAGE, TypeAlias};
use crate::program::class::LangType;
use crate::program::krate::{LibraryName, crate_root};
use crate::program::names::is_cursor;
use crate::program::namespace::{
    FOREIGN_MODULE, Import, Module, NameSpace, Visibility, enclosing_module, foreign_namespace,
    is_block,
};
use crate::program::object::FindSymbol;
use crate::program::resolve::{Cause, Def, Found, NameKind, Result, unresolved, wrong_arity};
use crate::program::traits::TraitDef;
use crate::program::types::{RRType, Type};
use crate::standard::{STD_MODULE, is_windows_only};
use crate::syntax::ast::Path;
use std::collections::HashMap;
use std::rc::Rc;

/// `module`に書いた`name`。`extern`の中のものは、`extern`を書いたモジュールにあるものとして扱う
pub(super) fn find_own_item<'a>(
    module: &NameSpace<'a>,
    name: &str,
    kind: NameKind,
) -> Option<Def<'a>> {
    module.find_item(name, kind).or_else(|| {
        module
            .find_child(FOREIGN_MODULE)?
            .borrow()
            .find_item(name, kind)
    })
}

pub(super) struct Resolver<'p, 'a> {
    p: &'p Program<'a>,
    /// モジュールの中の名前を調べた結果。調べている途中の場合は`Cause::Cyclic`になる
    found: HashMap<(Vec<String>, String, NameKind), Result<Found<'a>>>,
    /// 指すものを調べている途中の、型の別名
    followed: Vec<Rc<TypeAlias<'a>>>,
}

impl<'p, 'a> Resolver<'p, 'a> {
    pub(super) fn new(p: &'p Program<'a>) -> Self {
        Resolver {
            p,
            found: HashMap::new(),
            followed: vec![],
        }
    }

    /// `module`に、`tr`が定義されているか、取り込まれているか
    pub(super) fn has_trait(&mut self, module: &Module<'a>, tr: &Rc<TraitDef<'a>>) -> bool {
        let mut names = vec![];
        self.find_trait_names(module, tr, None, &mut vec![], &mut names);
        names.iter().any(|name| {
            // `*`で取り込んだ名前は、`module`で定義した名前や、名前を指定して取り込んだものに隠される
            name == "_"
                || match self.find_in_module(module, name, NameKind::Type) {
                    Ok(found) => matches!(found.def, Def::Trait(other) if Rc::ptr_eq(&other, tr)),
                    // 複数の`*`で、同じ名前の違うものを取り込んでいる場合は、どのトレイトのメソッドも使える
                    Err(cause) => matches!(cause, Cause::Ambiguous(_)),
                }
        })
    }

    /// `module`での、`tr`の名前。`viewer`は、`*`で取り込む場合の、取り込む全てのモジュールに共通する外側のモジュール
    fn find_trait_names(
        &mut self,
        module: &Module<'a>,
        tr: &Rc<TraitDef<'a>>,
        viewer: Option<&[String]>,
        visited: &mut Vec<(Vec<String>, Option<Vec<String>>)>,
        names: &mut Vec<String>,
    ) {
        let module = module.borrow();
        let key = (module.path.clone(), viewer.map(<[_]>::to_vec));
        if visited.contains(&key) {
            return;
        }
        visited.push(key);
        let is_visible = |vis: &Visibility| viewer.is_none_or(|viewer| vis.is_visible_from(viewer));
        if module.traits.iter().any(|other| Rc::ptr_eq(other, tr)) && is_visible(&tr.vis) {
            names.push(tr.name.clone());
        }
        for import in module
            .imports
            .iter()
            .filter(|import| is_visible(&import.vis))
        {
            match &import.name {
                Some(name) => {
                    if self.resolve_import(import, NameKind::Type).is_ok_and(
                        |found| matches!(found.def, Def::Trait(other) if Rc::ptr_eq(&other, tr)),
                    ) {
                        names.push(name.clone());
                    }
                }
                None => {
                    if let Ok(Found {
                        def: Def::Module(from),
                        ..
                    }) = self.resolve_import_path(import, NameKind::Type)
                    {
                        let scope = &import.path.scope;
                        let viewer = viewer.unwrap_or(scope);
                        let len = viewer.iter().zip(scope).take_while(|(a, b)| a == b).count();
                        self.find_trait_names(&from, tr, Some(&viewer[..len]), visited, names);
                    }
                }
            }
        }
    }

    pub(super) fn resolve(&mut self, path: &Path, kind: NameKind) -> Result<Found<'a>> {
        let Path {
            scope, segments, ..
        } = path;
        // 名前の後ろに書いた型引数の数から、型を決める。最後の名前の型引数は、型か関数のものなので、使う場所で調べる
        let specify = |i: usize, mut found: Found<'a>| {
            let Some((_, args)) = path
                .generics
                .iter()
                .find(|(index, _)| *index == i && i + 1 < segments.len())
            else {
                return Ok(found);
            };
            let expect = found.def.arities();
            if !expect.contains(&args.len()) {
                return Err(Cause::Other(wrong_arity(&segments[i], &expect, args.len())));
            }
            if let Def::LibraryType(types) = &mut found.def {
                types.retain(|ty| ty.arity() == args.len());
            }
            Ok(found)
        };
        let kind_at = |i: usize| {
            if i + 1 == segments.len() {
                kind
            } else {
                NameKind::Type
            }
        };
        // 途中の名前が見つからない場合は、どの名前なのかを説明する
        let explain = |i: usize, cause: Cause| match cause {
            Cause::NotFound(_) if i + 1 < segments.len() => Cause::Other(unresolved(&if i == 0 {
                format!("use of undeclared crate or module `{}`", segments[i])
            } else {
                format!(
                    "could not find `{}` in `{}`",
                    segments[i],
                    segments[..i].join("::")
                )
            })),
            cause => cause,
        };

        let mut i = 0;
        let root = crate_root(scope);
        let mut module = enclosing_module(scope);
        if segments[0] == "crate" {
            // `#[derive(..)]`から作った`crate::<std>`は、ライブラリの中でも、標準ライブラリを指す
            let is_std = segments.get(1).is_some_and(|name| name == STD_MODULE);
            module = if is_std { &[] } else { root };
            i += 1;
        } else {
            i += (segments[0] == "self") as usize;
            while segments.get(i).is_some_and(|segment| segment == "super") {
                if module.len() == root.len() {
                    return Err(Cause::Other(unresolved(
                        "there are too many leading `super` keywords",
                    )));
                }
                module = &module[..module.len() - 1];
                i += 1;
            }
        }
        let mut found = if i == 0 {
            let (found, len) = self
                .find_from(scope, segments, kind)
                .map_err(|cause| explain(0, cause))?;
            i = len;
            specify(len - 1, found)?
        } else {
            Def::Module(self.p.find_namespace(module).ok_or(Cause::NotFound(None))?).into()
        };
        for (i, segment) in segments.iter().enumerate().skip(i) {
            found = self
                .find_member(&found.def, segment, kind_at(i))
                .map_err(|cause| explain(i, cause))?;
            if !found.vis.is_visible_from(scope) {
                return Err(Cause::Private(found.describe(segment)));
            }
            found = specify(i, found)?;
        }
        // `self`などの、モジュールだけのパス
        if matches!(found.def, Def::Module(_) | Def::Namespace(_)) && kind == NameKind::Value {
            return Err(Cause::NotFound(None));
        }
        Ok(found)
    }

    /// パスの先頭の名前を、`scope`のモジュールから探す。見つからない場合は、`adelie.toml`に書いたライブラリ、
    /// 標準ライブラリ、.NETのライブラリの順に探す。見つけたものと、それを指す名前の数を返す
    pub(super) fn find_from(
        &mut self,
        scope: &[String],
        segments: &[String],
        kind: NameKind,
    ) -> Result<(Found<'a>, usize)> {
        let name = &segments[0];
        let own_kind = if segments.len() == 1 {
            kind
        } else {
            NameKind::Type
        };
        let cause = match self.find_in_scope(scope, name, own_kind) {
            Err(cause @ (Cause::NotFound(_) | Cause::Other(_))) => cause,
            found => return found.map(|found| (found, 1)),
        };
        if let Some(library) = self.p.find_library(scope, segments)
            && (library.segments.len() < segments.len() || kind == NameKind::Type)
        {
            let module = self.find_library(scope, library)?;
            return Ok((Def::Module(module).into(), library.segments.len()));
        }
        let found = self.find_outside(name, own_kind);
        match found {
            Err(Cause::NotFound(_)) => Err(cause),
            found => found.map(|found| (found, 1)),
        }
    }

    /// `adelie.toml`に書いたライブラリ。`Taro`と`Taro.Markdown`の両方を使っていて、
    /// `Taro`の中にも`Markdown`がある場合は、どちらか決まらない
    fn find_library(&mut self, scope: &[String], library: &LibraryName) -> Result<Module<'a>> {
        let path = &library.segments;
        for len in 1..path.len() {
            let others = self.p.library_names(scope).iter();
            let outer = (others.clone()).find(|other| other.segments == path[..len]);
            if let Some(outer) = outer.and_then(|outer| self.p.library_module(outer))
                && let Ok(found) = self.find_in_module(&outer, &path[len], NameKind::Type)
                && found.vis.is_visible_from(scope)
            {
                return Err(Cause::Ambiguous(Failure::new(
                    Code::AmbiguousName,
                    format!(
                        "`{}` is ambiguous, because it is a library, and also in the library `{}`: \
                     write another name before `=` in `adelie.toml`",
                        path.join("::"),
                        path[..len].join("::")
                    ),
                )));
            }
        }
        self.p.library_module(library).ok_or(Cause::NotFound(None))
    }

    /// 標準ライブラリの、`use`なしで使えるものと、.NETのライブラリから探す
    fn find_outside(&mut self, name: &str, kind: NameKind) -> Result<Found<'a>> {
        let std_module = self.p.std_module();
        let prelude = std_module.borrow().find_child("prelude").unwrap();
        match self.find_in_module(&prelude, name, kind) {
            Err(Cause::NotFound(_)) if name == "std" && kind == NameKind::Type => {
                Ok(Def::Module(std_module).into())
            }
            Err(Cause::NotFound(_)) => self.find_in_library("", name, kind),
            found => found,
        }
    }

    /// ブロックの場合は、その外側のブロックとモジュールからも探す
    fn find_in_scope(&mut self, scope: &[String], name: &str, kind: NameKind) -> Result<Found<'a>> {
        let mut scope = scope;
        let mut cause = Cause::NotFound(None);
        loop {
            let found = match self.p.find_namespace(scope) {
                Some(module) => self.find_in_module(&module, name, kind),
                None => Err(Cause::NotFound(None)),
            };
            match found {
                Err(Cause::NotFound(_) | Cause::Cyclic) => (),
                // `*`で取り込んだものが使えない場合は、他に見つからなければ、その理由を報告する
                Err(other @ Cause::Other(_)) => cause = other,
                found => return found,
            }
            // ブロックの中では、外側にあるものも使える。
            // .NETの名前空間の中でも、C#と同じように、外側の名前空間にあるものを使える
            let has_outer = scope.last().is_some_and(|name| is_block(name))
                || scope.iter().any(|name| name == FOREIGN_MODULE);
            if !has_outer {
                return Err(cause);
            }
            scope = &scope[..scope.len() - 1];
        }
    }

    /// 別名の別名もたどって、`alias`が指すものを探す
    fn follow(&mut self, alias: &Rc<TypeAlias<'a>>) -> Result<Def<'a>> {
        // `type A = A::B;`は、`A`を調べるために`A`を調べる必要がある
        if self.followed.iter().any(|other| Rc::ptr_eq(other, alias)) {
            return Err(Cause::Other(Failure::new(
                Code::InfiniteType,
                alias.cyclic_message(),
            )));
        }
        if self.followed.len() >= MAX_ALIAS_DEPTH {
            return Err(Cause::Other(Failure::new(
                Code::LimitExceeded,
                TOO_DEEP_MESSAGE,
            )));
        }
        let Some((path, args)) = alias.target() else {
            return Err(Cause::NotFound(Some(alias.ty.get_type().to_string())));
        };
        self.followed.push(Rc::clone(alias));
        let found = self
            .resolve(path, NameKind::Type)
            .and_then(|found| match found.def {
                Def::Alias(alias) => self.follow(&alias),
                Def::LibraryType(mut types) => {
                    types.retain(|ty| ty.arity() == args.len());
                    if types.is_empty() {
                        return Err(Cause::NotFound(None));
                    }
                    Ok(Def::LibraryType(types))
                }
                def => Ok(def),
            });
        self.followed.pop();
        found
    }

    /// `alias`が指す型が、`use`で値を取り込める`enum`か
    pub(super) fn is_enum_alias(&mut self, alias: &Rc<TypeAlias<'a>>) -> bool {
        match self.follow(alias) {
            Ok(Def::Enum(_)) => true,
            Ok(Def::Class(cl)) => cl.borrow().variants.is_some(),
            _ => false,
        }
    }

    /// `def`が、.NETのクラスか構造体か、その別名か
    pub(super) fn is_foreign_type(&mut self, def: &Def<'a>) -> bool {
        match def {
            Def::LibraryType(_) => true,
            Def::Class(cl) => cl.borrow().reference.is_some(),
            Def::Alias(alias) => (self.follow(alias)).is_ok_and(|def| self.is_foreign_type(&def)),
            _ => false,
        }
    }

    /// `def`の中にある`name`
    fn find_member(&mut self, def: &Def<'a>, name: &str, kind: NameKind) -> Result<Found<'a>> {
        match (def, kind) {
            (Def::Module(module), _)
                if is_windows_only(&module.borrow().path)
                    && let Ok(library) = self.p.library()
                    && !library.assemblies().has_windows_desktop() =>
            {
                Err(Cause::Other(unresolved(&format!(
                    "`std::{}` can be used only on Windows",
                    module.borrow().name
                ))))
            }
            (Def::Module(module), _) => match self.find_in_module(module, name, kind) {
                // `extern`には、.NETの名前空間の一部だけを書いてもよい
                Err(Cause::NotFound(_)) if module.borrow().is_foreign => {
                    let namespace = foreign_namespace(&module.borrow().path);
                    self.find_in_library(&namespace, name, kind)
                }
                found => found,
            },
            (Def::Namespace(namespace), _) => self.find_in_library(namespace, name, kind),
            (Def::Alias(alias), _) => {
                let def = self.follow(alias)?;
                self.find_member(&def, name, kind)
            }
            (Def::Class(cl), NameKind::Value)
                if let Some(lang) = cl.borrow().lang
                    && lang.functions().contains(&name) =>
            {
                Ok(Def::LangFn(lang).into())
            }
            (Def::Class(cl), NameKind::Value)
                if cl.borrow().lang == Some(LangType::Vec)
                    && let ty = LangType::Vec.ty(RRType::new(Type::Unknown))
                    && let Some(func) = self.p.find_extension(&ty, name) =>
            {
                Ok(Def::Fn(Rc::clone(func)).into())
            }
            (Def::Class(cl), NameKind::Value)
                if let Some(index) = cl.borrow().find_variant(name) =>
            {
                Ok(Def::Constructor(Rc::clone(cl), index).into())
            }
            (Def::Class(cl), NameKind::Value) => match cl.borrow().find_fn(name) {
                Some(func) => Ok(Def::AssociatedFn(Rc::clone(cl), func).into()),
                None if cl.borrow().variants.is_some() => Err(Cause::NotFound(None)),
                None if cl.borrow().reference.is_some() => {
                    self.find_in_library_type(&[cl.borrow().ty()], name, kind)
                }
                None => Err(Cause::NotFound(Some(cl.borrow().name.clone()))),
            },
            (Def::Class(cl), NameKind::Type)
                if let Some(nested) = self.p.find_nested_class(&cl.borrow(), name) =>
            {
                Ok(Def::Class(nested).into())
            }
            (Def::Class(cl), NameKind::Type) if cl.borrow().reference.is_some() => {
                self.find_in_library_type(&[cl.borrow().ty()], name, kind)
            }
            (Def::LibraryType(types), _) => self.find_in_library_type(types, name, kind),
            (Def::Enum(ed), NameKind::Value) => {
                match ed.fields.iter().find(|field| field.name == name) {
                    Some(field) => Ok(Def::Variant(Rc::clone(ed), field.clone()).into()),
                    None => match self.p.find_extension(&ed.ty(), name) {
                        Some(func) => Ok(Def::Fn(Rc::clone(func)).into()),
                        None => Err(Cause::NotFound(None)),
                    },
                }
            }
            (Def::Trait(tr), NameKind::Value) => match tr.functions.find(name) {
                Some(func) => Ok(Def::TraitFn(Rc::clone(tr), Rc::clone(func), None).into()),
                None => Err(Cause::Other(Failure::new(
                    Code::MemberNotFound,
                    format!("could not find `{name}` in the trait `{}`", tr.name),
                ))),
            },
            _ => Err(Cause::NotFound(None)),
        }
    }

    /// .NETの名前空間`namespace`の中にある`name`
    fn find_in_library(&self, namespace: &str, name: &str, kind: NameKind) -> Result<Found<'a>> {
        let library = (kind == NameKind::Type).then(|| self.p.library().ok());
        let library = library.flatten().ok_or(Cause::NotFound(None))?;
        let item = library.find_item(namespace, name).map_err(Cause::Other)?;
        item.map(|item| Def::from(item).into())
            .ok_or(Cause::NotFound(None))
    }

    /// .NETの`types`のいずれかの型の中にある`name`。`types`は、同じ名前で、型引数の数が違う型
    fn find_in_library_type(
        &self,
        types: &[Type],
        name: &str,
        kind: NameKind,
    ) -> Result<Found<'a>> {
        let mut cause = Cause::NotFound(Some(types[0].clone().into_owned().to_string()));
        let Ok(library) = self.p.library() else {
            return Err(cause);
        };
        for ty in types {
            let found = if kind == NameKind::Type {
                library
                    .find_nested(ty, name)
                    .map(|item| item.map(Def::from))
            } else {
                library.find_functions(ty, name).and_then(|funcs| {
                    Ok(if funcs.is_empty() {
                        library.find_static_field(ty, name)?.map(Def::StaticField)
                    } else {
                        Some(Def::LibraryFn(ty.clone(), name.to_string()))
                    })
                })
            };
            match found {
                Ok(Some(def)) => return Ok(def.into()),
                Ok(None) => (),
                Err(failure) => cause = Cause::Other(failure),
            }
        }
        Err(cause)
    }

    /// `module`に書いたものと、`use`で取り込んだものから探す
    pub(super) fn find_in_module(
        &mut self,
        module: &Module<'a>,
        name: &str,
        kind: NameKind,
    ) -> Result<Found<'a>> {
        if let Some(def) = find_own_item(&module.borrow(), name, kind) {
            return Ok(def.into());
        }
        // `type Distance = Meters;`の`Distance(..)`
        if kind == NameKind::Value
            && let Some(Def::Alias(alias)) = find_own_item(&module.borrow(), name, NameKind::Type)
            && let Ok(Def::Class(cl)) = self.follow(&alias)
            && cl.borrow().newtype.is_some()
        {
            return Ok(Found {
                def: Def::Constructor(cl, 0),
                vis: alias.vis.clone(),
                is_import: false,
            });
        }
        let key = (module.borrow().path.clone(), name.to_string(), kind);
        if let Some(found) = self.found.get(&key) {
            return found.clone();
        }
        self.found.insert(key.clone(), Err(Cause::Cyclic));
        let found = self.find_imported(module, name, kind);
        self.found.insert(key, found.clone());
        found
    }

    /// `use`で取り込んだものから探す
    fn find_imported(
        &mut self,
        module: &Module<'a>,
        name: &str,
        kind: NameKind,
    ) -> Result<Found<'a>> {
        let module = module.borrow();
        // 先頭の名前を書いている途中の`use`は、まだ何も取り込まない
        let is_named = |import: &&Import| {
            import.name.as_deref() == Some(name) && !is_cursor(&import.path.segments[0])
        };
        for import in module.imports.iter().filter(is_named) {
            match self.resolve_import(import, kind) {
                Ok(found) => return Ok(found.imported(import)),
                Err(Cause::Cyclic) => return Err(Cause::Cyclic),
                Err(_) => {
                    // 別の種類の名前だけを取り込んでいる場合は、`*`で取り込んだものも探す
                    let other_kind = if kind == NameKind::Type {
                        NameKind::Value
                    } else {
                        NameKind::Type
                    };
                    if self.resolve_import(import, other_kind).is_err() {
                        return Err(Cause::InvalidImport);
                    }
                }
            }
        }

        // `*`で取り込んだものよりも、名前を指定したものを優先する
        let mut found: Option<Found> = None;
        let mut is_invalid = false;
        // スタックにだけ置ける.NETの型など、名前はあっても使えない場合の理由
        let mut unsupported = None;
        // `use Foo::*;`の`Foo`は、`Foo`の中にある同じ名前のものを指さない
        let is_own_name =
            |import: &Import| kind == NameKind::Type && import.path.segments[0] == name;
        for import in
            (module.imports.iter()).filter(|import| import.name.is_none() && !is_own_name(import))
        {
            let from = match self.resolve_import_path(import, NameKind::Type) {
                Ok(from) => from.def,
                Err(Cause::Cyclic) => continue,
                Err(_) => {
                    is_invalid = true;
                    continue;
                }
            };
            match self.find_member(&from, name, kind) {
                // `enum`の値は取り込むが、`enum`に属する関数は取り込まない
                Ok(Found {
                    def: Def::Fn(func), ..
                }) if func.extends.is_some() => (),
                Ok(Found {
                    def: Def::AssociatedFn(..),
                    ..
                }) => (),
                // 見えないものは取り込まない
                Ok(new) if !new.vis.is_visible_from(&import.path.scope) => (),
                Ok(new) => {
                    let new = new.imported(import);
                    match &found {
                        Some(found) if !new.def.is_same(&found.def) => {
                            return Err(Cause::Ambiguous(Failure::new(
                                Code::AmbiguousName,
                                format!(
                                    "`{name}` is ambiguous, because it is imported by multiple `*`"
                                ),
                            )));
                        }
                        // 同じものを複数の`*`で取り込んだ場合は、広い方の公開範囲になる
                        Some(found) if found.vis.includes(&new.vis) => (),
                        _ => found = Some(new),
                    }
                }
                Err(Cause::NotFound(_) | Cause::Cyclic) => (),
                Err(cause @ Cause::Other(_))
                    if matches!(from, Def::Module(_) | Def::Namespace(_)) =>
                {
                    unsupported = Some(cause);
                }
                Err(_) => is_invalid = true,
            }
        }
        found.ok_or(match unsupported {
            Some(cause) => cause,
            None if is_invalid => Cause::InvalidImport,
            None => Cause::NotFound(None),
        })
    }

    /// `import`のパスが指すもの。`use Foo::{Foo, Bar};`や`use std::{self, fs};`のパスの先頭は、
    /// これらの`use`で取り込んだものではなく、その外側にあるものを指す
    pub(super) fn resolve_import_path(
        &mut self,
        import: &Import,
        kind: NameKind,
    ) -> Result<Found<'a>> {
        let path = &import.path;
        let name = &path.segments[0];
        let is_own_name = self.p.find_namespace(&path.scope).is_some_and(|module| {
            (module.borrow().imports.iter())
                .any(|other| other.name.as_ref() == Some(name) && other.path.segments[0] == *name)
        });
        if !is_own_name {
            return self.resolve(path, kind);
        }
        let key = (path.scope.clone(), name.clone(), NameKind::Type);
        let outer = self.found.insert(key.clone(), Err(Cause::Cyclic));
        let found = self.resolve(path, kind);
        match outer {
            Some(outer) => _ = self.found.insert(key, outer),
            None => _ = self.found.remove(&key),
        }
        found
    }

    pub(super) fn resolve_import(&mut self, import: &Import, kind: NameKind) -> Result<Found<'a>> {
        if import.is_self && kind == NameKind::Value {
            return Err(Cause::NotFound(None));
        }
        let found = self.resolve_import_path(import, kind)?;
        if matches!(found.def, Def::LangFn(_) | Def::TraitFn(..)) {
            // 型に属する関数は取り込めない
            return Err(Cause::NotFound(
                import.path.segments.iter().nth_back(1).cloned(),
            ));
        }
        Ok(found)
    }
}
