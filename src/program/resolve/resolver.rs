//! 名前が指すものを、モジュールや`use`をたどって探す

use crate::program::Program;
use crate::program::namespace::{FOREIGN_MODULE, Import, Module, NameSpace, is_block};
use crate::program::object::FindSymbol;
use crate::program::resolve::{Cause, Def, Found, NameKind, Result, wrong_arity};
use crate::program::traits::TraitDef;
use crate::program::types::Type;
use crate::standard::is_std;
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
}

impl<'p, 'a> Resolver<'p, 'a> {
    pub(super) fn new(p: &'p Program<'a>) -> Self {
        Resolver {
            p,
            found: HashMap::new(),
        }
    }

    /// `module`に、`tr`が定義されているか、取り込まれているか。`viewer`は、`*`で取り込む場合の、取り込むモジュール
    pub(super) fn has_trait(
        &mut self,
        module: &Module<'a>,
        tr: &Rc<TraitDef<'a>>,
        viewer: Option<&[String]>,
        visited: &mut Vec<Vec<String>>,
    ) -> bool {
        let module = module.borrow();
        if visited.contains(&module.path) {
            return false;
        }
        visited.push(module.path.clone());
        if module.traits.iter().any(|other| Rc::ptr_eq(other, tr)) {
            return viewer.is_none_or(|viewer| tr.vis.is_visible_from(viewer));
        }
        module
            .imports
            .iter()
            .filter(|import| viewer.is_none_or(|viewer| import.vis.is_visible_from(viewer)))
            .any(|import| match &import.name {
                Some(_) => self.resolve_import(import, NameKind::Type).is_ok_and(
                    |found| matches!(found.def, Def::Trait(other) if Rc::ptr_eq(&other, tr)),
                ),
                None => match self.resolve(&import.path, NameKind::Type) {
                    Ok(Found {
                        def: Def::Module(from),
                        ..
                    }) => self.has_trait(&from, tr, Some(&import.path.scope), visited),
                    _ => false,
                },
            })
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
            Cause::NotFound(_) if i + 1 < segments.len() => Cause::Other(if i == 0 {
                format!("use of undeclared crate or module `{}`", segments[i])
            } else {
                format!(
                    "could not find `{}` in `{}`",
                    segments[i],
                    segments[..i].join("::")
                )
            }),
            cause => cause,
        };

        let mut i = 0;
        // 標準ライブラリの`crate`は、標準ライブラリの最も外側のモジュールになる
        let root = &scope[..is_std(scope) as usize];
        let mut module = scope.as_slice();
        while module.last().is_some_and(|name| is_block(name)) {
            module = &module[..module.len() - 1];
        }
        if segments[0] == "crate" {
            module = root;
            i += 1;
        } else {
            i += (segments[0] == "self") as usize;
            while segments.get(i).is_some_and(|segment| segment == "super") {
                if module.len() == root.len() {
                    return Err(Cause::Other(
                        "there are too many leading `super` keywords".to_string(),
                    ));
                }
                module = &module[..module.len() - 1];
                i += 1;
            }
        }
        let mut found = if i == 0 {
            i += 1;
            let found = self
                .find_from(scope, &segments[0], kind_at(0))
                .map_err(|cause| explain(0, cause))?;
            specify(0, found)?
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

    /// パスの先頭の名前を、`scope`のモジュールから探す。見つからない場合は、標準ライブラリと.NETのライブラリから探す
    pub(super) fn find_from(
        &mut self,
        scope: &[String],
        name: &str,
        kind: NameKind,
    ) -> Result<Found<'a>> {
        let std_module = self.p.std_module();
        let found = match self.find_in_scope(scope, name, kind) {
            Err(Cause::NotFound(_)) => {
                let prelude = std_module.borrow().find_child("prelude").unwrap();
                self.find_in_module(&prelude, name, kind)
            }
            found => return found,
        };
        match found {
            Err(Cause::NotFound(_)) if name == "std" && kind == NameKind::Type => {
                Ok(Def::Module(std_module).into())
            }
            Err(Cause::NotFound(_)) => self.find_in_library("", name, kind),
            found => found,
        }
    }

    fn find_in_scope(&mut self, scope: &[String], name: &str, kind: NameKind) -> Result<Found<'a>> {
        let mut scope = scope;
        loop {
            let found = match self.p.find_namespace(scope) {
                Some(module) => self.find_in_module(&module, name, kind),
                None => Err(Cause::NotFound(None)),
            };
            // ブロックの中では、外側にあるものも使える。
            // .NETの名前空間の中でも、C#と同じように、外側の名前空間にあるものを使える
            let has_outer = scope.last().is_some_and(|name| is_block(name))
                || scope.iter().any(|name| name == FOREIGN_MODULE);
            if !has_outer || !matches!(found, Err(Cause::NotFound(_))) {
                return found;
            }
            scope = &scope[..scope.len() - 1];
        }
    }

    /// `def`の中にある`name`
    fn find_member(&mut self, def: &Def<'a>, name: &str, kind: NameKind) -> Result<Found<'a>> {
        match (def, kind) {
            (Def::Module(module), _) => match self.find_in_module(module, name, kind) {
                // `extern`には、.NETの名前空間の一部だけを書いてもよい
                Err(Cause::NotFound(_)) if module.borrow().is_foreign => {
                    let path = &module.borrow().path;
                    let begin = path
                        .iter()
                        .rposition(|segment| segment == FOREIGN_MODULE)
                        .map_or(0, |i| i + 1);
                    self.find_in_library(&path[begin..].join("."), name, kind)
                }
                found => found,
            },
            (Def::Namespace(namespace), _) => self.find_in_library(namespace, name, kind),
            (Def::Class(cl), NameKind::Value)
                if let Some(lang) = cl.borrow().lang
                    && lang.functions().contains(&name) =>
            {
                Ok(Def::LangFn(lang).into())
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
                None => Err(Cause::Other(format!(
                    "could not find `{name}` in the trait `{}`",
                    tr.name
                ))),
            },
            _ => Err(Cause::NotFound(None)),
        }
    }

    /// .NETの名前空間`namespace`の中にある`name`
    fn find_in_library(&self, namespace: &str, name: &str, kind: NameKind) -> Result<Found<'a>> {
        let Ok(library) = (if kind == NameKind::Type {
            self.p.library()
        } else {
            Err("")
        }) else {
            return Err(Cause::NotFound(None));
        };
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
        let mut cause = Cause::NotFound(Some(types[0].to_string()));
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
                Err(message) => cause = Cause::Other(message),
            }
        }
        Err(cause)
    }

    /// `module`に書いたものと、`use`で取り込んだものから探す
    fn find_in_module(
        &mut self,
        module: &Module<'a>,
        name: &str,
        kind: NameKind,
    ) -> Result<Found<'a>> {
        if let Some(def) = find_own_item(&module.borrow(), name, kind) {
            return Ok(def.into());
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
        for import in module
            .imports
            .iter()
            .filter(|import| import.name.as_deref() == Some(name))
        {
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
        for import in module.imports.iter().filter(|import| import.name.is_none()) {
            let from = match self.resolve(&import.path, NameKind::Type) {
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
                            return Err(Cause::Other(format!(
                                "`{name}` is ambiguous, because it is imported by multiple `*`"
                            )));
                        }
                        // 同じものを複数の`*`で取り込んだ場合は、広い方の公開範囲になる
                        Some(found) if found.vis.includes(&new.vis) => (),
                        _ => found = Some(new),
                    }
                }
                Err(Cause::NotFound(_) | Cause::Cyclic) => (),
                Err(_) => is_invalid = true,
            }
        }
        found.ok_or(if is_invalid {
            Cause::InvalidImport
        } else {
            Cause::NotFound(None)
        })
    }

    pub(super) fn resolve_import(&mut self, import: &Import, kind: NameKind) -> Result<Found<'a>> {
        if import.is_self && kind == NameKind::Value {
            return Err(Cause::NotFound(None));
        }
        let found = self.resolve(&import.path, kind)?;
        if matches!(found.def, Def::LangFn(_) | Def::TraitFn(..)) {
            // 型に属する関数は取り込めない
            return Err(Cause::NotFound(
                import.path.segments.iter().nth_back(1).cloned(),
            ));
        }
        Ok(found)
    }
}
