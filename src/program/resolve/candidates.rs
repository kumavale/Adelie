//! ある場所に書ける名前の一覧。似ている名前を案内する時と、エディタで名前を補完する時に使う

use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::LangType;
use crate::program::krate::is_library_root;
use crate::program::member::{all_vec_methods, is_builtin_method};
use crate::program::names::is_cursor;
use crate::program::namespace::{FOREIGN_MODULE, foreign_namespace, is_block};
use crate::program::object::Object;
use crate::program::resolve::resolver::Resolver;
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::{Def, NameKind};
use crate::program::types::{RRType, Type};
use crate::syntax::ast::Path;
use crate::syntax::lexer::is_variable_name;
use std::cell::RefCell;
use std::collections::{BTreeSet, HashSet};
use std::rc::Rc;

/// 言語に組み込まれている型の中で、名前が1つの単語になるもの
pub const BUILTIN_TYPES: [&str; 13] = [
    "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "f32", "f64", "bool", "char", "string",
];

/// .NETの、演算子の関数の名前の始まり
const OPERATOR_PREFIX: &str = "op_";

/// 名前を探す場所。.NETのライブラリは、読み込むのに時間がかかるので、他に見つからない場合だけ探す
#[derive(Clone, Copy, PartialEq)]
pub(super) enum Source {
    Program,
    Library,
}

/// 値の`.`の後ろに書けるもの
pub enum Member {
    Field(Rc<RefCell<Object>>),
    /// 同じ名前の関数が2つ以上あることもある
    Method(Vec<Callee>),
    /// 中身がコンパイラにある、この配列か`Vec`の型のメソッド
    Builtin(Type),
}

/// .NETの型の`Button { Text: .. }`の`Text`
pub enum Property {
    /// 値を設定するメソッドか、イベントに関数を加えるメソッドの名前
    Method(String),
    Field,
    /// 読み取り専用だが、要素を加えられる集まりを返すメソッドの名前
    Items(String),
    ReadOnly,
}

/// 集まりに要素を加える、.NETのメソッドの名前
pub const ADD_METHOD: &str = "Add";

/// プログラムに書ける名前か。`.ctor`や、演算子の関数などは書けない
fn is_writable(name: &str) -> bool {
    is_variable_name(name) && !name.starts_with(OPERATOR_PREFIX) && !is_cursor(name)
}

impl<'a> Program<'a> {
    /// `path`の`index`番目に書ける名前と、それが指すもの。型と関数の両方を指す場合は、型を返す
    pub fn path_candidates(
        &self,
        path: &Path,
        index: usize,
        usage: NameUse,
    ) -> Vec<(String, Def<'a>)> {
        let mut names = self.names_beside(path, index, Source::Program);
        names.extend(self.names_beside(path, index, Source::Library));
        names.retain(|name| is_writable(name));
        let find = |name: String| {
            let mut segments = path.segments[..index].to_vec();
            segments.push(name.clone());
            let generics = path.generics.iter().filter(|(i, _)| *i < index);
            let path = Path {
                segments,
                generics: generics.cloned().collect(),
                ..path.clone()
            };
            // 値を書く場所にも、`Vec::new()`のように、型の名前を書く
            let kinds = [NameKind::Type, NameKind::Value].into_iter();
            let kinds = kinds.filter(|kind| *kind == NameKind::Type || !usage.is_type());
            let mut defs = kinds.filter_map(|kind| self.lookup(&path, kind).ok());
            let is_owner = |def: &Def| matches!(def, Def::Module(_) | Def::Namespace(_));
            Some((name, defs.find(|def| is_owner(def) || usage.accepts(def))?))
        };
        names.into_iter().filter_map(find).collect()
    }

    /// `scope`のモジュールで、`receiver`型の値の`.`の後ろに書ける名前
    pub fn member_candidates(&self, receiver: &RRType, scope: &[String]) -> Vec<(String, Member)> {
        let mut found: Vec<(String, Member)> = vec![];
        let mut known = HashSet::new();
        let mut next = Some(receiver.clone());
        while let Some(ty) = next {
            let ty = ty.auto_deref();
            let inner = ty.get_type();
            if matches!(inner, Type::Unknown | Type::Closure(..)) {
                break;
            }
            let mut names = self.type_names(&inner, Source::Program);
            names.extend(self.type_names(&inner, Source::Library));
            // `struct Meters(f64);`のフィールドの名前は、数字になる
            names.retain(|name| is_writable(name) || name.parse::<u32>().is_ok());
            if let Type::Tuple(types) = &inner {
                names.extend((0..types.len()).map(|index| index.to_string()));
            }
            for name in names {
                if !known.contains(&name)
                    && let Some(member) = self.find_member(&ty, &name, scope)
                {
                    known.insert(name.clone());
                    found.push((name, member));
                }
            }
            next = match inner {
                Type::Box(content) | Type::Owned(content) => Some(content),
                _ => None,
            };
        }
        found
    }

    /// .NETの`ty`型の`{ }`の中に書ける、プロパティ、イベント、フィールドの名前
    pub fn property_candidates(&self, ty: &Type, scope: &[String]) -> Vec<(String, Member)> {
        let receiver = RRType::new(ty.clone());
        let names = self.type_names(ty, Source::Library).into_iter();
        let properties = names.filter(|name| is_writable(name)).filter_map(|name| {
            let member = match self.find_property(ty, &name, scope)? {
                Property::Method(method) | Property::Items(method) => {
                    Member::Method(self.find_methods(&receiver, &method, scope).ok()?)
                }
                Property::Field => Member::Field(self.find_field(ty, &name)?.1),
                Property::ReadOnly => return None,
            };
            Some((name, member))
        });
        properties.collect()
    }

    /// .NETの`ty`型の、プロパティかイベントかフィールドの`name`
    pub fn find_property(&self, ty: &Type, name: &str, scope: &[String]) -> Option<Property> {
        let find = |ty: &RRType, method: &str| self.find_methods(ty, method, scope);
        let receiver = RRType::new(ty.clone());
        // 使えない理由は、呼び出すメソッドの型検査で報告する
        let has_method =
            |method: &String| find(&receiver, method).map_or(true, |methods| !methods.is_empty());
        let setters = ["set", "add"].map(|prefix| format!("{prefix}_{name}"));
        if let Some(method) = setters.into_iter().find(has_method) {
            return Some(Property::Method(method));
        }
        if self.find_field(ty, name).is_some() {
            return Some(Property::Field);
        }
        let getter = format!("get_{name}");
        let mut methods = find(&receiver, &getter).ok()?.into_iter();
        let property = methods.find(|func| func.params.is_empty())?;
        let items = RRType::new(property.result_type().get_type().into_shared());
        let is_collection = find(&items, ADD_METHOD).is_ok_and(|methods| !methods.is_empty());
        Some(if is_collection {
            Property::Items(getter)
        } else {
            Property::ReadOnly
        })
    }

    fn find_member(&self, ty: &RRType, name: &str, scope: &[String]) -> Option<Member> {
        let inner = ty.get_type();
        if let Some((_, field)) = self.find_field(&inner, name)
            && field.borrow().vis.is_visible_from(scope)
        {
            return Some(Member::Field(field));
        }
        if is_builtin_method(&inner, name) {
            return Some(Member::Builtin(inner));
        }
        let methods = self.find_methods(ty, name, scope).ok()?;
        // 見えないメソッドと同じ名前の、トレイトのメソッドは使える
        let is_own = |func: &Callee| func.function.is_some() && func.of_trait.is_none();
        let is_visible = !methods.iter().any(is_own) || self.is_method_visible(&inner, name);
        (!methods.is_empty() && is_visible).then_some(Member::Method(methods))
    }

    /// `path`の`index`番目に書ける名前。使えないものも含む
    pub(super) fn names_beside(
        &self,
        path: &Path,
        index: usize,
        source: Source,
    ) -> BTreeSet<String> {
        if let Some(base) = &path.base {
            return self.type_names(&base.get_type(), source);
        }
        if index > 0 {
            let owner = Path {
                segments: path.segments[..index].to_vec(),
                ..path.clone()
            };
            return match self.lookup(&owner, NameKind::Type) {
                Ok(def) => self.names_in(vec![def], &owner, source),
                Err(_) => BTreeSet::new(),
            };
        }
        let mut modules = vec![];
        let mut scope = &path.scope[..];
        loop {
            modules.extend(self.find_namespace(scope).map(Def::Module));
            let has_outer = scope.last().is_some_and(|name| is_block(name))
                || scope.iter().any(|name| name == FOREIGN_MODULE);
            if !has_outer {
                break;
            }
            scope = &scope[..scope.len() - 1];
        }
        let prelude = self.std_module().borrow().find_child("prelude");
        modules.extend(prelude.map(Def::Module));
        modules.push(Def::Namespace(String::new()));
        let mut names = self.names_in(modules, path, source);
        names.insert("std".to_string());
        let libraries = self.library_names(&path.scope).iter();
        names.extend(libraries.map(|library| library.segments[0].clone()));
        names
    }

    /// `defs`のモジュールや型の中にある名前。`path`は、`defs`を指すパス
    fn names_in(&self, defs: Vec<Def<'a>>, path: &Path, source: Source) -> BTreeSet<String> {
        let mut names = BTreeSet::new();
        let mut visited = HashSet::new();
        let mut pending = defs;
        while let Some(def) = pending.pop() {
            match def {
                Def::Module(module) => {
                    let module = module.borrow();
                    if !visited.insert(module.path.clone()) {
                        continue;
                    }
                    if module.is_foreign {
                        pending.push(Def::Namespace(foreign_namespace(&module.path)));
                    }
                    for child in &module.children {
                        if child.borrow().name == FOREIGN_MODULE {
                            pending.push(Def::Module(child.clone()));
                        } else if !is_library_root(&child.borrow().name) {
                            names.insert(child.borrow().name.clone());
                        }
                    }
                    names.extend(module.classes.iter().map(|cl| cl.borrow().name.clone()));
                    names.extend(module.enums.iter().map(|ed| ed.name.clone()));
                    names.extend(module.traits.iter().map(|tr| tr.name.clone()));
                    names.extend(module.aliases.iter().map(|alias| alias.name.clone()));
                    names.extend(module.functions.iter().map(|func| func.name.clone()));
                    for import in &module.imports {
                        match &import.name {
                            Some(name) => _ = names.insert(name.clone()),
                            None => pending.extend(
                                (Resolver::new(self))
                                    .resolve_import_path(import, NameKind::Type)
                                    .map(|found| found.def),
                            ),
                        }
                    }
                }
                Def::Namespace(namespace) => {
                    if source == Source::Library
                        && let Ok(library) = self.library()
                    {
                        names.extend(library.assemblies().names_in(&namespace));
                    }
                }
                Def::Trait(tr) => names.extend(tr.functions.iter().map(|func| func.name.clone())),
                def => {
                    if let Some(ty) = self.def_type(path, &def) {
                        let lang = match &def {
                            Def::Class(cl) => cl.borrow().lang,
                            _ => LangType::of(&ty.get_type()),
                        };
                        let functions = lang.into_iter().flat_map(LangType::functions);
                        names.extend(functions.map(|name| name.to_string()));
                        names.extend(self.type_names(&ty.get_type(), source));
                    }
                }
            }
        }
        names
    }

    /// `ty`型の、関数、フィールド、`enum`の値の名前。使えないものも含む
    pub(super) fn type_names(&self, ty: &Type, source: Source) -> BTreeSet<String> {
        let mut names = BTreeSet::new();
        if source == Source::Library {
            if ty.is_foreign()
                && let Ok(library) = self.library()
            {
                names.extend(library.member_names(ty));
            }
            return names;
        }
        let mut own = Some(ty.clone());
        while let Some(ty) = own {
            for cl in self.find_classes(&ty) {
                let cl = cl.borrow();
                let functions = cl.impls.iter().flat_map(|im| &im.functions);
                names.extend(functions.map(|func| func.name.clone()));
                names.extend(cl.fields().iter().map(|field| field.borrow().name.clone()));
            }
            let functions = self.extensions_of(&ty, false).flat_map(|im| &im.functions);
            names.extend(functions.map(|func| func.name.clone()));
            names.extend(self.variant_names(&ty));
            own = ty.base();
        }
        if matches!(ty, Type::Vec(_) | Type::Array(..)) {
            names.extend(all_vec_methods().map(str::to_string));
        }
        for tr in &self.traits {
            names.extend(tr.functions.iter().map(|func| func.name.clone()));
        }
        names
    }
}
