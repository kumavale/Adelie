//! 見つからない名前の直し方を案内する。打ち間違いに似ている名前と、他の言語での書き方の直し方がある

use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::krate::is_library_root;
use crate::program::member::all_vec_methods;
use crate::program::namespace::{FOREIGN_MODULE, foreign_namespace, is_block};
use crate::program::resolve::resolver::Resolver;
use crate::program::resolve::{Cause, Def, NameKind};
use crate::program::types::{RRType, Type};
use crate::syntax::ast::Path;
use crate::syntax::lexer::is_variable_name;
use crate::utils::similar;
use std::collections::{BTreeSet, HashSet};

/// 他の言語の型の名前と、同じ意味の型
const OTHER_TYPES: &[(&[&str], &str)] = &[
    (&["sbyte", "SByte"], "i8"),
    (&["short", "Int16"], "i16"),
    (&["int", "Int32", "usize"], "i32"),
    (&["long", "Int64", "isize"], "i64"),
    (&["byte", "Byte"], "u8"),
    (&["ushort", "UInt16"], "u16"),
    (&["uint", "UInt32"], "u32"),
    (&["ulong", "UInt64"], "u64"),
    (&["float", "Single"], "f32"),
    (&["double", "Double"], "f64"),
    (&["boolean", "Boolean"], "bool"),
    (&["Char"], "char"),
    (&["str", "String"], "string"),
    (&["void"], "()"),
    (&["List"], "Vec"),
];

/// 他の言語のメソッドやプロパティの名前と、同じ意味のメソッド
const OTHER_METHODS: &[(&[&str], &str)] = &[
    (&["length", "size", "count", "Length", "Count"], "len"),
    (&["add", "append", "push_back"], "push"),
    (&["substring", "substr"], "get"),
    (&["index_of", "indexOf"], "find"),
    (&["index_of", "indexOf"], "position"),
    (&["includes"], "contains"),
    (&["to_upper", "upper"], "to_uppercase"),
    (&["to_lower", "lower"], "to_lowercase"),
    (&["Select"], "map"),
    (&["Where"], "filter"),
    (&["reduce", "Aggregate"], "fold"),
];

/// 似ている名前を探す回数の上限。全ての名前と比べるので、誤りがとても多いプログラムでは、時間がかかりすぎる
const MAX_SEARCHES: usize = 100;

const BUILTIN_TYPES: [&str; 13] = [
    "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "f32", "f64", "bool", "char", "string",
];

/// 他の言語の型の名前から始まる`segments`の代わりに使う型
pub(super) fn suggest_type(segments: &[String]) -> Option<String> {
    let name = segments[0].as_str();
    let (_, ty) = OTHER_TYPES
        .iter()
        .find(|(names, _)| names.contains(&name))?;
    if let [_, function] = segments {
        // .NETの関数の名前は、大文字から始まる
        if !function.starts_with(|c: char| c.is_ascii_lowercase()) {
            return None;
        }
        if *ty == "string" && matches!(function.as_str(), "from" | "new") {
            return Some("write only the literal: the type of `\"a\"` is `string`".to_string());
        }
    }
    Some(format!("use `{ty}` instead"))
}

/// 見つからない名前の、書いた場所での使い方
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum NameUse {
    Value,
    /// 関数の呼び出し
    Call,
    /// 値を入れる場所
    Target,
    Pattern,
    Type,
    Trait,
    Import,
}

impl NameUse {
    /// `def`を、この使い方で使えるか
    fn accepts(self, def: &Def) -> bool {
        match self {
            NameUse::Pattern => match def {
                Def::Fn(func) | Def::AssociatedFn(_, func) => func.is_const,
                Def::Constructor(..) | Def::Variant(..) | Def::StaticField(_) => true,
                Def::Class(_) | Def::Alias(_) | Def::LibraryType(_) => true,
                _ => false,
            },
            NameUse::Type => !matches!(def, Def::Module(_) | Def::Namespace(_) | Def::Trait(_)),
            NameUse::Trait => matches!(def, Def::Trait(_)),
            _ => true,
        }
    }

    fn kinds(self) -> &'static [NameKind] {
        match self {
            NameUse::Value | NameUse::Call | NameUse::Target => &[NameKind::Value],
            NameUse::Type | NameUse::Trait => &[NameKind::Type],
            NameUse::Pattern | NameUse::Import => &[NameKind::Type, NameKind::Value],
        }
    }
}

/// 似ている名前を探す場所。.NETのライブラリは、読み込むのに時間がかかるので、他に見つからない場合だけ探す
#[derive(Clone, Copy, PartialEq)]
enum Source {
    Program,
    Library,
}

/// プロパティ`name`を読み取るか、書き込む方法。イベントの場合は、関数を追加する方法。
/// `ty`は、プロパティを使う値の型。`prefix`は、メソッドの前に書くもの。`find`は、呼び出せるメソッドを探す
fn explain_property(
    name: &str,
    ty: Option<&Type>,
    prefix: &str,
    usage: NameUse,
    find: impl Fn(&str) -> Vec<Callee>,
) -> Option<String> {
    let has_method = |method: String, argc: usize| {
        find(&method)
            .into_iter()
            .find(|func| func.params.len() == argc)
    };
    let getter = has_method(format!("get_{name}"), 0);
    if usage == NameUse::Target {
        if let Some(setter) = has_method(format!("set_{name}"), 1) {
            return Some(match ty.filter(|_| setter.init.is_some()) {
                Some(ty) => format!(
                    "write it in `{{ }}` when the object is created: `{} {{ {name}: .. }}`",
                    ty.clone().into_owned()
                ),
                None => format!("call `{prefix}set_{name}(..)` to change the property"),
            });
        }
        if getter.is_some() {
            return Some(format!("the property `{name}` is read-only"));
        }
    } else if getter.is_some() {
        return Some(format!("call `{prefix}get_{name}()` to read the property"));
    }
    has_method(format!("add_{name}"), 1)?;
    Some(format!(
        "`{name}` is an event: call `{prefix}add_{name}(..)` to add a function to it, and `{prefix}remove_{name}(..)` to remove it"
    ))
}

impl<'a> Program<'a> {
    /// 見つからない`path`の直し方
    pub fn suggest_name(&self, path: &Path, usage: NameUse) -> Option<String> {
        let segments = &path.segments;
        let index = self.find_missing(path, usage)?;
        let name = &segments[index];
        let is_last = index + 1 == segments.len();
        let is_value = usage.kinds() == [NameKind::Value];
        if is_last && is_value {
            let help = (index > 0).then(|| {
                let owner = format!("{}::", segments[..index].join("::"));
                explain_property(name, None, &owner, usage, |method| {
                    let mut path = path.clone();
                    path.segments[index] = method.to_string();
                    let mut methods = (self.lookup(&path, NameKind::Value).ok())
                        .and_then(|def| self.callees(&path, &def))
                        .unwrap_or_default();
                    methods.retain(|func| func.is_static);
                    methods
                })
            });
            if let Some(Some(help)) = help {
                return Some(help);
            }
        }
        if !self.can_search() {
            return None;
        }
        // 変数や、言語に組み込まれている型の名前
        let builtins = match usage {
            _ if index > 0 || !is_last => HashSet::new(),
            NameUse::Type => HashSet::from(BUILTIN_TYPES.map(str::to_string)),
            _ if is_value => self.visible_variables(usage == NameUse::Call),
            _ => HashSet::new(),
        };
        let is_usable = |name: &&String| {
            if builtins.contains(*name) {
                return true;
            }
            let mut path = path.clone();
            path.segments[index] = name.to_string();
            let mut kinds = usage.kinds().iter();
            kinds.any(|kind| match self.lookup(&path, *kind) {
                Ok(def) => usage.accepts(&def),
                // `use Optoin::*;`が誤っているので、同じモジュールでは`Option`を調べられない
                Err((Cause::InvalidImport, _)) => usage == NameUse::Import,
                Err(_) => false,
            })
        };
        // .NETの名前空間の中には、値がない
        let sources = [Source::Program, Source::Library].into_iter();
        let mut sources = sources.filter(|source| {
            *source == Source::Program || index > 0 || path.base.is_some() || !(is_last && is_value)
        });
        let name = sources.find_map(|source| {
            let mut names = self.names_beside(path, index, source);
            if source == Source::Program {
                names.extend(builtins.iter().cloned());
            }
            let found = similar(name, &names).into_iter().find(is_usable)?;
            Some(found.clone())
        })?;
        Some(format!("there is a similar name: `{name}`"))
    }

    /// 似ている名前を探してもよいか。探す回数を数える
    fn can_search(&self) -> bool {
        let count = self.searches.get();
        self.searches.set(count + 1);
        count < MAX_SEARCHES
    }

    /// `path`の中の、見つからない名前の番号。名前はあっても使えない場合は`None`
    pub(super) fn find_missing(&self, path: &Path, usage: NameUse) -> Option<usize> {
        let len = path.segments.len();
        if path.base.is_some() {
            return (len == 2).then_some(1);
        }
        // `Taro.Markdown`というライブラリの場合は、`Taro`だけでは見つからない
        let library = self.find_library(&path.scope, &path.segments);
        let begin = library.map_or(0, |library| library.segments.len() - 1);
        (begin..len).find(|index| {
            let path = Path {
                segments: path.segments[..=*index].to_vec(),
                generics: vec![],
                ..path.clone()
            };
            let kinds = if index + 1 == len {
                usage.kinds()
            } else {
                &[NameKind::Type]
            };
            kinds.iter().all(|kind| {
                match self.lookup(&path, *kind) {
                    Err((Cause::NotFound(_) | Cause::InvalidImport, _)) => true,
                    // トレイトの場合は、関数が見つからない場合しかない
                    Err((Cause::Other(_), _)) => self.is_trait_member(&path),
                    _ => false,
                }
            })
        })
    }

    /// `path`が、トレイトの関数を指すパスか
    fn is_trait_member(&self, path: &Path) -> bool {
        let mut owner = path.clone();
        owner.segments.pop();
        !owner.segments.is_empty()
            && matches!(self.lookup(&owner, NameKind::Type), Ok(Def::Trait(_)))
    }

    /// `path`の`index`番目に書ける名前。使えないものも含む
    fn names_beside(&self, path: &Path, index: usize, source: Source) -> BTreeSet<String> {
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
                        names.extend(self.type_names(&ty.get_type(), source));
                    }
                }
            }
        }
        names
    }

    /// `ty`型の、関数、フィールド、`enum`の値の名前。使えないものも含む
    fn type_names(&self, ty: &Type, source: Source) -> BTreeSet<String> {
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

    /// 型検査中の場所で使える変数の名前。`is_call`の場合は、関数が入っているものだけを返す
    fn visible_variables(&self, is_call: bool) -> HashSet<String> {
        let mut names = HashSet::new();
        for table in &*self.symbol_tables.borrow() {
            for obj in table.borrow().scopes.iter().flatten() {
                let obj = obj.borrow();
                let is_function = matches!(
                    obj.ty.get_type(),
                    Type::Closure(..) | Type::Fn(..) | Type::Action(..)
                );
                if is_variable_name(&obj.name) && (is_function || !is_call) {
                    names.insert(obj.name.clone());
                }
            }
        }
        names
    }

    /// 1つの名前だけを書いた、見つからない値`path`の、他の言語での意味。
    /// 同じ名前のものを取り込むことよりも、優先して案内する
    pub fn explain_value(&self, path: &Path, usage: NameUse) -> Option<String> {
        let [name] = &path.segments[..] else {
            return None;
        };
        let name = name.as_str();
        if matches!(name, "null" | "nil" | "nullptr") {
            let help = "there is no null: use `Option`, and write `None` if there is no value";
            return Some(help.to_string());
        }
        if matches!(name, "True" | "False") {
            return Some(format!("write `{}`", name.to_lowercase()));
        }
        let tables = self.symbol_tables.borrow();
        let receiver = (tables.iter().rev()).find_map(|table| {
            let table = table.borrow();
            let (_, obj) = table.find_with_scope("self")?;
            Some(obj.borrow().ty.get_type().auto_deref())
        })?;
        if name == "this" {
            return Some("write `self`".to_string());
        }
        // C#では、`this.`を省略できる
        if usage == NameUse::Call {
            let scope = self.current_mod.borrow().clone();
            let call = self.shown_call(&receiver, name, &scope)?;
            return Some(format!("to call the method, write `self.{call}`"));
        }
        self.find_field(&receiver, name)?;
        Some(format!("to use the field, write `self.{name}`"))
    }

    /// `ty`型の値で呼び出せるメソッド`name`の書き方。e.g. `len()`、`push(..)`
    fn shown_call(&self, ty: &Type, name: &str, scope: &[String]) -> Option<String> {
        let is_builtin = match ty {
            Type::Vec(_) => all_vec_methods().any(|method| method == name),
            Type::Array(..) => matches!(name, "len" | "iter" | "into_iter" | "get"),
            _ => false,
        };
        let has_args = if is_builtin {
            !matches!(name, "len" | "pop" | "clear" | "iter" | "into_iter")
        } else {
            let methods = self.find_methods(&RRType::new(ty.clone()), name, scope);
            let methods = methods.ok().filter(|methods| !methods.is_empty())?;
            if !self.is_method_visible(ty, name) {
                return None;
            }
            methods.iter().all(|func| !func.params.is_empty())
        };
        Some(format!("{name}({})", if has_args { ".." } else { "" }))
    }

    /// `ty`型のメソッドを、他の言語での名前`name`で呼び出した場合の直し方
    pub fn suggest_other_method(&self, ty: &Type, name: &str, scope: &[String]) -> Option<String> {
        let others = OTHER_METHODS.iter();
        let mut others = others.filter(|(names, _)| names.contains(&name));
        let call = others.find_map(|(_, method)| self.shown_call(ty, method, scope))?;
        Some(format!("use `{call}` instead"))
    }

    /// `ty`型の値にない、`value.name`か`value.name(..)`の直し方
    pub fn suggest_member(
        &self,
        ty: &Type,
        name: &str,
        usage: NameUse,
        scope: &[String],
    ) -> Option<String> {
        let ty = &match ty {
            Type::Owned(content) => content.get_type(),
            ty => ty.clone(),
        };
        let find_other = |name: &str| {
            (usage != NameUse::Target)
                .then(|| self.suggest_other_method(ty, name, scope))
                .flatten()
        };
        if let Some(help) = find_other(name) {
            return Some(help);
        }
        if *ty == Type::String && matches!(name, "push" | "push_str" | "append") {
            return Some("a string cannot be changed, so use `+=` to add to it".to_string());
        }
        let find = |method: &str| {
            let methods = self.find_methods(&RRType::new(ty.clone()), method, scope);
            methods.unwrap_or_default()
        };
        let explain = |name: &str| explain_property(name, Some(ty), "", usage, find);
        if let Some(help) = explain(name) {
            return Some(help);
        }
        if usage == NameUse::Value
            && let Some(call) = self.shown_call(ty, name, scope)
        {
            return Some(format!("to call the method, write `{call}`"));
        }
        if !self.can_search() {
            return None;
        }
        let suggest = |name: &String| {
            if let Some(help) = find_other(name) {
                return Some(help);
            }
            let is_field = usage != NameUse::Call
                && (self.find_field(ty, name)).is_some_and(|(_, field)| {
                    field
                        .borrow()
                        .vis
                        .is_visible_from(&self.current_mod.borrow())
                });
            let name = if is_field {
                name.clone()
            } else {
                let call = (usage != NameUse::Target).then(|| self.shown_call(ty, name, scope));
                match call.flatten() {
                    Some(_) if usage == NameUse::Call => name.clone(),
                    Some(call) => call,
                    None => return explain(name),
                }
            };
            Some(format!("there is a similar name: `{name}`"))
        };
        [Source::Program, Source::Library]
            .into_iter()
            .find_map(|source| {
                let mut names = self.type_names(ty, source);
                if source == Source::Program {
                    let others = OTHER_METHODS.iter().flat_map(|(names, _)| *names);
                    names.extend(others.map(|name| name.to_string()));
                }
                similar(name, &names).into_iter().find_map(suggest)
            })
    }
}
