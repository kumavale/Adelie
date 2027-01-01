//! 見つからない名前の直し方を案内する。打ち間違いに似ている名前と、他の言語での書き方の直し方がある

use crate::error::{Fix, Help};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::resolve::candidates::{BUILTIN_TYPES, Source};
use crate::program::resolve::{Cause, Def, NameKind};
use crate::program::types::{RRType, Type};
use crate::syntax::ast::Path;
use crate::syntax::lexer::is_variable_name;
use crate::utils::similar;
use std::collections::HashSet;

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

/// 他の言語の関数の名前と、代わりの書き方
const OTHER_FUNCTIONS: &[(&[&str], &str)] = &[
    (
        &["len", "length", "strlen", "sizeof"],
        "call the method of the value: `x.len()`",
    ),
    (
        &["str", "repr"],
        "write `x.to_string()`, or `format!(\"{x:?}\")` for any type",
    ),
    (
        &["int"],
        "write `x as i32` for a number, or `x.parse::<i32>()` for a string",
    ),
    (
        &["float", "double"],
        "write `x as f64` for a number, or `x.parse::<f64>()` for a string",
    ),
    (
        &["printf", "puts", "echo"],
        "use `println!(..)` to print a line",
    ),
    (
        &["range"],
        "write `0..<n` for a range, or import `std::random::range` for a random number",
    ),
    (&["input", "gets", "scanf"], "use `read_line!()`"),
];

/// 他の言語の関数`name`の代わりの書き方
fn other_function(name: &str) -> Option<String> {
    // 数値のメソッドと同じ名前のもの
    let args = match name {
        "abs" | "ceil" | "floor" | "round" | "sqrt" => Some(""),
        "max" | "min" | "pow" => Some("y"),
        _ => None,
    };
    if let Some(args) = args {
        return Some(format!("call the method of the value: `x.{name}({args})`"));
    }
    let (_, help) = (OTHER_FUNCTIONS.iter()).find(|(names, _)| names.contains(&name))?;
    Some(help.to_string())
}

/// 似ている名前を探す回数の上限。全ての名前と比べるので、誤りがとても多いプログラムでは、時間がかかりすぎる
const MAX_SEARCHES: usize = 100;

/// 他の言語の型の名前と、同じ意味の型
pub fn other_type(name: &str) -> Option<&'static str> {
    let mut types = OTHER_TYPES.iter();
    let (_, ty) = types.find(|(names, _)| names.contains(&name))?;
    Some(ty)
}

/// 他の言語の型の名前から始まる`segments`の代わりに使う型
pub(super) fn suggest_type(segments: &[String]) -> Option<Help> {
    let name = segments[0].as_str();
    let ty = other_type(name)?;
    if let [_, function] = segments {
        // .NETの関数の名前は、大文字から始まる
        if !function.starts_with(|c: char| c.is_ascii_lowercase()) {
            return None;
        }
        if ty == "string" && matches!(function.as_str(), "from" | "new") {
            return Some("write only the literal: the type of `\"a\"` is `string`".into());
        }
    }
    let message = format!("use `{ty}` instead");
    Some(Help::new(message, Fix::rename(name, ty)))
}

/// 打ち間違えた`name`に似ている`other`
pub fn similar_name(name: &str, other: &str) -> Help {
    Help::new(
        format!("there is a similar name: `{other}`"),
        Fix::rename(name, other),
    )
}

/// 名前の、書いた場所での使い方
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NameUse {
    Value,
    /// 関数の呼び出し
    Call,
    /// 値を入れる場所
    Target,
    Pattern,
    Type,
    Trait,
    /// `impl`の後ろか、`a::b`の`a`
    TypeOrTrait,
    Import,
}

impl NameUse {
    /// `def`を、この使い方で使えるか
    pub(super) fn accepts(self, def: &Def) -> bool {
        match self {
            NameUse::Pattern => match def {
                Def::Fn(func) | Def::AssociatedFn(_, func) => func.is_const,
                Def::Constructor(..) | Def::Variant(..) | Def::StaticField(_) => true,
                Def::Class(_) | Def::Alias(_) | Def::LibraryType(_) => true,
                _ => false,
            },
            NameUse::Type => !matches!(def, Def::Module(_) | Def::Namespace(_) | Def::Trait(_)),
            NameUse::Trait => matches!(def, Def::Trait(_)),
            NameUse::TypeOrTrait => NameUse::Type.accepts(def) || NameUse::Trait.accepts(def),
            NameUse::Value | NameUse::Call | NameUse::Target | NameUse::Import => true,
        }
    }

    /// 型かトレイトだけを書く場所か
    pub fn is_type(self) -> bool {
        self.kinds() == [NameKind::Type]
    }

    fn kinds(self) -> &'static [NameKind] {
        match self {
            NameUse::Value | NameUse::Call | NameUse::Target => &[NameKind::Value],
            NameUse::Type | NameUse::Trait | NameUse::TypeOrTrait => &[NameKind::Type],
            NameUse::Pattern | NameUse::Import => &[NameKind::Type, NameKind::Value],
        }
    }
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
    pub fn suggest_name(&self, path: &Path, usage: NameUse) -> Option<Help> {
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
                return Some(help.into());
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
        let found = sources.find_map(|source| {
            let mut names = self.names_beside(path, index, source);
            if source == Source::Program {
                names.extend(builtins.iter().cloned());
            }
            let found = similar(name, &names).into_iter().find(is_usable)?;
            Some(found.clone())
        })?;
        Some(similar_name(name, &found))
    }

    /// 似ている名前を探してもよいか。探す回数を数える
    fn can_search(&self) -> bool {
        // 誤りは表示しない
        if self.is_tolerant {
            return false;
        }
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
    pub fn explain_value(&self, path: &Path, usage: NameUse) -> Option<Help> {
        let [name] = &path.segments[..] else {
            return None;
        };
        let name = name.as_str();
        if matches!(name, "null" | "nil" | "nullptr") {
            let help = "there is no null: use `Option`, and write `None` if there is no value";
            return Some(help.into());
        }
        let replace = |to: &str| Help::new(format!("write `{to}`"), Fix::rename(name, to));
        if matches!(name, "True" | "False") {
            return Some(replace(&name.to_lowercase()));
        }
        if usage == NameUse::Call
            && let Some(help) = other_function(name)
        {
            return Some(help.into());
        }
        if matches!(name, "console" | "Console") {
            return Some("use `println!(..)` to print a line".into());
        }
        let tables = self.symbol_tables.borrow();
        let receiver = (tables.iter().rev()).find_map(|table| {
            let table = table.borrow();
            let (_, obj) = table.find_with_scope("self")?;
            Some(obj.borrow().ty.get_type().auto_deref())
        })?;
        if name == "this" {
            return Some(replace("self"));
        }
        // C#では、`this.`を省略できる
        if usage == NameUse::Call {
            let scope = self.current_mod.borrow().clone();
            let call = self.shown_call(&receiver, name, &scope)?;
            return Some(Help::new(
                format!("to call the method, write `self.{call}`"),
                Fix::rename(name, format!("self.{name}")),
            ));
        }
        self.find_field(&receiver, name)?;
        Some(Help::new(
            format!("to use the field, write `self.{name}`"),
            Fix::rename(name, format!("self.{name}")),
        ))
    }

    /// `ty`型の値にない、`value.name`か`value.name(..)`の直し方
    pub fn suggest_member(
        &self,
        ty: &Type,
        name: &str,
        usage: NameUse,
        scope: &[String],
    ) -> Option<Help> {
        let ty = &match ty {
            Type::Owned(content) => content.get_type(),
            ty => ty.clone(),
        };
        let find_other = |found: &str| {
            (usage != NameUse::Target)
                .then(|| self.suggest_other_method(ty, found, name, scope))
                .flatten()
        };
        if let Some(help) = find_other(name) {
            return Some(help);
        }
        let find = |method: &str| {
            let methods = self.find_methods(&RRType::new(ty.clone()), method, scope);
            methods.unwrap_or_default()
        };
        let explain = |name: &str| explain_property(name, Some(ty), "", usage, find);
        if let Some(help) = explain(name) {
            return Some(help.into());
        }
        if usage == NameUse::Value
            && let Some(call) = self.shown_call(ty, name, scope)
        {
            let message = format!("to call the method, write `{call}`");
            return Some(match call.ends_with("()") {
                true => Help::new(message, Fix::rename(name, call)),
                false => message.into(),
            });
        }
        if !self.can_search() {
            return None;
        }
        let suggest = |found: &String| {
            if let Some(help) = find_other(found) {
                return Some(help);
            }
            let is_field = usage != NameUse::Call
                && (self.find_field(ty, found)).is_some_and(|(_, field)| {
                    field
                        .borrow()
                        .vis
                        .is_visible_from(&self.current_mod.borrow())
                });
            let found = if is_field {
                found.clone()
            } else {
                let call = (usage != NameUse::Target).then(|| self.shown_call(ty, found, scope));
                match call.flatten() {
                    Some(_) if usage == NameUse::Call => found.clone(),
                    Some(call) => call,
                    None => return explain(found).map(Help::from),
                }
            };
            Some(similar_name(name, &found))
        };
        [Source::Program, Source::Library]
            .into_iter()
            .find_map(|source| {
                let mut names = self.type_names(ty, source);
                if source == Source::Program {
                    names.extend(Self::other_method_names());
                }
                similar(name, &names).into_iter().find_map(suggest)
            })
    }
}
