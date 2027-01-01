//! カーソルの位置に書けるものの一覧
//!
//! カーソルの位置に名前`CURSOR`を入れて、構文解析と型検査が、そこに何を書けるかを`Context`に記録する。
//! 途中まで書いた名前で絞り込むのは、エディタに任せる

use crate::codegen::trait_item::within_function;
use crate::error::Place;
use crate::json::Json;
use crate::lsp::declaration::Description;
use crate::lsp::describe::{Describer, Found};
use crate::lsp::one_line;
use crate::lsp::query::{Markup, show_docs};
use crate::program::callee::Callee;
use crate::program::names::{Call, Context, Names, NewArg, Scope, Symbol};
use crate::program::object::{Object, ObjectKind};
use crate::program::resolve::candidates::{BUILTIN_TYPES, Member};
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::{Def, NameKind};
use crate::program::traits::StdTrait;
use crate::program::types::RRType;
use crate::standard;
use crate::syntax::ast::BUILTINS;
use crate::syntax::keyword::{KEYWORDS, Keyword};
use std::cell::RefCell;
use std::rc::Rc;

/// 何を表すか。Language Server Protocolで決まっている番号になる
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ItemKind {
    Method = 2,
    Function = 3,
    Field = 5,
    Variable = 6,
    Class = 7,
    Trait = 8,
    Module = 9,
    Property = 10,
    Enum = 13,
    Keyword = 14,
    Variant = 20,
    Constant = 21,
    Struct = 22,
    TypeParam = 25,
}

/// 並べる順番。よく使うものを先に並べる
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Group {
    /// 変数、フィールド、型引数
    Local,
    /// プログラムが宣言したものと、型のメソッド
    Own,
    /// `use`を書かずに使える標準ライブラリのものと、トレイトのメソッド
    Standard,
    /// キーワードと、マクロと、言語に組み込まれている型
    Language,
    /// .NETのライブラリのもの
    Library,
    /// `self`を受け取るので、`i32::abs`のようにも書けるが、普通は`.`の後ろに書くもの
    Receiver,
}

/// 候補
pub struct Item {
    pub label: String,
    pub kind: ItemKind,
    group: Group,
    pub description: Description,
}

impl Item {
    /// キーワードか、言語に組み込まれている型
    fn of_language(name: &str) -> Self {
        Item {
            label: name.to_string(),
            kind: ItemKind::Keyword,
            group: Group::Language,
            description: Description::default(),
        }
    }
}

/// キーワードを書ける場所
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Site {
    /// 文の始まり
    Statement,
    Expression,
    Pattern,
    Type,
    /// 型引数の条件など、トレイトだけを書く場所
    Trait,
    Import,
    /// 関数や型などの宣言の始まり
    Item,
    /// `impl`とトレイトの中の、宣言の始まり
    Member,
}

impl Site {
    fn of(usage: NameUse, scope: &Scope) -> Self {
        match usage {
            NameUse::Value | NameUse::Call | NameUse::Target if scope.is_statement => {
                Site::Statement
            }
            NameUse::Value | NameUse::Call | NameUse::Target => Site::Expression,
            NameUse::Pattern => Site::Pattern,
            NameUse::Type | NameUse::TypeOrTrait => Site::Type,
            NameUse::Trait => Site::Trait,
            NameUse::Import => Site::Import,
        }
    }

    /// `keyword`から書き始めることができるか。`else`のように、何かの続きに書くものは含まない
    fn accepts(self, keyword: Keyword) -> bool {
        let is_expression = matches!(self, Site::Statement | Site::Expression);
        let is_item = matches!(self, Site::Statement | Site::Item);
        match keyword {
            Keyword::As | Keyword::Else | Keyword::In | Keyword::Where | Keyword::Ctor => false,
            // `extern`の中だけに書く
            Keyword::Class => false,
            Keyword::Break
            | Keyword::Continue
            | Keyword::If
            | Keyword::Loop
            | Keyword::Match
            | Keyword::Return => is_expression,
            Keyword::For | Keyword::Let | Keyword::While => self == Site::Statement,
            Keyword::True | Keyword::False => is_expression || self == Site::Pattern,
            Keyword::Enum
            | Keyword::Extern
            | Keyword::Impl
            | Keyword::Mod
            | Keyword::Struct
            | Keyword::Trait
            | Keyword::Use => is_item,
            Keyword::Pub => matches!(self, Site::Item | Site::Member),
            Keyword::Fn => is_item || matches!(self, Site::Member | Site::Type),
            Keyword::Dyn => self == Site::Type,
            Keyword::Mut => self == Site::Pattern,
            Keyword::Crate | Keyword::Super => !matches!(self, Site::Item | Site::Member),
            // 値の`self`は、変数として扱う
            Keyword::SelfLower => self == Site::Import,
            Keyword::SelfUpper => is_expression || matches!(self, Site::Pattern | Site::Type),
        }
    }

    /// 予約語ではない、宣言の始まりの名前
    fn contextual(self) -> &'static [&'static str] {
        match self {
            Site::Statement | Site::Item | Site::Member => &["const", "type"],
            _ => &[],
        }
    }
}

/// `CURSOR`を入れた場所に書けるもの。並べる順番になっている
pub fn candidates(describer: &Describer) -> Vec<Item> {
    let program = describer.program;
    let Some(names) = &program.names else {
        return vec![];
    };
    let Names {
        contexts,
        focused,
        calls,
        candidates,
        ..
    } = &mut *names.borrow_mut();
    // `a.f`の`f`を、変数の名前としても解析することがある
    contexts.sort_by_key(|context| matches!(context, Context::Path { .. }));
    let complete = || {
        let call = calls.first().into_iter();
        let arg_names = call.flat_map(|call| arg_names(call, candidates));
        let completer = Completer(describer);
        let complete = |context| completer.complete(context);
        let (others, contexts): (Vec<_>, Vec<_>) =
            contexts.iter().partition(|context| context.is_additional());
        let mut found = contexts.into_iter().map(complete);
        let mut items = found.find(|items| !items.is_empty()).unwrap_or_default();
        items.extend(others.into_iter().flat_map(complete));
        items.extend(arg_names);
        items.sort_by_key(|item| item.group);
        items
    };
    let func = focused.iter().find_map(|name| {
        let mut functions = describer.functions.values();
        functions.find(|func| Place::of(func.token).as_ref() == Some(name))
    });
    match func {
        // 型引数の条件などを、型検査をする時と同じにする
        Some(func) => within_function(program, func, complete),
        None => complete(),
    }
}

pub fn to_json(items: &[Item], markup: Markup) -> Json {
    let to_json = |(index, item): (usize, &Item)| {
        let docs = show_docs(&item.description);
        let mut detail = one_line(&item.description.declaration);
        // 型の中身は、長くなるので省く
        if matches!(
            item.kind,
            ItemKind::Class | ItemKind::Enum | ItemKind::Struct | ItemKind::Trait
        ) {
            detail.truncate(detail.find(" {").unwrap_or(detail.len()));
        }
        // 絞り込んだ後も、この順番に並べる
        let order = format!("{index:05}");
        let mut entries = vec![
            ("label", (&*item.label).into()),
            ("kind", (item.kind as usize).into()),
            ("sortText", (&*order).into()),
        ];
        if !detail.is_empty() {
            entries.push(("detail", (&*detail).into()));
        }
        if !docs.is_empty() {
            entries.push(("documentation", markup.to_json(&docs)));
        }
        Json::object(entries)
    };
    Json::Array(items.iter().enumerate().map(to_json).collect())
}

/// 引数の始まりに書ける、`width:`のような仮引数の名前。`candidates`は、`Names::candidates`
fn arg_names(call: &Call, candidates: &[(Place, Vec<Callee>)]) -> Vec<Item> {
    let colon = match call.new_arg {
        Some(NewArg::NameOrValue) => ":",
        Some(NewArg::Name) => "",
        None => return vec![],
    };
    let mut candidates = candidates.iter().rev();
    let callees = candidates.find(|(place, _)| *place == call.begin);
    let mut items: Vec<Item> = vec![];
    for callee in callees.into_iter().flat_map(|(_, callees)| callees) {
        let params = callee.decls.iter().zip(&callee.params).skip(call.unnamed);
        for (decl, ty) in params {
            if let Some(name) = &decl.name
                && !call.named.contains(name)
                && let label = format!("{name}{colon}")
                && !items.iter().any(|item| item.label == label)
            {
                let declaration = format!("{name}: {}", ty.get_type());
                items.push(Item {
                    label,
                    kind: ItemKind::Field,
                    group: Group::Local,
                    description: Description::new(String::new(), declaration),
                });
            }
        }
    }
    items
}

struct Completer<'a, 'p, 's>(&'a Describer<'p, 's>);

impl<'s> Completer<'_, '_, 's> {
    fn complete(&self, context: &Context) -> Vec<Item> {
        let program = self.0.program;
        match context {
            Context::Member { receiver, scope } => {
                let members = program.member_candidates(receiver, scope).into_iter();
                members
                    .filter_map(|(name, member)| self.of_member(receiver, name, member))
                    .collect()
            }
            Context::Property {
                owner,
                scope,
                written,
            } => {
                let properties = program.property_candidates(&owner.get_type(), scope);
                let properties = properties
                    .into_iter()
                    .filter(|(name, _)| !written.contains(name));
                properties
                    .filter_map(|(name, member)| self.of_property(owner, name, member))
                    .collect()
            }
            Context::Field(objects)
            | Context::Variable(objects)
            | Context::Alternative(objects) => {
                let objects = objects.iter().filter_map(|field| self.of_object(field));
                objects.collect()
            }
            Context::Path {
                path,
                index,
                usage,
                scope,
            } => {
                let mut items = vec![];
                if *index == 0 && path.base.is_none() {
                    items = self.of_scope(Site::of(*usage, scope), scope);
                }
                let defs = program.path_candidates(path, *index, *usage).into_iter();
                items.extend(defs.filter_map(|(name, def)| self.of_def(name, &def, *index == 0)));
                items
            }
            Context::Item { is_member } => keywords(match is_member {
                true => Site::Member,
                false => Site::Item,
            })
            .collect(),
            Context::Macro => self.macros("").collect(),
            Context::AssocName(path) => match program.find_def(path, NameKind::Type) {
                Ok(Def::Trait(tr)) => {
                    let of_trait = tr.ty();
                    let items = tr.assoc.iter().filter_map(|item| {
                        let symbol = Symbol::AssocType(of_trait.clone(), item.name.clone());
                        let found = self.0.find(&symbol);
                        self.item(item.name.clone(), ItemKind::TypeParam, Group::Own, found)
                    });
                    items.collect()
                }
                _ => vec![],
            },
            Context::AssocType(names) => {
                let items = names.iter().filter_map(|(name, symbol)| {
                    let found = self.0.find(symbol);
                    self.item(name.clone(), ItemKind::TypeParam, Group::Own, found)
                });
                items.collect()
            }
            Context::Derive => {
                let traits = StdTrait::derivable().filter_map(|of_trait| {
                    let found = self.0.find(&Symbol::Derive(of_trait))?;
                    let name = of_trait.name().to_string();
                    self.item(name, ItemKind::Trait, Group::Standard, Some(found))
                });
                traits.collect()
            }
        }
    }

    /// 標準ライブラリの中だけで使うものは、候補にしない
    fn item(
        &self,
        label: String,
        kind: ItemKind,
        group: Group,
        found: Option<Found>,
    ) -> Option<Item> {
        let place = found.as_ref().and_then(|found| found.place.as_ref());
        let is_hidden = place.is_some_and(|place| {
            let file = self.0.files.get(&place.file.path);
            file.is_some_and(|file| file.is_hidden(&place.bytes))
        });
        (!is_hidden).then(|| Item {
            label,
            kind,
            group,
            description: found.map(|found| found.description).unwrap_or_default(),
        })
    }

    fn of_object(&self, obj: &Rc<RefCell<Object>>) -> Option<Item> {
        let obj = obj.borrow();
        let kind = match obj.kind {
            ObjectKind::Field => ItemKind::Field,
            ObjectKind::Local | ObjectKind::Param => ItemKind::Variable,
        };
        self.item(obj.name.clone(), kind, Group::Local, self.0.of_object(&obj))
    }

    fn of_member(&self, receiver: &RRType, name: String, member: Member) -> Option<Item> {
        match member {
            Member::Field(field) => self.of_object(&field),
            Member::Builtin(ty) => {
                let found = self.0.find(&Symbol::Method {
                    receiver: RRType::new(ty),
                    name: name.clone(),
                    callee: Rc::default(),
                });
                self.item(name, ItemKind::Method, Group::Own, found)
            }
            Member::Method(methods) => {
                let first = methods.first()?;
                let group = match first.of_trait {
                    Some(_) => Group::Standard,
                    None if first.function.is_none() => Group::Library,
                    None => Group::Own,
                };
                let found = self.0.find(&Symbol::Method {
                    receiver: receiver.clone(),
                    name: name.clone(),
                    callee: Rc::new(RefCell::new(Some(first.clone()))),
                });
                let found = found.map(|found| with_count(found, methods.len()));
                self.item(name, ItemKind::Method, group, found)
            }
        }
    }

    /// .NETの型の`Button { Text: .. }`の`Text`
    fn of_property(&self, owner: &RRType, name: String, member: Member) -> Option<Item> {
        let item = self.of_member(owner, name, member)?;
        Some(Item {
            kind: ItemKind::Property,
            group: Group::Local,
            ..item
        })
    }

    /// `is_first`は、`std::iter`の`std`のような、最初の名前か
    fn of_def(&self, name: String, def: &Def<'s>, is_first: bool) -> Option<Item> {
        let kind = match def {
            Def::Module(_) | Def::Namespace(_) => ItemKind::Module,
            Def::Trait(_) => ItemKind::Trait,
            Def::Enum(_) => ItemKind::Enum,
            Def::Class(cl) if cl.borrow().variants.is_some() => ItemKind::Enum,
            Def::Variant(..) => ItemKind::Variant,
            Def::Constructor(cl, _) if cl.borrow().newtype.is_none() => ItemKind::Variant,
            Def::Class(_) | Def::Constructor(..) | Def::Alias(_) => ItemKind::Struct,
            Def::LibraryType(types) if types[0].is_valuetype() => ItemKind::Struct,
            Def::LibraryType(_) => ItemKind::Class,
            Def::StaticField(_) => ItemKind::Field,
            Def::Fn(func) | Def::AssociatedFn(_, func) if func.is_const => ItemKind::Constant,
            Def::Fn(_) | Def::AssociatedFn(..) | Def::TraitFn(..) | Def::LangFn(_) => {
                ItemKind::Function
            }
            Def::LibraryFn(..) => ItemKind::Function,
        };
        let mut needs_self = match def {
            Def::Fn(func) | Def::AssociatedFn(_, func) | Def::TraitFn(_, func, _) => {
                !func.is_static
            }
            _ => false,
        };
        let found = match def {
            Def::LangFn(lang) => self.0.of_lang(*lang, &name),
            Def::LibraryFn(owner, name) => {
                let library = self.0.program.library().ok()?;
                let functions = library.find_functions(owner, name).ok()?;
                let is_static = |func: &&Callee| func.is_static || func.is_ctor;
                let first = functions.iter().find(is_static);
                needs_self = first.is_none();
                let found = self.0.of_callee(first.or(functions.first())?);
                found.map(|found| with_count(found, functions.len()))
            }
            def => self.0.of_def(def),
        };
        let place = found.as_ref().and_then(|found| found.place.as_ref());
        let is_std = place.is_some_and(|place| {
            let file = self.0.files.get(&place.file.path);
            file.is_some_and(|file| file.is_std())
        });
        let group = match def {
            _ if needs_self => Group::Receiver,
            Def::Namespace(_) | Def::LibraryType(_) | Def::LibraryFn(..) | Def::StaticField(_) => {
                Group::Library
            }
            Def::Enum(ed) | Def::Variant(ed, _) if ed.declared_at.is_none() => Group::Library,
            Def::TraitFn(..) => Group::Standard,
            _ if is_first && is_std => Group::Standard,
            _ => Group::Own,
        };
        self.item(name, kind, group, found)
    }

    /// 1つの名前だけを書いた場所で使える、モジュールに属さないもの
    fn of_scope(&self, site: Site, scope: &Scope) -> Vec<Item> {
        let is_expression = matches!(site, Site::Statement | Site::Expression);
        let mut items = vec![];
        if is_expression {
            items.extend((scope.variables.iter()).filter_map(|obj| self.of_object(obj)));
        }
        if is_expression || site == Site::Type {
            items.extend(scope.type_params.iter().filter_map(|place| {
                let found = self.0.find(&Symbol::TypeParam(place.clone()));
                let name = place.text()?.to_string();
                self.item(name, ItemKind::TypeParam, Group::Local, found)
            }));
            items.extend(BUILTIN_TYPES.iter().map(|name| Item::of_language(name)));
        }
        if is_expression {
            items.extend(self.macros("!"));
        }
        let self_type = Keyword::SelfUpper.to_string();
        items.extend(keywords(site).filter(|item| scope.has_self_type || item.label != self_type));
        items
    }

    /// `println!`など。`end`は、名前の後ろに書くもの
    fn macros(&self, end: &str) -> impl Iterator<Item = Item> {
        BUILTINS.iter().filter_map(move |(name, _)| {
            let found = self.0.of_builtin(standard::BUILTIN_FILE, name);
            let label = format!("{name}{end}");
            self.item(label, ItemKind::Function, Group::Language, found)
        })
    }
}

/// 同じ名前の関数が2つ以上ある場合に、残りの数も表示する。`found`は、そのうちの1つ
fn with_count(mut found: Found, count: usize) -> Found {
    if count > 1 {
        let declaration = &mut found.description.declaration;
        declaration.push_str(&format!(" (+{})", count - 1));
    }
    found
}

fn keywords(site: Site) -> impl Iterator<Item = Item> {
    let keywords = KEYWORDS.iter().filter(move |(_, kw)| site.accepts(*kw));
    let names = keywords.map(|(name, _)| *name);
    (names.chain(site.contextual().iter().copied())).map(Item::of_language)
}
