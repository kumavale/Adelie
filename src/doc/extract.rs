//! ソースから、公開している項目の宣言と、`///`に書いた説明を取り出す
//!
//! 型を調べる必要はないので、構文木は作らずに、トークンの並びから項目を探す。.NET SDKがなくても使える。
//! 関数の本体などは読み飛ばすので、その中の誤りは報告しない。
//! 括弧の対応は、読み込んだ時に調べてある

use crate::doc::reader::{Reader, block};
use crate::error::{Code, Errors, Location, expected, report_error};
use crate::source::Source;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::MAX_DEPTH;
use crate::syntax::token::{Delimiter, TokenKind};
use std::cell::RefCell;
use std::collections::HashSet;
use std::ops::Range;

/// プログラムの全体
#[derive(Debug, Default)]
pub struct Docs {
    pub root: Module,
    /// `impl i32 { .. }`のように、言語に組み込まれている型に書いた`impl`の対象
    pub primitives: Vec<Item>,
}

#[derive(Debug, Default)]
pub struct Module {
    /// 最も外側のモジュールの名前から始まるパス
    pub path: Vec<String>,
    /// 先頭の`//!`に書いた説明
    pub docs: String,
    pub items: Vec<Item>,
    /// `pub use a::b;`
    pub imports: Vec<String>,
    pub modules: Vec<Module>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ItemKind {
    Struct,
    Enum,
    Trait,
    Function,
    Constant,
    Alias,
    Primitive,
}

#[derive(Debug)]
pub struct Item {
    pub kind: ItemKind,
    pub name: String,
    pub docs: String,
    /// 表示する宣言。`Primitive`の場合は空になる
    pub declaration: String,
    /// フィールド、`enum`の値、関連型の、名前と説明
    pub members: Vec<(String, String)>,
    pub functions: Vec<Function>,
    /// 型の場合は、実装しているトレイト。トレイトの場合は、実装している型。`impl Clone for File`のように表す
    pub impls: Vec<String>,
}

/// メソッドなど、型かトレイトの関数。`impl`に書いた定数も、同じように扱う
#[derive(Debug)]
pub struct Function {
    pub name: String,
    pub docs: String,
    pub declaration: String,
}

/// 見つけた`impl`
#[derive(Debug)]
struct Impl {
    /// `impl<T> Clone for Vec<T>`
    header: String,
    of_trait: Option<String>,
    target: Target,
    docs: String,
    functions: Vec<Function>,
    /// 書いてあるモジュールのパス
    scope: Vec<String>,
}

/// `impl`の対象の型
#[derive(Debug)]
enum Target {
    /// `string`など、言語に組み込まれている型
    Primitive(String),
    /// 最後の名前
    Named(String),
    /// `(A, B)`や、全ての型に対する`impl<T> A for T`など。トレイトの説明だけに載せる
    Other,
}

/// 全てのモジュールから集めたもの
#[derive(Default)]
struct Found {
    impls: Vec<Impl>,
    /// 公開していない、型とトレイトの名前
    private_names: HashSet<String>,
}

/// `name`は、最も外側のモジュールの名前
pub fn extract(source: &Source, name: &str, errors: &RefCell<Errors>) -> Docs {
    let mut found = Found::default();
    let path = vec![name.to_string()];
    let root = Extractor::new(source, errors, &mut found).module(path, 0, true);
    let mut docs = Docs {
        root,
        primitives: vec![],
    };
    attach_impls(&mut docs, found);
    docs
}

/// `impl`を、対象の型とトレイトの説明に加える
fn attach_impls(docs: &mut Docs, found: Found) {
    let is_type = |kind| matches!(kind, ItemKind::Struct | ItemKind::Enum);
    let is_trait = |kind| kind == ItemKind::Trait;
    for im in found.impls {
        // `System::Exception`のような、プログラムの外のものは載せる
        let is_private = |name: &String| found.private_names.contains(name);
        if let Some(name) = &im.of_trait
            && is_private(name)
            && find(&mut docs.root, &im.scope, name, is_trait).is_none()
        {
            continue;
        }
        let of_type = match &im.target {
            Target::Primitive(name) => Some(primitive(docs, name)),
            Target::Named(name) => {
                let item = find(&mut docs.root, &im.scope, name, is_type);
                if item.is_none() && is_private(name) {
                    continue;
                }
                item
            }
            Target::Other => None,
        };
        if let Some(item) = of_type {
            if im.of_trait.is_some() {
                item.impls.push(im.header.clone());
            }
            if im.of_trait.is_none() {
                item.docs = join_paragraphs([std::mem::take(&mut item.docs), im.docs]);
            }
            item.functions.extend(im.functions);
        }
        if let Some(name) = &im.of_trait
            && let Some(item) = find(&mut docs.root, &im.scope, name, is_trait)
        {
            item.impls.push(im.header);
        }
    }
    // メソッドのない型は、トレイトの説明だけに載せる
    docs.primitives.retain(|item| !item.functions.is_empty());
}

fn primitive<'d>(docs: &'d mut Docs, name: &str) -> &'d mut Item {
    let index = docs
        .primitives
        .iter()
        .position(|item| item.name == name)
        .unwrap_or_else(|| {
            docs.primitives.push(Item {
                kind: ItemKind::Primitive,
                name: name.to_string(),
                docs: String::new(),
                declaration: String::new(),
                members: vec![],
                functions: vec![],
                impls: vec![],
            });
            docs.primitives.len() - 1
        });
    &mut docs.primitives[index]
}

/// `name`という名前の項目。`scope`のモジュールにない場合は、全体から探す
fn find<'d>(
    root: &'d mut Module,
    scope: &[String],
    name: &str,
    is_kind: impl Fn(ItemKind) -> bool,
) -> Option<&'d mut Item> {
    let mut found: Option<&mut Item> = None;
    let mut modules = vec![root];
    while let Some(module) = modules.pop() {
        let is_scope = module.path == scope;
        for item in &mut module.items {
            if item.name == name && is_kind(item.kind) && (is_scope || found.is_none()) {
                found = Some(item);
            }
        }
        modules.extend(&mut module.modules);
    }
    found
}

struct Extractor<'s> {
    reader: Reader<'s>,
    errors: &'s RefCell<Errors>,
    found: &'s mut Found,
}

impl Function {
    /// 型に属さない場合の項目
    fn into_item(self, kind: ItemKind) -> Item {
        Item {
            kind,
            name: self.name,
            docs: self.docs,
            declaration: self.declaration,
            members: vec![],
            functions: vec![],
            impls: vec![],
        }
    }
}

impl<'s> Extractor<'s> {
    fn new(source: &'s Source, errors: &'s RefCell<Errors>, found: &'s mut Found) -> Self {
        Extractor {
            reader: Reader::new(source),
            errors,
            found,
        }
    }

    /// モジュールの中身。`line`は、中身が始まる行の番号で、0から始まる。
    /// `is_visible`が`false`の場合は、`impl`だけを集める
    fn module(&mut self, path: Vec<String>, line: usize, is_visible: bool) -> Module {
        let mut module = Module {
            docs: self.reader.docs_inside(line),
            path,
            ..Default::default()
        };
        // ファイルを再帰で処理するので、制限しないと、スタックがあふれる
        if module.path.len() > MAX_DEPTH {
            self.report(|at| {
                report_error(at, Code::LimitExceeded, "the modules are nested too deeply")
            });
            return module;
        }
        while !self.reader.is_end() {
            let begin = self.reader.idx;
            self.item(&mut module, is_visible);
            if self.reader.idx == begin {
                break;
            }
        }
        module
    }

    fn item(&mut self, module: &mut Module, is_visible: bool) {
        let begin = self.reader.idx;
        let docs = self.reader.docs_before(begin);
        let attrs = self.reader.attributes();
        if attrs.iter().any(|(attr, _)| attr == "test") {
            let body = self.reader.find_from(self.reader.idx, |kind| {
                matches!(
                    kind,
                    TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi
                )
            });
            self.reader.idx = self.reader.skip_group(body);
            return;
        }
        let derives = attrs
            .iter()
            .filter(|(attr, _)| attr == "derive")
            .map(|(_, range)| self.reader.text(range.clone()) + "\n")
            .collect::<String>();
        let vis = self.reader.idx;
        let is_pub = self.reader.visibility() && is_visible && !is_hidden(&attrs);
        let keyword = self.reader.idx;
        if self.reader.is_const() {
            let constant = self.reader.constant(vis, docs);
            if is_pub {
                module.items.push(constant.into_item(ItemKind::Constant));
            }
            return;
        }
        if self.reader.name(keyword) == "type" {
            let alias = self.reader.alias(vis, docs);
            if is_pub {
                module.items.push(alias.into_item(ItemKind::Alias));
            } else {
                self.found.private_names.insert(alias.name);
            }
            return;
        }
        let TokenKind::Keyword(kind) = self.reader.kind() else {
            self.report(|at| expected(at, "an item"));
            return;
        };
        let name = self.reader.name(keyword + 1);
        let item = match kind {
            Keyword::Fn => self
                .reader
                .function(vis, docs)
                .into_item(ItemKind::Function),
            Keyword::Struct | Keyword::Class => {
                // 標準ライブラリの`Vec`など。中身はコンパイラにある
                let is_lang = attrs.iter().any(|(attr, _)| attr == "lang");
                let (declaration, members) = self.reader.of_struct(vis, is_lang, true);
                Item {
                    kind: ItemKind::Struct,
                    name,
                    docs,
                    declaration: derives + &declaration,
                    members,
                    functions: vec![],
                    impls: vec![],
                }
            }
            Keyword::Enum => {
                let (declaration, members) = self.reader.of_enum(vis);
                Item {
                    kind: ItemKind::Enum,
                    name,
                    docs,
                    declaration: derives + &declaration,
                    members,
                    functions: vec![],
                    impls: vec![],
                }
            }
            Keyword::Trait => self.reader.of_trait(vis, name, docs),
            Keyword::Impl => {
                self.of_impl(docs, &module.path);
                return;
            }
            Keyword::Mod => {
                self.child(module, name, docs, is_pub);
                return;
            }
            Keyword::Use => {
                let end = self.reader.skip_past(TokenKind::Semi);
                if is_pub {
                    module.imports.push(self.reader.text(vis..end) + ";");
                }
                return;
            }
            Keyword::Extern => {
                self.reader.idx = self.reader.skip_group(keyword + 1);
                return;
            }
            _ => {
                self.report(|at| expected(at, "an item"));
                return;
            }
        };
        if is_pub {
            module.items.push(item);
        } else if item.kind != ItemKind::Function {
            self.found.private_names.insert(item.name);
        }
    }

    /// 次に読むトークンの場所に、エラーを報告する
    fn report(&self, error: impl Fn(Location)) {
        let tokens = &self.reader.source.tokens;
        if let Some(token) = tokens.get(self.reader.idx).or(tokens.last()) {
            error(Location::new(self.errors, std::slice::from_ref(token)));
        }
    }

    /// `mod a { .. }`か`mod a;`。`docs`は、`mod`の前に書いた説明
    fn child(&mut self, module: &mut Module, name: String, docs: String, is_visible: bool) {
        let name_idx = self.reader.idx + 1;
        let body = name_idx + 1;
        let path = [&module.path[..], &[name]].concat();
        let child = if *self.reader.kind_at(body) == TokenKind::OpenDelim(Delimiter::Brace) {
            let line = self.reader.source.tokens[body].line;
            self.reader.idx = body + 1;
            let child = self.module(path, line, is_visible);
            self.reader.idx = self.reader.skip_group(body);
            Some(child)
        } else {
            self.reader.idx = body + 1;
            // ファイルがない場合は、既にエラーを報告している
            let source = self.reader.source.modules.get(&name_idx);
            source.map(|source| {
                Extractor::new(source, self.errors, self.found).module(path, 0, is_visible)
            })
        };
        if let Some(mut child) = child
            && is_visible
        {
            child.docs = join_paragraphs([docs, child.docs]);
            module.modules.push(child);
        }
    }

    fn of_impl(&mut self, docs: String, scope: &[String]) {
        let begin = self.reader.idx;
        let is_body = |kind: &TokenKind| matches!(kind, TokenKind::OpenDelim(Delimiter::Brace));
        let body = self.reader.find_from(begin, is_body);
        let header = self.reader.text(begin..body);
        let generics = begin + 1..self.reader.skip_generics(begin + 1);
        let of_for = self.reader.find_from(generics.end, |kind| {
            is_body(kind) || *kind == TokenKind::Keyword(Keyword::For)
        });
        let of_trait = (of_for < body).then(|| self.path_name(generics.end));
        let target_idx = if of_trait.is_some() {
            of_for + 1
        } else {
            generics.end
        };
        let is_param = |name: &str| {
            let mut params = generics.clone();
            params.any(|idx| {
                self.reader.name(idx) == name
                    && matches!(
                        self.reader.kind_at(idx - 1),
                        TokenKind::Lt | TokenKind::Comma
                    )
            })
        };
        let target = match self.reader.kind_at(target_idx) {
            kind @ TokenKind::Type(_) => Target::Primitive(kind.to_string()),
            TokenKind::OpenDelim(Delimiter::Bracket) if of_trait.is_none() => {
                Target::Primitive("array".to_string())
            }
            TokenKind::Identifier(name) if is_param(name) => Target::Other,
            TokenKind::Identifier(_) | TokenKind::Keyword(_) => {
                Target::Named(self.path_name(target_idx))
            }
            _ => Target::Other,
        };

        // 条件のある`impl`と、`impl Stack<i32>`のような特定の型だけの`impl`の関数は、条件も表示する
        let mut args = HashSet::new();
        let has_bounds = of_trait.is_none()
            && ((begin..body).any(|idx| {
                matches!(
                    self.reader.kind_at(idx),
                    TokenKind::Colon | TokenKind::Keyword(Keyword::Where)
                )
            }) || matches!(target, Target::Named(_))
                && (target_idx..body).any(|idx| match self.reader.kind_at(idx) {
                    TokenKind::Identifier(name) if is_param(name) => !args.insert(name),
                    // `a::b::Stack<..>`の型の名前
                    TokenKind::Identifier(_) => idx > self.path_end(target_idx),
                    TokenKind::PathSep | TokenKind::Lt | TokenKind::Comma | TokenKind::Gt => false,
                    _ => true,
                }));
        let mut functions = vec![];
        self.reader.idx = body + 1;
        while !self.reader.is_end() {
            let docs = self.reader.docs_before(self.reader.idx);
            let is_hidden = is_hidden(&self.reader.attributes());
            let vis = self.reader.idx;
            let is_pub = self.reader.visibility() && !is_hidden;
            if self.reader.is_const() {
                let constant = self.reader.constant(vis, docs);
                if is_pub {
                    functions.push(constant);
                }
                continue;
            }
            if *self.reader.kind() != TokenKind::Keyword(Keyword::Fn) {
                // `type Item = T;`
                self.reader.skip_past(TokenKind::Semi);
                continue;
            }
            let mut function = self.reader.function(vis, docs);
            if !is_pub {
                continue;
            }
            if has_bounds {
                function.declaration = header.clone() + &block(&[function.declaration]);
            }
            functions.push(function);
        }
        self.reader.idx = self.reader.skip_group(body);
        self.found.impls.push(Impl {
            header,
            of_trait,
            target,
            docs,
            functions,
            scope: scope.to_vec(),
        });
    }

    /// `a::b::C<T>`の`C`
    fn path_name(&self, begin: usize) -> String {
        self.reader.name(self.path_end(begin))
    }

    /// `a::b::C<T>`の、`C`の位置
    fn path_end(&self, begin: usize) -> usize {
        let mut idx = begin;
        while *self.reader.kind_at(idx + 1) == TokenKind::PathSep {
            idx += 2;
        }
        idx
    }
}

/// 標準ライブラリの、利用者が直接使わない項目に付ける`#[hidden]`があるか
pub fn is_hidden(attrs: &[(String, Range<usize>)]) -> bool {
    attrs.iter().any(|(attr, _)| attr == "hidden")
}

fn join_paragraphs(docs: [String; 2]) -> String {
    let docs = docs.into_iter().filter(|docs| !docs.is_empty());
    docs.collect::<Vec<_>>().join("\n\n")
}
