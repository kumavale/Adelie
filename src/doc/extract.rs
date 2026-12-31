//! ソースから、公開している項目の宣言と、`///`に書いた説明を取り出す
//!
//! 型を調べる必要はないので、構文木は作らずに、トークンの並びから項目を探す。.NET SDKがなくても使える。
//! 関数の本体などは読み飛ばすので、その中の誤りは報告しない。
//! 括弧の対応は、読み込んだ時に調べてある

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
    source: &'s Source,
    lines: Vec<&'s str>,
    errors: &'s RefCell<Errors>,
    idx: usize,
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
            source,
            lines: source.file.text.lines().collect(),
            errors,
            idx: 0,
            found,
        }
    }

    fn kind(&self) -> &'s TokenKind {
        self.kind_at(self.idx)
    }

    /// 範囲の外は、`Eof`として扱う
    fn kind_at(&self, idx: usize) -> &'s TokenKind {
        self.source
            .tokens
            .get(idx)
            .map_or(&TokenKind::Eof, |token| &token.kind)
    }

    fn is_end(&self) -> bool {
        matches!(self.kind(), TokenKind::Eof | TokenKind::CloseDelim(_))
    }

    /// `begin`から始まる括弧の、次のトークンの位置。括弧ではない場合は、次のトークンになる
    fn skip_group(&self, begin: usize) -> usize {
        let mut depth = 0;
        let mut idx = begin;
        loop {
            match self.kind_at(idx) {
                TokenKind::Eof => return idx,
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
            idx += 1;
            if depth <= 0 {
                return idx;
            }
        }
    }

    /// `begin`から後ろで、括弧の外にある、`is_match`のトークンの位置。
    /// ない場合は、外側の閉じ括弧か、ファイルの終わりになる
    fn find_from(&self, begin: usize, is_match: impl Fn(&TokenKind) -> bool) -> usize {
        let mut idx = begin;
        loop {
            match self.kind_at(idx) {
                kind if is_match(kind) => return idx,
                TokenKind::Eof | TokenKind::CloseDelim(_) => return idx,
                _ => idx = self.skip_group(idx),
            }
        }
    }

    /// 括弧の外にある、次の`kind`の後まで進む。`kind`の位置を返す。
    /// ない場合は、外側の閉じ括弧か、ファイルの終わりまで進む
    fn skip_past(&mut self, kind: TokenKind) -> usize {
        let end = self.find_from(self.idx, |other| *other == kind);
        self.idx = end + (*self.kind_at(end) == kind) as usize;
        end
    }

    /// フィールドの宣言の、次の`,`の位置。`Dictionary<string, i32>`の`,`は含まない
    fn end_of_field(&self, begin: usize) -> usize {
        let mut idx = begin;
        loop {
            let end = self.find_from(idx, |kind| matches!(kind, TokenKind::Comma | TokenKind::Lt));
            if *self.kind_at(end) != TokenKind::Lt {
                return end;
            }
            idx = self.skip_generics(end).max(end + 1);
        }
    }

    /// `<..>`の次のトークンの位置。`<`で始まらない場合は、`begin`になる
    fn skip_generics(&self, begin: usize) -> usize {
        let mut depth = 0;
        let mut idx = begin;
        loop {
            match self.kind_at(idx) {
                TokenKind::Lt => depth += 1,
                TokenKind::Gt => depth -= 1,
                TokenKind::Shr => depth -= 2,
                TokenKind::Eof => return idx,
                _ => (),
            }
            if depth <= 0 {
                return if idx == begin { begin } else { idx + 1 };
            }
            idx = self.skip_group(idx);
        }
    }

    /// `range`のトークンの、ソースでの書き方。複数行の場合は、最初の行の字下げに合わせて、左に寄せる
    fn text(&self, range: Range<usize>) -> String {
        let Some([first, .., last] | [first @ last]) = self.source.tokens.get(range) else {
            return String::new();
        };
        let line = |number: usize| self.lines.get(number - 1).copied().unwrap_or_default();
        let slice = |number: usize, cols: Range<usize>| -> String {
            line(number)
                .chars()
                .skip(cols.start)
                .take(cols.len())
                .collect()
        };
        if first.line == last.line {
            return slice(first.line, first.cur.start..last.cur.end);
        }
        let indent = line(first.line)
            .chars()
            .take_while(|c| c.is_whitespace())
            .count();
        let dedent = |text: &str| -> String {
            let spaces = text
                .chars()
                .take(indent)
                .take_while(|c| c.is_whitespace())
                .count();
            text.chars()
                .skip(spaces)
                .collect::<String>()
                .trim_end()
                .to_string()
        };
        let mut lines = vec![slice(first.line, first.cur.start..usize::MAX)];
        lines.extend((first.line + 1..last.line).map(|number| dedent(line(number))));
        lines.push(dedent(&slice(last.line, 0..last.cur.end)));
        lines.join("\n")
    }

    /// `idx`のトークンの直前の行に、続けて書いた`///`の内容
    fn docs_before(&self, idx: usize) -> String {
        let Some(token) = self.source.tokens.get(idx) else {
            return String::new();
        };
        let begin = idx
            .checked_sub(1)
            .map_or(0, |prev| self.source.tokens[prev].line);
        let lines = self
            .lines
            .get(begin..token.line - 1)
            .unwrap_or_default()
            .iter()
            .rev()
            .map_while(|line| comment(line, "///"))
            .collect::<Vec<_>>();
        join_docs(lines.into_iter().rev())
    }

    /// `line`行目から後ろの先頭に、続けて書いた`//!`の内容
    fn docs_inside(&self, line: usize) -> String {
        let lines = self.lines.get(line..).unwrap_or_default();
        join_docs(
            lines
                .iter()
                .skip_while(|line| line.trim().is_empty())
                .map_while(|line| comment(line, "//!")),
        )
    }

    /// モジュールの中身。`line`は、中身が始まる行の番号で、0から始まる。
    /// `is_visible`が`false`の場合は、`impl`だけを集める
    fn module(&mut self, path: Vec<String>, line: usize, is_visible: bool) -> Module {
        let mut module = Module {
            docs: self.docs_inside(line),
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
        while !self.is_end() {
            let begin = self.idx;
            self.item(&mut module, is_visible);
            if self.idx == begin {
                break;
            }
        }
        module
    }

    fn item(&mut self, module: &mut Module, is_visible: bool) {
        let begin = self.idx;
        let docs = self.docs_before(begin);
        let attrs = self.attributes();
        if attrs.iter().any(|(attr, _)| attr == "test") {
            let body = self.find_from(self.idx, |kind| {
                matches!(
                    kind,
                    TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi
                )
            });
            self.idx = self.skip_group(body);
            return;
        }
        let derives = attrs
            .iter()
            .filter(|(attr, _)| attr == "derive")
            .map(|(_, range)| self.text(range.clone()) + "\n")
            .collect::<String>();
        let vis = self.idx;
        let is_pub = self.visibility() && is_visible && !is_hidden(&attrs);
        let keyword = self.idx;
        if self.is_const() {
            let constant = self.constant(vis, docs);
            if is_pub {
                module.items.push(constant.into_item(ItemKind::Constant));
            }
            return;
        }
        if self.name(keyword) == "type" {
            let name = self.name(keyword + 1);
            let end = self.skip_past(TokenKind::Semi);
            if !is_pub {
                self.found.private_names.insert(name);
                return;
            }
            let alias = Function {
                name,
                docs,
                declaration: self.text(vis..end) + ";",
            };
            module.items.push(alias.into_item(ItemKind::Alias));
            return;
        }
        let TokenKind::Keyword(kind) = self.kind() else {
            self.report(|at| expected(at, "an item"));
            return;
        };
        let name = self.name(keyword + 1);
        let item = match kind {
            Keyword::Fn => self.function(vis, docs).into_item(ItemKind::Function),
            Keyword::Struct | Keyword::Class => {
                // 標準ライブラリの`Vec`など。中身はコンパイラにある
                let is_lang = attrs.iter().any(|(attr, _)| attr == "lang");
                let body = self.find_from(keyword, |kind| {
                    let delimiters = [Delimiter::Brace, Delimiter::Parenthesis];
                    matches!(kind, TokenKind::OpenDelim(delimiter) if delimiters.contains(delimiter))
                });
                let header = derives + &self.text(vis..body);
                let end = self.skip_group(body);
                let is_newtype =
                    *self.kind_at(body) == TokenKind::OpenDelim(Delimiter::Parenthesis);
                let (fields, members) = if is_newtype {
                    (self.newtype_field(body, end), vec![])
                } else {
                    self.fields(body, is_lang)
                };
                self.idx = end + usize::from(*self.kind_at(end) == TokenKind::Semi);
                Item {
                    kind: ItemKind::Struct,
                    name,
                    docs,
                    declaration: header + &fields,
                    members,
                    functions: vec![],
                    impls: vec![],
                }
            }
            Keyword::Enum => {
                let body = self.find_from(keyword, |kind| {
                    matches!(kind, TokenKind::OpenDelim(Delimiter::Brace))
                });
                let header = derives + &self.text(vis..body);
                let (values, members) = self.enum_values(body);
                self.idx = self.skip_group(body);
                Item {
                    kind: ItemKind::Enum,
                    name,
                    docs,
                    declaration: header + &values,
                    members,
                    functions: vec![],
                    impls: vec![],
                }
            }
            Keyword::Trait => self.of_trait(vis, name, docs),
            Keyword::Impl => {
                self.of_impl(docs, &module.path);
                return;
            }
            Keyword::Mod => {
                self.child(module, name, docs, is_pub);
                return;
            }
            Keyword::Use => {
                let end = self.skip_past(TokenKind::Semi);
                if is_pub {
                    module.imports.push(self.text(vis..end) + ";");
                }
                return;
            }
            Keyword::Extern => {
                self.idx = self.skip_group(keyword + 1);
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
        let tokens = &self.source.tokens;
        if let Some(token) = tokens.get(self.idx).or(tokens.last()) {
            error(Location::new(self.errors, std::slice::from_ref(token)));
        }
    }

    /// `#[derive(..)]`など。名前と、トークンの範囲を返す
    fn attributes(&mut self) -> Vec<(String, Range<usize>)> {
        let mut attrs = vec![];
        while *self.kind() == TokenKind::Pound {
            let begin = self.idx;
            self.idx = self.skip_group(begin + 1);
            attrs.push((self.name(begin + 2), begin..self.idx));
        }
        attrs
    }

    /// 公開範囲を読み飛ばす。どこからでも使える場合は、`true`を返す
    fn visibility(&mut self) -> bool {
        if *self.kind() != TokenKind::Keyword(Keyword::Pub) {
            return false;
        }
        self.idx += 1;
        let is_restricted = *self.kind() == TokenKind::OpenDelim(Delimiter::Parenthesis);
        if is_restricted {
            self.idx = self.skip_group(self.idx);
        }
        !is_restricted
    }

    fn name(&self, idx: usize) -> String {
        match self.kind_at(idx) {
            TokenKind::Identifier(name) => name.to_string(),
            _ => String::new(),
        }
    }

    /// `mod a { .. }`か`mod a;`。`docs`は、`mod`の前に書いた説明
    fn child(&mut self, module: &mut Module, name: String, docs: String, is_visible: bool) {
        let name_idx = self.idx + 1;
        let body = name_idx + 1;
        let path = [&module.path[..], &[name]].concat();
        let child = if *self.kind_at(body) == TokenKind::OpenDelim(Delimiter::Brace) {
            let line = self.source.tokens[body].line;
            self.idx = body + 1;
            let child = self.module(path, line, is_visible);
            self.idx = self.skip_group(body);
            Some(child)
        } else {
            self.idx = body + 1;
            // ファイルがない場合は、既にエラーを報告している
            let source = self.source.modules.get(&name_idx);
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

    /// 次にあるのは、定数の宣言か。`const`は予約語ではない
    fn is_const(&self) -> bool {
        self.name(self.idx) == "const" && !self.name(self.idx + 1).is_empty()
    }

    /// 定数。`vis`は、`pub`があればその位置で、なければ`const`の位置。値が長い場合は省略する
    fn constant(&mut self, vis: usize, docs: String) -> Function {
        const MAX_LEN: usize = 100;
        let name = self.name(self.idx + 1);
        let value = self.find_from(self.idx, |kind| *kind == TokenKind::Assign);
        let end = self.skip_past(TokenKind::Semi);
        let mut declaration = self.text(vis..end) + ";";
        if declaration.contains('\n') || declaration.chars().count() > MAX_LEN {
            declaration = self.text(vis..value) + " = ..;";
        }
        Function {
            name,
            docs,
            declaration,
        }
    }

    /// 関数。`vis`は、`pub`があればその位置で、なければ`fn`の位置
    fn function(&mut self, vis: usize, docs: String) -> Function {
        let name_idx = self.idx + 1;
        let name = match self.kind_at(name_idx) {
            TokenKind::Keyword(Keyword::Ctor) => ".ctor".to_string(),
            // 標準ライブラリの`#[builtin]`のモジュールに書く、`println!`など
            _ if *self.kind_at(name_idx + 1) == TokenKind::Not => self.name(name_idx) + "!",
            _ => self.name(name_idx),
        };
        let body = self.find_from(name_idx, |kind| {
            matches!(
                kind,
                TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi
            )
        });
        self.idx = self.skip_group(body);
        Function {
            name,
            docs,
            declaration: self.function_declaration(vis..body),
        }
    }

    /// 関数の本体より前の部分。標準ライブラリの`#[caller_location]`の付いた仮引数は、書く必要がないので取り除く
    fn function_declaration(&self, range: Range<usize>) -> String {
        let hidden = range
            .clone()
            .find(|idx| *self.kind_at(*idx) == TokenKind::Pound);
        let Some(hidden) = hidden else {
            return self.text(range);
        };
        let end = self.find_from(hidden + 1, |kind| *kind == TokenKind::Comma);
        let before = self.text(range.start..hidden);
        if *self.kind_at(end) == TokenKind::Comma {
            let space = if before.ends_with('(') { "" } else { " " };
            return before + space + &self.text(end + 1..range.end);
        }
        let before = before.trim_end_matches(',');
        before.to_string() + &self.text(end..range.end)
    }

    /// 構造体の`{ .. }`のうち、公開しているフィールド
    fn fields(&mut self, body: usize, is_lang: bool) -> (String, Vec<(String, String)>) {
        let mut fields = vec![];
        let mut members = vec![];
        let mut has_private = is_lang;
        self.idx = body + 1;
        while !self.is_end() {
            let docs = self.docs_before(self.idx);
            self.attributes();
            let vis = self.idx;
            let is_pub = self.visibility();
            let name = self.name(self.idx);
            let end = self.end_of_field(self.idx);
            if is_pub {
                fields.push(self.text(vis..end) + ",");
                members.push((name, docs));
            } else {
                has_private = true;
            }
            self.idx = end;
            self.skip_past(TokenKind::Comma);
        }
        if fields.is_empty() {
            let fields = if has_private { " { .. }" } else { " {}" };
            return (fields.to_string(), members);
        }
        if has_private {
            fields.push("..".to_string());
        }
        (block(&fields), members)
    }

    /// `struct Meters(pub f64);`の、`body`から`end`までの`(pub f64)`
    fn newtype_field(&mut self, body: usize, end: usize) -> String {
        // `pub (i32, i32)`は、公開したタプルになる
        let is_restricted = *self.kind_at(body + 2) == TokenKind::OpenDelim(Delimiter::Parenthesis)
            && matches!(
                self.kind_at(body + 3),
                TokenKind::Keyword(
                    Keyword::Crate | Keyword::In | Keyword::SelfLower | Keyword::Super
                )
            );
        if *self.kind_at(body + 1) == TokenKind::Keyword(Keyword::Pub) && !is_restricted {
            self.text(body..end) + ";"
        } else {
            "(..);".to_string()
        }
    }

    fn enum_values(&mut self, body: usize) -> (String, Vec<(String, String)>) {
        let mut values = vec![];
        let mut members = vec![];
        self.idx = body + 1;
        while !self.is_end() {
            let docs = self.docs_before(self.idx);
            self.attributes();
            let begin = self.idx;
            let end = self.skip_past(TokenKind::Comma);
            values.push(self.text(begin..end) + ",");
            members.push((self.name(begin), docs));
        }
        (block(&values), members)
    }

    fn of_trait(&mut self, vis: usize, name: String, docs: String) -> Item {
        let body = self.find_from(self.idx, |kind| {
            matches!(kind, TokenKind::OpenDelim(Delimiter::Brace))
        });
        // 実装する時に、必ず書くもの
        let mut required = vec![];
        let mut members = vec![];
        let mut functions = vec![];
        self.idx = body + 1;
        while !self.is_end() {
            let docs = self.docs_before(self.idx);
            self.attributes();
            let begin = self.idx;
            if *self.kind() == TokenKind::Keyword(Keyword::Fn) {
                let function = self.function(begin, docs);
                if *self.kind_at(self.idx - 1) == TokenKind::Semi {
                    required.push(function.declaration.clone() + ";");
                }
                functions.push(function);
                continue;
            }
            // `type Item;`
            let end = self.skip_past(TokenKind::Semi);
            required.push(self.text(begin..end) + ";");
            members.push((self.name(begin + 1), docs));
        }
        self.idx = self.skip_group(body);
        let required = if required.is_empty() {
            " { .. }".to_string()
        } else {
            block(&required)
        };
        Item {
            kind: ItemKind::Trait,
            name,
            docs,
            declaration: self.text(vis..body) + &required,
            members,
            functions,
            impls: vec![],
        }
    }

    fn of_impl(&mut self, docs: String, scope: &[String]) {
        let begin = self.idx;
        let is_body = |kind: &TokenKind| matches!(kind, TokenKind::OpenDelim(Delimiter::Brace));
        let body = self.find_from(begin, is_body);
        let header = self.text(begin..body);
        let generics = begin + 1..self.skip_generics(begin + 1);
        let of_for = self.find_from(generics.end, |kind| {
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
                self.name(idx) == name
                    && matches!(self.kind_at(idx - 1), TokenKind::Lt | TokenKind::Comma)
            })
        };
        let target = match self.kind_at(target_idx) {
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
                    self.kind_at(idx),
                    TokenKind::Colon | TokenKind::Keyword(Keyword::Where)
                )
            }) || matches!(target, Target::Named(_))
                && (target_idx..body).any(|idx| match self.kind_at(idx) {
                    TokenKind::Identifier(name) if is_param(name) => !args.insert(name),
                    // `a::b::Stack<..>`の型の名前
                    TokenKind::Identifier(_) => idx > self.path_end(target_idx),
                    TokenKind::PathSep | TokenKind::Lt | TokenKind::Comma | TokenKind::Gt => false,
                    _ => true,
                }));
        let mut functions = vec![];
        self.idx = body + 1;
        while !self.is_end() {
            let docs = self.docs_before(self.idx);
            let is_hidden = is_hidden(&self.attributes());
            let vis = self.idx;
            let is_pub = self.visibility() && !is_hidden;
            if self.is_const() {
                let constant = self.constant(vis, docs);
                if is_pub {
                    functions.push(constant);
                }
                continue;
            }
            if *self.kind() != TokenKind::Keyword(Keyword::Fn) {
                // `type Item = T;`
                self.skip_past(TokenKind::Semi);
                continue;
            }
            let mut function = self.function(vis, docs);
            if !is_pub {
                continue;
            }
            if has_bounds {
                function.declaration = header.clone() + &block(&[function.declaration]);
            }
            functions.push(function);
        }
        self.idx = self.skip_group(body);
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
        self.name(self.path_end(begin))
    }

    /// `a::b::C<T>`の、`C`の位置
    fn path_end(&self, begin: usize) -> usize {
        let mut idx = begin;
        while *self.kind_at(idx + 1) == TokenKind::PathSep {
            idx += 2;
        }
        idx
    }
}

/// 標準ライブラリの、利用者が直接使わない項目に付ける`#[hidden]`があるか
fn is_hidden(attrs: &[(String, Range<usize>)]) -> bool {
    attrs.iter().any(|(attr, _)| attr == "hidden")
}

/// `{`と`}`で囲んで、1行ずつ字下げする
fn block(lines: &[String]) -> String {
    let lines = lines
        .iter()
        .flat_map(|line| line.lines())
        .map(|line| format!("    {line}\n"))
        .collect::<String>();
    format!(" {{\n{lines}}}")
}

/// `line`が`prefix`で始まるコメントの場合は、その内容。`////`は普通のコメントになる
fn comment<'l>(line: &'l str, prefix: &str) -> Option<&'l str> {
    let text = line.trim_start().strip_prefix(prefix)?;
    if prefix == "///" && text.starts_with('/') {
        return None;
    }
    Some(text.strip_prefix(' ').unwrap_or(text).trim_end())
}

fn join_paragraphs(docs: [String; 2]) -> String {
    let docs = docs.into_iter().filter(|docs| !docs.is_empty());
    docs.collect::<Vec<_>>().join("\n\n")
}

fn join_docs<'l>(lines: impl Iterator<Item = &'l str>) -> String {
    let docs = lines.collect::<Vec<_>>().join("\n");
    docs.trim_matches('\n').to_string()
}
