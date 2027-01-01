//! トークンの並びから、項目の宣言と、`///`に書いた説明を読む。構文木は作らない

use crate::doc::extract::{Function, Item, ItemKind};
use crate::source::Source;
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, TokenKind};
use std::ops::Range;

#[derive(Clone)]
pub struct Reader<'s> {
    pub source: &'s Source,
    lines: Vec<&'s str>,
    /// 次に読むトークンの位置
    pub idx: usize,
}

impl<'s> Reader<'s> {
    pub fn new(source: &'s Source) -> Self {
        Reader {
            source,
            lines: source.file.text.lines().collect(),
            idx: 0,
        }
    }

    pub fn kind(&self) -> &'s TokenKind {
        self.kind_at(self.idx)
    }

    /// 範囲の外は、`Eof`として扱う
    pub fn kind_at(&self, idx: usize) -> &'s TokenKind {
        self.source
            .tokens
            .get(idx)
            .map_or(&TokenKind::Eof, |token| &token.kind)
    }

    pub fn is_end(&self) -> bool {
        matches!(self.kind(), TokenKind::Eof | TokenKind::CloseDelim(_))
    }

    /// `begin`から始まる括弧の、次のトークンの位置。括弧ではない場合は、次のトークンになる
    pub fn skip_group(&self, begin: usize) -> usize {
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
    pub fn find_from(&self, begin: usize, is_match: impl Fn(&TokenKind) -> bool) -> usize {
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
    pub fn skip_past(&mut self, kind: TokenKind) -> usize {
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
    pub fn skip_generics(&self, begin: usize) -> usize {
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
    pub fn text(&self, range: Range<usize>) -> String {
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
    pub fn docs_before(&self, idx: usize) -> String {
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
    pub fn docs_inside(&self, line: usize) -> String {
        let lines = self.lines.get(line..).unwrap_or_default();
        join_docs(
            lines
                .iter()
                .skip_while(|line| line.trim().is_empty())
                .map_while(|line| comment(line, "//!")),
        )
    }

    /// `#[derive(..)]`など。名前と、トークンの範囲を返す
    pub fn attributes(&mut self) -> Vec<(String, Range<usize>)> {
        let mut attrs = vec![];
        while *self.kind() == TokenKind::Pound {
            let begin = self.idx;
            self.idx = self.skip_group(begin + 1);
            attrs.push((self.name(begin + 2), begin..self.idx));
        }
        attrs
    }

    /// 公開範囲を読み飛ばす。どこからでも使える場合は、`true`を返す
    pub fn visibility(&mut self) -> bool {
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

    pub fn name(&self, idx: usize) -> String {
        match self.kind_at(idx) {
            TokenKind::Identifier(name) => name.to_string(),
            _ => String::new(),
        }
    }

    /// 次にあるのは、定数の宣言か。`const`は予約語ではない
    pub fn is_const(&self) -> bool {
        self.name(self.idx) == "const" && !self.name(self.idx + 1).is_empty()
    }

    /// 定数。`vis`は、`pub`があればその位置で、なければ`const`の位置。値が長い場合は省略する
    pub fn constant(&mut self, vis: usize, docs: String) -> Function {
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
    pub fn function(&mut self, vis: usize, docs: String) -> Function {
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
    pub fn function_declaration(&self, range: Range<usize>) -> String {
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

    /// 型の別名か、関連型。`vis`は、`pub`があればその位置で、なければ`type`の位置
    pub fn alias(&mut self, vis: usize, docs: String) -> Function {
        let name = self.name(self.idx + 1);
        let end = self.skip_past(TokenKind::Semi);
        Function {
            name,
            docs,
            declaration: self.text(vis..end) + ";",
        }
    }

    /// 構造体の宣言と、フィールドの名前と説明。`vis`は、`pub`があればその位置で、なければ`struct`の位置。
    /// `is_lang`は、中身がコンパイラにあるか。`is_public`の場合は、公開しているフィールドだけになる
    pub fn of_struct(
        &mut self,
        vis: usize,
        is_lang: bool,
        is_public: bool,
    ) -> (String, Vec<(String, String)>) {
        let body = self.find_from(self.idx, |kind| {
            let delimiters = [Delimiter::Brace, Delimiter::Parenthesis];
            matches!(kind, TokenKind::OpenDelim(delimiter) if delimiters.contains(delimiter))
        });
        let header = self.text(vis..body);
        let end = self.skip_group(body);
        let is_newtype = *self.kind_at(body) == TokenKind::OpenDelim(Delimiter::Parenthesis);
        let (fields, members) = if is_newtype && is_public {
            (self.newtype_field(body, end), vec![])
        } else if is_newtype {
            (self.text(body..end) + ";", vec![])
        } else {
            self.fields(body, is_lang, is_public)
        };
        self.idx = end + usize::from(*self.kind_at(end) == TokenKind::Semi);
        (header + &fields, members)
    }

    /// `enum`の宣言と、値の名前と説明。`vis`は、`pub`があればその位置で、なければ`enum`の位置
    pub fn of_enum(&mut self, vis: usize) -> (String, Vec<(String, String)>) {
        let body = self.find_from(self.idx, |kind| {
            matches!(kind, TokenKind::OpenDelim(Delimiter::Brace))
        });
        let header = self.text(vis..body);
        let (values, members) = self.enum_values(body);
        self.idx = self.skip_group(body);
        (header + &values, members)
    }

    /// 構造体の`{ .. }`の中のフィールド
    fn fields(
        &mut self,
        body: usize,
        is_lang: bool,
        is_public: bool,
    ) -> (String, Vec<(String, String)>) {
        let mut fields = vec![];
        let mut members = vec![];
        let mut has_hidden = is_lang;
        self.idx = body + 1;
        while !self.is_end() {
            let docs = self.docs_before(self.idx);
            self.attributes();
            let vis = self.idx;
            let is_shown = self.visibility() || !is_public;
            let name = self.name(self.idx);
            let end = self.end_of_field(self.idx);
            if is_shown {
                fields.push(self.text(vis..end) + ",");
                members.push((name, docs));
            } else {
                has_hidden = true;
            }
            self.idx = end;
            self.skip_past(TokenKind::Comma);
        }
        if fields.is_empty() {
            let fields = if has_hidden { " { .. }" } else { " {}" };
            return (fields.to_string(), members);
        }
        if has_hidden {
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

    pub fn of_trait(&mut self, vis: usize, name: String, docs: String) -> Item {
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
}

/// `{`と`}`で囲んで、1行ずつ字下げする
pub fn block(lines: &[String]) -> String {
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

fn join_docs<'l>(lines: impl Iterator<Item = &'l str>) -> String {
    let docs = lines.collect::<Vec<_>>().join("\n");
    docs.trim_matches('\n').to_string()
}
