//! `use`や`match`の分岐などを加える

use super::{Change, Converter};
use crate::lsp::declaration::{begin_of_attributes, begin_of_item, previous_group};
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, TokenKind};
use std::ops::Range;

const INDENT: &str = "    ";

/// 加えた分岐の中身
const ARM_BODY: &str = "panic!(\"not implemented\")";

impl<'s> Converter<'s> {
    /// `use path;`を、`place`があるモジュールの、`use`の後ろに加える
    pub(super) fn import(&self, place: &Range<usize>, path: &str) -> Option<Change> {
        let at = self
            .tokens
            .partition_point(|token| token.bytes.end <= place.start);
        let mut begin = 0;
        let mut outer = at;
        while let Some(open) = self.enclosing_open(outer) {
            let keyword = open.checked_sub(2).map(|idx| self.kind(idx));
            if keyword == Some(&TokenKind::Keyword(Keyword::Mod)) {
                begin = open + 1;
                break;
            }
            outer = open;
        }
        let mut reader = self.reader.clone();
        reader.idx = begin;
        let mut last = None;
        loop {
            let start = reader.idx;
            reader.attributes();
            reader.visibility();
            let is_import = match reader.kind() {
                TokenKind::Keyword(Keyword::Use) => true,
                TokenKind::Keyword(Keyword::Mod) => {
                    *reader.kind_at(reader.idx + 2) == TokenKind::Semi
                }
                _ => false,
            };
            let end = reader.find_from(reader.idx, |kind| *kind == TokenKind::Semi);
            if !is_import || *reader.kind_at(end) != TokenKind::Semi {
                reader.idx = start;
                break;
            }
            last = Some((start, end));
            reader.idx = end + 1;
        }
        let newline = self.newline();
        if let Some((start, end)) = last {
            let indent = self.indent_of(self.tokens[start].bytes.start);
            let next = self.tokens.get(end + 1);
            let end = self.tokens[end].bytes.end;
            let rest = self.text[end..].lines().next().unwrap_or_default();
            let end_of_line = end + rest.len();
            if next.is_some_and(|next| !next.bytes.is_empty() && next.bytes.start < end_of_line) {
                return Some((end..end, format!(" use {path};")));
            }
            // 同じ行のコメントの後ろに書く
            let end = end_of_line;
            return Some((end..end, format!("{newline}{indent}use {path};")));
        }
        let first = self.tokens.get(reader.idx)?;
        if first.kind == TokenKind::Eof || matches!(first.kind, TokenKind::CloseDelim(_)) {
            return None;
        }
        let start = first.bytes.start;
        if !self.is_first_in_line(start) {
            return Some((start..start, format!("use {path}; ")));
        }
        let start = self.begin_of_comments(start);
        let indent = self.indent_of(first.bytes.start);
        Some((
            start..start,
            format!("{indent}use {path};{newline}{newline}"),
        ))
    }

    fn newline(&self) -> &'static str {
        match self.text.contains("\r\n") {
            true => "\r\n",
            false => "\n",
        }
    }

    /// `offset`がある行の始まり
    fn begin_of_line(&self, offset: usize) -> usize {
        self.text[..offset].rfind('\n').map_or(0, |idx| idx + 1)
    }

    /// `offset`の前に、空白しかないか
    fn is_first_in_line(&self, offset: usize) -> bool {
        self.text[self.begin_of_line(offset)..offset]
            .trim()
            .is_empty()
    }

    /// `offset`がある行の、始まりの空白
    fn indent_of(&self, offset: usize) -> &'s str {
        let line = &self.text[self.begin_of_line(offset)..];
        &line[..line.len() - line.trim_start_matches([' ', '\t']).len()]
    }

    /// `offset`から始まる項目の、すぐ上に続くコメントの始まり。`//!`は、ファイルの説明なので含めない
    fn begin_of_comments(&self, offset: usize) -> usize {
        let mut begin = self.begin_of_line(offset);
        while begin > 0 {
            let previous = self.begin_of_line(begin - 1);
            let line = self.text[previous..begin].trim();
            if !line.starts_with("//") || line.starts_with("//!") {
                break;
            }
            begin = previous;
        }
        begin
    }

    /// `place`に名前がある型の宣言に、`#[derive(..)]`を加える
    pub(super) fn derive(&self, place: &Range<usize>, traits: &str) -> Option<Change> {
        let name = self.find(place)?.start;
        let begin = begin_of_item(&self.reader, name.checked_sub(1)?);
        let attributes = begin_of_attributes(&self.reader, begin);
        let is_derive = |idx: &usize| {
            matches!(self.kind(*idx), TokenKind::Identifier(name) if name == "derive")
                && *self.kind_before(*idx) == TokenKind::OpenDelim(Delimiter::Bracket)
                && *self.kind(idx + 1) == TokenKind::OpenDelim(Delimiter::Parenthesis)
        };
        if let Some(derive) = (attributes..begin).find(is_derive) {
            let close = self.reader.skip_group(derive + 1).checked_sub(1)?;
            let separator = match self.kind_before(close) {
                TokenKind::OpenDelim(_) => "",
                TokenKind::Comma => " ",
                _ => ", ",
            };
            let at = self.tokens[close - 1].bytes.end;
            return Some((at..at, format!("{separator}{traits}")));
        }
        let start = self.tokens.get(begin)?.bytes.start;
        if !self.is_first_in_line(start) {
            return Some((start..start, format!("#[derive({traits})] ")));
        }
        let (indent, newline) = (self.indent_of(start), self.newline());
        Some((
            start..start,
            format!("#[derive({traits})]{newline}{indent}"),
        ))
    }

    /// `place`で使える型引数`param`の宣言に、条件を加える
    pub(super) fn bound(
        &self,
        place: &Range<usize>,
        param: &str,
        of_trait: &str,
    ) -> Option<Change> {
        let at = self
            .tokens
            .partition_point(|token| token.bytes.end <= place.start);
        let is_declaration = |open: &usize| {
            let is_named = |keyword: Option<usize>| {
                matches!(
                    keyword.map(|idx| self.kind(idx)),
                    Some(TokenKind::Keyword(
                        Keyword::Fn | Keyword::Struct | Keyword::Enum | Keyword::Trait
                    ))
                )
            };
            *self.kind(*open) == TokenKind::Lt
                && (*self.kind_before(*open) == TokenKind::Keyword(Keyword::Impl)
                    || is_named(open.checked_sub(2)))
        };
        for open in (0..at).rev().filter(is_declaration) {
            let is_body = |kind: &TokenKind| {
                matches!(
                    kind,
                    TokenKind::Semi | TokenKind::OpenDelim(Delimiter::Brace)
                )
            };
            let end = self.reader.skip_group(self.reader.find_from(open, is_body));
            if end < at {
                continue;
            }
            if let Some(change) = self.bound_in(open, param, of_trait) {
                return Some(change);
            }
        }
        None
    }

    /// `open`から始まる`<T, U: Copy>`の中の、型引数`param`に条件を加える
    fn bound_in(&self, open: usize, param: &str, of_trait: &str) -> Option<Change> {
        let close = self.reader.skip_generics(open).checked_sub(1)?;
        let is_param = |idx: &usize| {
            matches!(self.kind(*idx), TokenKind::Identifier(name) if name == param)
                && matches!(self.kind_before(*idx), TokenKind::Lt | TokenKind::Comma)
                && self.depth_of_generics(open, *idx) == 1
        };
        let name = (open + 1..close).find(is_param)?;
        let end = self.tokens[name].bytes.end;
        if *self.kind(name + 1) != TokenKind::Colon {
            return Some((end..end, format!(": {of_trait}")));
        }
        let is_end = |idx: &usize| {
            matches!(self.kind(*idx), TokenKind::Comma | TokenKind::Assign)
                && self.depth_of_generics(open, *idx) == 1
        };
        let end = match (name + 1..close).find(is_end) {
            Some(end) => self.tokens[end - 1].bytes.end,
            // `>>`の、2つ目の`>`で終わることもある
            None => self.tokens.get(close)?.bytes.end - 1,
        };
        Some((end..end, format!(" + {of_trait}")))
    }

    /// `open`から`idx`までの間で、閉じていない`<`と括弧の数
    fn depth_of_generics(&self, open: usize, idx: usize) -> isize {
        let depths = (open..idx).map(|idx| match self.kind(idx) {
            TokenKind::Lt | TokenKind::OpenDelim(_) => 1,
            TokenKind::Gt | TokenKind::CloseDelim(_) => -1,
            TokenKind::Shr => -2,
            _ => 0,
        });
        depths.sum()
    }

    /// `place`の値を調べる`match`に、分岐を加える
    pub(super) fn arms(&self, place: &Range<usize>, patterns: &[String]) -> Option<Vec<Change>> {
        let found = self.find(place)?;
        const OPEN: TokenKind = TokenKind::OpenDelim(Delimiter::Brace);
        let is_match = |idx: &usize| *self.kind(*idx) == TokenKind::Keyword(Keyword::Match);
        let keyword = (0..found.start).rev().find(is_match)?;
        let open = self.reader.find_from(keyword + 1, |kind| *kind == OPEN);
        if open < found.end {
            return None;
        }
        let close = self.reader.skip_group(open).checked_sub(1)?;
        if *self.kind(open) != OPEN || *self.kind(close) != TokenKind::CloseDelim(Delimiter::Brace)
        {
            return None;
        }
        let arms = patterns
            .iter()
            .map(|pattern| format!("{pattern} => {ARM_BODY},"));
        let last = self.tokens[close - 1].bytes.end;
        let needs_comma = match self.kind(close - 1) {
            TokenKind::OpenDelim(_) | TokenKind::Comma => false,
            TokenKind::CloseDelim(Delimiter::Brace) => {
                let open = previous_group(&self.reader, close, Delimiter::Brace)?;
                *self.kind_before(open) != TokenKind::FatArrow
            }
            _ => true,
        };
        let mut changes = vec![];
        if needs_comma {
            changes.push((last..last, ",".to_string()));
        }
        let close = self.tokens[close].bytes.start;
        let line = self.begin_of_line(close);
        let newline = self.newline();
        let indent = self.indent_of(self.tokens[keyword].bytes.start);
        if self.text[line..close].trim().is_empty() && line >= last {
            let arms = arms.map(|arm| format!("{indent}{INDENT}{arm}{newline}"));
            changes.push((line..line, arms.collect()));
        } else if self.text[self.tokens[open].bytes.start..close].contains('\n') {
            let arms = arms.map(|arm| format!("{newline}{indent}{INDENT}{arm}"));
            changes.push((close..close, arms.collect::<String>() + newline + indent));
        } else {
            let arms = arms.collect::<Vec<_>>().join(" ");
            let space = if self.text[..close].ends_with(' ') {
                ""
            } else {
                " "
            };
            changes.push((close..close, format!("{space}{arms} ")));
        }
        Some(changes)
    }
}
