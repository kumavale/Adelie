//! 式の書き換え

use super::{Change, Converter};
use crate::error::Errors;
use crate::lsp::declaration::previous_group;
use crate::source;
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, LiteralKind, TokenKind};
use std::cell::RefCell;
use std::ops::Range;
use std::rc::Rc;

impl Converter<'_> {
    pub(super) fn replace(
        &self,
        place: &Range<usize>,
        text: &str,
    ) -> Option<(String, Vec<Change>)> {
        let found = self.find(place)?;
        let mut old = place.clone();
        // `x++`は値になるが、`x += 1`は文としてだけ書ける
        if text.starts_with(' ') && text.ends_with("= 1") {
            let begin = self.begin_of_operand(self.begin_of_part(found.start)?)?;
            let is_end = |kind: &TokenKind| {
                matches!(
                    kind,
                    TokenKind::Semi | TokenKind::CloseDelim(Delimiter::Brace)
                )
            };
            let before = self.kind_before(begin);
            let is_begin = *before == TokenKind::OpenDelim(Delimiter::Brace) || is_end(before);
            if !is_begin || !is_end(self.kind(found.end)) {
                return None;
            }
        }
        if !text.is_empty() {
            return Some((
                self.title_of_change(&old, text),
                vec![(old, text.to_string())],
            ));
        }
        // 引数の名前は、`:`も取り除く
        let end = found.end + (*self.kind(found.end) == TokenKind::Colon) as usize;
        let next = self.tokens.get(end)?;
        let removed = self.text.get(old.start..self.tokens[end - 1].bytes.end)?;
        let title = format!("Remove `{removed}`");
        old.end = self.tokens[end - 1].bytes.end;
        // 間にコメントがある場合は、残す
        if self
            .text
            .get(old.end..next.bytes.start)?
            .trim_matches(' ')
            .is_empty()
        {
            old.end = next.bytes.start;
        }
        Some((title, vec![(old, String::new())]))
    }

    /// `place`にある式を、`template`の`x`の場所に入れたもの
    pub(super) fn rewrite(&self, place: &Range<usize>, template: &str) -> Option<Change> {
        let mut found = self.find(place)?;
        if *self.kind_before(found.start) == TokenKind::Keyword(Keyword::Let) {
            found = self.initializer(found.end)?;
        }
        let begin = self.begin_of_operand(found.start)?;
        let tokens = begin..found.end;
        // 仮引数などの宣言
        let colon = (self.reader).find_from(begin, |kind| *kind == TokenKind::Colon);
        if colon < tokens.end {
            return None;
        }
        // 式の途中までしか指していない場合
        if matches!(
            self.kind(tokens.end),
            TokenKind::Dot
                | TokenKind::Question
                | TokenKind::PathSep
                | TokenKind::OpenDelim(Delimiter::Parenthesis | Delimiter::Bracket)
        ) || *self.kind_before(begin) == TokenKind::PathSep
        {
            return None;
        }
        // 書式文字列の中の誤りは、文字列の場所で報告することがある
        const OPEN: TokenKind = TokenKind::OpenDelim(Delimiter::Parenthesis);
        if matches!(self.kind(begin), TokenKind::Literal(LiteralKind::String(_)))
            && *self.kind_before(begin) == OPEN
            && *self.kind_before(begin - 1) == TokenKind::Not
        {
            return None;
        }
        let text = self.text_of(&tokens)?;
        let bytes = self.tokens[begin].bytes.start..self.tokens[tokens.end - 1].bytes.end;
        let shorthand = match self.is_shorthand(&tokens) {
            true => format!("{text}: "),
            false => String::new(),
        };
        let is_number =
            |kind: &TokenKind| matches!(kind, TokenKind::Literal(LiteralKind::Integer(_)));
        if tokens.len() == 1
            && is_number(self.kind(begin))
            && matches!(template, "x as f32" | "x as f64")
            && text.chars().all(|c| c.is_ascii_digit())
        {
            return Some((bytes, format!("{text}.0")));
        }
        let (before, after) = split_template(template)?;
        if *self.kind(begin) == TokenKind::Not && after.starts_with(" !=") {
            return None;
        }
        // `Some(x)`の`x`には、どのような式でも書ける
        let is_enclosed = before.ends_with('(') && after.starts_with(')');
        let is_prefix = before.ends_with(['*', '&', '!']) && after.is_empty();
        let accepts_prefix = is_prefix || !after.starts_with('.');
        let value = if is_enclosed || self.is_operand(&tokens, accepts_prefix) {
            text.to_string()
        } else {
            format!("({text})")
        };
        let new = format!("{before}{value}{after}");
        // `x as i32 < y`は、型引数の始まりと区別できない。`x == 0`は、他の演算子の中に書けない
        let is_operator = after.starts_with(' ');
        let new = match is_operator && !self.ends_at(&tokens) {
            true => format!("({new})"),
            false => new,
        };
        Some((bytes, format!("{shorthand}{new}")))
    }

    /// `let a: i32 = x;`の`x`。`begin`は、`=`の位置
    fn initializer(&self, begin: usize) -> Option<Range<usize>> {
        let is_end =
            |kind: &TokenKind| matches!(kind, TokenKind::Semi | TokenKind::Keyword(Keyword::Else));
        let end = self.reader.find_from(begin, is_end);
        let is_value = *self.kind(begin) == TokenKind::Assign && *self.kind(end) == TokenKind::Semi;
        (is_value && begin + 1 < end).then_some(begin + 1..end)
    }

    /// `idx`から始まる`.name(..)`や`[0]`などの前にある、値の始まりの位置。`idx`が値の始まりの場合は、そのまま返す
    fn begin_of_operand(&self, idx: usize) -> Option<usize> {
        let mut begin = idx;
        let is_part = match self.kind(begin) {
            TokenKind::Dot | TokenKind::Question => true,
            TokenKind::OpenDelim(Delimiter::Parenthesis | Delimiter::Bracket) => {
                is_value_end(self.kind_before(begin))
            }
            _ => false,
        };
        if is_part {
            begin = self.begin_of_part(begin)?;
        }
        while matches!(self.kind_before(begin), TokenKind::Dot | TokenKind::PathSep) {
            begin = self.begin_of_part(begin - 1)?;
        }
        Some(begin)
    }

    /// `end`で終わる、`name`か`name(..)`か`(..)`などの始まりの位置
    fn begin_of_part(&self, end: usize) -> Option<usize> {
        let mut begin = end;
        loop {
            let last = begin.checked_sub(1)?;
            begin = match self.kind(last) {
                TokenKind::CloseDelim(Delimiter::Brace) => return None,
                TokenKind::CloseDelim(delimiter) => {
                    let open = previous_group(&self.reader, begin, *delimiter)?;
                    match is_value_end(self.kind_before(open)) {
                        true => open,
                        false => return Some(open),
                    }
                }
                TokenKind::Question | TokenKind::Not => last,
                TokenKind::Identifier(_)
                | TokenKind::Type(_)
                | TokenKind::Literal(_)
                | TokenKind::Keyword(
                    Keyword::SelfLower | Keyword::SelfUpper | Keyword::Super | Keyword::Crate,
                ) => {
                    return Some(last);
                }
                _ => return None,
            };
        }
    }

    /// `tokens`が、`a.b(c)[d]?`のように、前後に演算子を書いても括弧がいらない式か。
    /// `accepts_prefix`の場合は、前に`-`や`&`があってもよい
    fn is_operand(&self, tokens: &Range<usize>, accepts_prefix: bool) -> bool {
        let mut idx = tokens.start;
        while accepts_prefix
            && matches!(
                self.kind(idx),
                TokenKind::Minus | TokenKind::Not | TokenKind::Star | TokenKind::And
            )
        {
            idx += 1;
        }
        let is_keyword = |kind: &TokenKind| {
            matches!(kind, TokenKind::Keyword(word) if !matches!(
                word,
                Keyword::SelfLower | Keyword::SelfUpper | Keyword::Super | Keyword::Crate | Keyword::True | Keyword::False
            ))
        };
        let mut is_after_value = false;
        while idx < tokens.end {
            let kind = self.kind(idx);
            let is_part = match kind {
                TokenKind::Dot | TokenKind::PathSep | TokenKind::Question | TokenKind::Not => {
                    is_after_value
                }
                // `x -1`や`a b`のような、値が続くものはない
                TokenKind::OpenDelim(Delimiter::Brace) => false,
                TokenKind::OpenDelim(_)
                | TokenKind::Identifier(_)
                | TokenKind::Type(_)
                | TokenKind::Literal(_) => true,
                kind => matches!(kind, TokenKind::Keyword(_)) && !is_keyword(kind),
            };
            if !is_part {
                return false;
            }
            is_after_value = true;
            idx = self.reader.skip_group(idx);
        }
        idx == tokens.end
    }

    /// `tokens`の前後に、演算子がないか
    fn ends_at(&self, tokens: &Range<usize>) -> bool {
        let is_end = |kind: &TokenKind| {
            matches!(
                kind,
                TokenKind::Semi
                    | TokenKind::Comma
                    | TokenKind::OpenDelim(_)
                    | TokenKind::CloseDelim(_)
                    | TokenKind::Assign
                    | TokenKind::FatArrow
                    | TokenKind::Colon
                    | TokenKind::Eof
                    | TokenKind::Keyword(_)
            )
        };
        is_end(self.kind_before(tokens.start)) && is_end(self.kind(tokens.end))
    }

    /// `Point { x }`の`x`か
    fn is_shorthand(&self, tokens: &Range<usize>) -> bool {
        if tokens.len() != 1 || !matches!(self.kind(tokens.start), TokenKind::Identifier(_)) {
            return false;
        }
        const OPEN: TokenKind = TokenKind::OpenDelim(Delimiter::Brace);
        const CLOSE: TokenKind = TokenKind::CloseDelim(Delimiter::Brace);
        let (before, after) = (self.kind_before(tokens.start), self.kind(tokens.end));
        if ![OPEN, TokenKind::Comma].contains(before) || ![CLOSE, TokenKind::Comma].contains(after)
        {
            return false;
        }
        let Some(open) = self
            .enclosing_open(tokens.start)
            .filter(|open| *self.kind(*open) == OPEN)
        else {
            return false;
        };
        if [before, after].contains(&&TokenKind::Comma) {
            return true;
        }
        // `if x { y }`や`fn f() -> T { y }`の`{ y }`は、ブロックになる
        if !matches!(
            self.kind_before(open),
            TokenKind::Identifier(_)
                | TokenKind::Gt
                | TokenKind::Type(_)
                | TokenKind::Keyword(Keyword::SelfUpper)
        ) {
            return false;
        }
        let mut idx = open;
        while let Some(last) = idx.checked_sub(1) {
            idx = match self.kind(last) {
                TokenKind::CloseDelim(
                    delimiter @ (Delimiter::Parenthesis | Delimiter::Bracket),
                ) => match previous_group(&self.reader, idx, *delimiter) {
                    Some(open) => open,
                    None => return false,
                },
                TokenKind::OpenDelim(_)
                | TokenKind::CloseDelim(_)
                | TokenKind::Semi
                | TokenKind::Comma
                | TokenKind::FatArrow => return true,
                TokenKind::Keyword(
                    Keyword::If
                    | Keyword::While
                    | Keyword::Match
                    | Keyword::For
                    | Keyword::In
                    | Keyword::Fn
                    | Keyword::Impl
                    | Keyword::Trait
                    | Keyword::Loop
                    | Keyword::Else,
                )
                | TokenKind::RArrow => return false,
                _ => last,
            };
        }
        true
    }
}

/// 後ろに`(..)`や`[..]`を書けるものの、最後のトークンか
fn is_value_end(kind: &TokenKind) -> bool {
    matches!(
        kind,
        TokenKind::Identifier(_)
            | TokenKind::Literal(_)
            | TokenKind::Keyword(Keyword::SelfLower)
            | TokenKind::CloseDelim(_)
            | TokenKind::Question
            | TokenKind::Not
            | TokenKind::Gt
    )
}

/// `x as i32`などの、`x`の前と後ろ
fn split_template(template: &str) -> Option<(&str, &str)> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let source = source::tokenize(String::new(), template.to_string(), &errors);
    let mut names = source.tokens.iter();
    let name =
        names.find(|token| matches!(&token.kind, TokenKind::Identifier(name) if name == "x"))?;
    Some((&template[..name.bytes.start], &template[name.bytes.end..]))
}
