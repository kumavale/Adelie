//! 他の言語の構文を書いた場合の、Adelieでの書き方の案内。
//!
//! 1つの間違いから、いくつもの構文エラーにならないように、まとめて読み飛ばす。
//! 正しいプログラムで使える書き方は、エラーにしない

mod expr;
mod item;
mod statement;

use crate::error::{Code, Fix, Help, Location, report_error};
use crate::program::resolve::suggest::other_type;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, TokenKind};

/// `matching_close`などで、先を調べるトークンの数の上限。調べる範囲が重なっても、時間がかからないようにする
const MAX_LOOKAHEAD: usize = 1000;

/// `name`が他の言語の型の名前なら、Adelieでの名前
fn type_name(name: &str) -> &str {
    other_type(name).unwrap_or(name)
}

/// `help`の中の最初のコードに置き換えると、そのまま直る場合
fn replace(help: &str) -> Help {
    let code = help.split('`').nth(1).unwrap_or_default().to_string();
    Help::new(help, Fix::Replace(code))
}

impl<'a> Parser<'a> {
    /// 他の言語の構文を報告する。`help`は、Adelieでの書き方
    #[track_caller]
    fn report_other(at: Location, message: &str, help: impl Into<Help>) {
        report_error(at, Code::OtherLanguageSyntax, message);
        at.suggest(help);
    }

    fn kind_at(&self, idx: usize) -> &'a TokenKind {
        self.tokens.get(idx).map_or(&TokenKind::Eof, |t| &t.kind)
    }

    /// `idx`番目のトークンと、その次のトークンの間に、空白がないか
    pub(in crate::syntax::parser) fn is_joined(&self, idx: usize) -> bool {
        match self.tokens.get(idx..idx + 2) {
            Some([left, right]) => left.line == right.line && left.cur.end == right.cur.start,
            _ => false,
        }
    }

    /// 次の2つのトークンが、空白を挟まない`[first, second]`か
    fn is_pair(&self, first: &TokenKind, second: &TokenKind) -> bool {
        self.token_kind() == first
            && self.kind_at(self.idx + 1) == second
            && self.is_joined(self.idx)
    }

    /// `idx`番目のトークンが、必ず新しい式の始まりになるものか。式の後ろにあると、構文エラーになる
    fn is_operand(&self, idx: usize) -> bool {
        matches!(
            self.kind_at(idx),
            TokenKind::Identifier(_)
                | TokenKind::Literal(_)
                | TokenKind::Type(_)
                | TokenKind::Keyword(
                    Keyword::True
                        | Keyword::False
                        | Keyword::SelfLower
                        | Keyword::SelfUpper
                        | Keyword::Crate
                        | Keyword::Super
                )
        )
    }

    /// `open`番目の開き括弧に対応する、閉じ括弧の位置
    fn matching_close(&self, open: usize) -> Option<usize> {
        let mut depth = 0;
        for (i, token) in (self.tokens.iter().enumerate())
            .skip(open)
            .take(MAX_LOOKAHEAD)
        {
            match token.kind {
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) if depth <= 1 => return Some(i),
                TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
        }
        None
    }

    /// `idx`番目のトークンが、`(..) {`の始まりか
    fn is_parenthesized_head(&self, idx: usize) -> bool {
        *self.kind_at(idx) == TokenKind::OpenDelim(Delimiter::Parenthesis)
            && self.matching_close(idx).is_some_and(|close| {
                *self.kind_at(close + 1) == TokenKind::OpenDelim(Delimiter::Brace)
            })
    }

    /// `idx`番目のトークンが、`switch (x) {`のような、文の`(..) {`の始まりか。
    /// `Button(owner) { Text: "OK" }`のような、フィールドのある値は含まない
    fn is_statement_head(&self, idx: usize) -> bool {
        let close = self.matching_close(idx).unwrap_or(idx);
        self.is_parenthesized_head(idx)
            && !matches!(
                [2, 3].map(|i| self.kind_at(close + i)),
                [TokenKind::DotDot, _]
                    | [
                        TokenKind::Identifier(_),
                        TokenKind::Colon | TokenKind::Comma
                    ]
            )
    }
}
