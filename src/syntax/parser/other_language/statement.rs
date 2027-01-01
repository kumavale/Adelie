//! 他の言語の文

use super::{replace, type_name};
use crate::error::expected_token;
use crate::program::resolve::suggest::other_type;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, TokenKind};

/// 文の始まりに書く、他の言語の単語と、代わりの書き方
const STATEMENT_WORDS: [(&[&str], &str); 7] = [
    (&["foreach"], "use `for`: `for x in items { .. }`"),
    (
        &["switch"],
        "use `match`: `match x { 1 => { .. } _ => { .. } }`",
    ),
    (
        &["try"],
        "a function that can fail returns a `Result`, so handle it with `match` or `?`",
    ),
    (
        &["throw", "raise"],
        "return `Err(..)` from the function to report a failure",
    ),
    (
        &["do"],
        "use `loop`, and write `if !condition { break; }` at the end of it",
    ),
    (&["until"], "use `while` with the opposite condition"),
    (&["unless"], "use `if` with the opposite condition"),
];

impl Parser<'_> {
    /// 次にある他の言語の文を報告して、読み飛ばす
    pub(in crate::syntax::parser) fn eat_other_stmt(&mut self) -> bool {
        self.eat_other_word()
            || self.eat_other_item()
            || self.eat_other_declaration()
            || self.eat_other_modifier()
    }

    /// `foreach (x in xs) { }`や`throw e;`
    fn eat_other_word(&mut self) -> bool {
        let TokenKind::Identifier(word) = self.token_kind() else {
            return false;
        };
        let mut words = STATEMENT_WORDS.iter();
        let Some((_, help)) = words.find(|(words, _)| words.contains(&word.as_str())) else {
            return false;
        };
        let next = self.idx + 1;
        let has_block = matches!(word.as_str(), "try" | "do")
            && *self.kind_at(next) == TokenKind::OpenDelim(Delimiter::Brace)
            && !self.is_struct_body(next);
        if !has_block && !self.is_operand(next) && !self.is_statement_head(next) {
            return false;
        }
        Self::report_other(self.here(), &format!("there is no `{word}`"), help);
        if !matches!(word.as_str(), "throw" | "raise") {
            self.skip_body();
        }
        match word.as_str() {
            "try" => {
                while matches!(self.token_kind(), TokenKind::Identifier(word)
                    if matches!(word.as_str(), "catch" | "except" | "finally"))
                {
                    self.skip_body();
                }
            }
            "do" if !self.check(TokenKind::Keyword(Keyword::While)) => (),
            "do" | "throw" | "raise" => self.skip_statement(),
            _ => (),
        }
        true
    }

    /// `int x = 3;`、`auto x = 3;`、`x: i32 = 3;`、`x := 3;`
    fn eat_other_declaration(&mut self) -> bool {
        let [first, second, third] = [0, 1, 2].map(|i| self.kind_at(self.idx + i));
        let (message, name, ty) = match (first, second, third) {
            (
                TokenKind::Identifier(_) | TokenKind::Type(_),
                TokenKind::Identifier(name),
                TokenKind::Assign | TokenKind::Semi | TokenKind::Colon,
            ) => {
                let word = first.to_string();
                if word == "static" {
                    self.report_static_variable();
                    self.skip_statement();
                    return true;
                }
                let is_type = !matches!(word.as_str(), "auto" | "final" | "val" | "local" | "my")
                    && *third != TokenKind::Colon;
                let message = format!("`{word}` is not used to declare a variable");
                (message, name, is_type.then_some(word))
            }
            (
                TokenKind::Identifier(name),
                TokenKind::Colon,
                TokenKind::Keyword(Keyword::For | Keyword::Loop | Keyword::While),
            ) => {
                Self::report_other(
                    self.here(),
                    "the name of a loop starts with `'`",
                    format!("write `'{name}: ..`"),
                );
                // ループは、そのまま解析する
                self.idx += 2;
                return true;
            }
            (TokenKind::Identifier(name), TokenKind::Colon, TokenKind::Assign) => {
                let message = "`:=` is not used to declare a variable";
                (message.to_string(), name, None)
            }
            (
                TokenKind::Identifier(name),
                TokenKind::Colon,
                TokenKind::Identifier(_) | TokenKind::Type(_),
            ) => {
                let message = "`let` is missing before the name of the variable";
                (message.to_string(), name, None)
            }
            _ => return false,
        };
        let ty = ty.map_or(String::new(), |ty| format!(": {}", type_name(&ty)));
        let help = format!(
            "write `let {name}{ty} = ..`, or `let mut {name}{ty} = ..` if the value changes"
        );
        Self::report_other(self.here(), &message, &help);
        self.skip_statement();
        true
    }

    /// 文の終わりまで読み飛ばす
    pub(super) fn skip_statement(&mut self) {
        self.skip_until(self.idx, |kind| *kind == TokenKind::Semi);
        self.eat(TokenKind::Semi);
    }

    /// `if`のブロックの後ろの、`elif`や`elseif`
    pub(in crate::syntax::parser) fn eat_else_if_word(&mut self) -> bool {
        let TokenKind::Identifier(word) = self.token_kind() else {
            return false;
        };
        let next = self.idx + 1;
        if !matches!(word.as_str(), "elif" | "elseif" | "elsif")
            || !self.is_operand(next) && !self.is_parenthesized_head(next)
        {
            return false;
        }
        Self::report_other(
            self.here(),
            &format!("there is no `{word}`"),
            replace("write `else if`"),
        );
        self.bump();
        true
    }

    /// `for (let i = 0; i < 3; i++) { }`か`for (x in xs) { }`を報告して、読み飛ばす。`for`は既に読んでいる
    pub(in crate::syntax::parser) fn eat_other_for(&mut self) -> bool {
        if !self.is_parenthesized_head(self.idx) {
            return false;
        }
        let end = self.matching_close(self.idx).unwrap_or(self.idx);
        let has = |kind| {
            self.tokens[self.idx..end]
                .iter()
                .any(|token| token.kind == kind)
        };
        let (message, help) = if has(TokenKind::Semi) {
            (
                "there is no `for` with a condition",
                "write `for i in 0..<n { .. }`, or use `while`",
            )
        } else {
            (
                "the values after `for` are not written in parentheses",
                "write `for x in items { .. }`",
            )
        };
        Self::report_other(self.here(), message, help);
        self.idx = end + 1;
        self.skip_body();
        true
    }

    /// `for x of xs`や`for x : xs`の、`in`がないことを報告する
    pub(in crate::syntax::parser) fn expect_binding_separator(&self, separator: TokenKind) {
        let is_other = match self.token_kind() {
            TokenKind::Colon => true,
            TokenKind::Identifier(word) => word == "of",
            _ => false,
        };
        let is_for = separator == TokenKind::Keyword(Keyword::In);
        expected_token(self.here(), separator);
        if is_for && is_other {
            self.here().help("write `for x in items { .. }`");
        }
    }

    /// `int x`のように、名前の前に書いた型を報告する。`what`は、名前を付けるもの
    pub(in crate::syntax::parser) fn report_type_before_name(&self, what: &str) -> bool {
        let TokenKind::Identifier(name) = self.kind_at(self.idx + 1) else {
            return false;
        };
        let ty = self.token_kind().to_string();
        // `x Point`のように、`:`がないだけの場合もある
        let is_type = match self.token_kind() {
            TokenKind::Type(_) => true,
            TokenKind::Identifier(ty) => {
                other_type(ty).is_some() || ty.starts_with(char::is_uppercase)
            }
            _ => false,
        };
        if !is_type {
            return false;
        }
        let message = format!("the type of {what} is written after its name");
        let help = format!("write `{name}: {}`", type_name(&ty));
        Self::report_other(self.here(), &message, &help);
        true
    }

    /// `let x, y = 1, 2;`か`a, b = b, a;`の`,`から、文の終わりまで
    pub(in crate::syntax::parser) fn eat_other_tuple(&mut self, help: &str) -> bool {
        let is_comma = self.check(TokenKind::Comma);
        if is_comma {
            expected_token(self.here(), TokenKind::Semi);
            self.here().help(help);
            self.skip_statement();
        }
        is_comma
    }
}
