//! 他の言語の項目と、その中のフィールドや関数

use super::{replace, type_name};
use crate::error::{Fix, Help, expected, expected_comma_or};
use crate::program::names::Context;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, TokenKind};

/// 関数の外に書いた変数の直し方
const GLOBAL_VARIABLE: &str =
    "use `const` for a constant, or pass the value to the functions that need it";

/// 関数の外に書いた文の直し方
const TOP_LEVEL_STATEMENT: &str = "write the statements in a function: `fn main() { .. }`";

/// 項目の始まりに書く、他の言語の単語と、その目的と、代わりの書き方
const ITEM_WORDS: [(&[&str], &str, &str); 5] = [
    (
        &["def", "func", "function", "fun", "sub"],
        "declare a function",
        "write `fn`",
    ),
    (
        &["interface", "protocol"],
        "declare a trait",
        "write `trait`",
    ),
    (&["record"], "declare a type", "write `struct`"),
    (
        &["import", "using", "require"],
        "import a name",
        "write `use`",
    ),
    (
        &["namespace", "package", "module"],
        "declare a module",
        "write `mod name { .. }`",
    ),
];

/// 項目や関数やフィールドの前に付ける、他の言語の単語と、直し方
const MODIFIERS: [(&[&str], &str); 5] = [
    (&["public", "export"], "write `pub`"),
    (&["internal"], "write `pub(crate)`"),
    (
        &["private", "protected"],
        "remove it, because an item without `pub` is private",
    ),
    (
        &["static"],
        "remove it, because a function without `self` does not need a value",
    ),
    (
        &[
            "final", "override", "abstract", "virtual", "readonly", "inline",
        ],
        "remove it",
    ),
];

impl Parser<'_> {
    /// `function f() { }`や`import a;`
    pub(super) fn eat_other_item(&mut self) -> bool {
        if !self.report_other_item() {
            return false;
        }
        while !matches!(
            self.token_kind(),
            TokenKind::Semi
                | TokenKind::OpenDelim(Delimiter::Brace)
                | TokenKind::CloseDelim(Delimiter::Brace)
                | TokenKind::Eof
        ) {
            self.bump();
        }
        if self.eat(TokenKind::OpenDelim(Delimiter::Brace)) {
            self.close_delimiter(Delimiter::Brace);
        } else {
            self.eat(TokenKind::Semi);
        }
        true
    }

    /// `public fn f()`の`public`のような、項目やフィールドの前の単語
    pub(in crate::syntax::parser) fn eat_other_modifier(&mut self) -> bool {
        let TokenKind::Identifier(word) = self.token_kind() else {
            return false;
        };
        let mut modifiers = MODIFIERS.iter();
        let Some((_, help)) = modifiers.find(|(words, _)| words.contains(&word.as_str())) else {
            return false;
        };
        let is_item = matches!(
            self.kind_at(self.idx + 1),
            TokenKind::Keyword(
                Keyword::Class
                    | Keyword::Enum
                    | Keyword::Fn
                    | Keyword::Mod
                    | Keyword::Struct
                    | Keyword::Trait
                    | Keyword::Use
            )
        );
        if !is_item && !self.is_operand(self.idx + 1) {
            return false;
        }
        // `static X: i32 = 1;`
        if word == "static" && !is_item {
            self.report_static_variable();
        } else {
            let help = match help.starts_with("remove") {
                true => Help::new(*help, Fix::Replace(String::new())),
                false => replace(help),
            };
            Self::report_other(self.here(), &format!("there is no `{word}` modifier"), help);
        }
        self.bump();
        true
    }

    pub(super) fn report_static_variable(&self) {
        Self::report_other(
            self.here(),
            "there is no `static` variable",
            GLOBAL_VARIABLE,
        );
    }

    /// `impl`か`trait`の中に書いた、他の言語の書き方
    pub(in crate::syntax::parser) fn eat_other_member(&mut self) -> bool {
        self.eat_hash_comment() || self.eat_other_modifier() || self.eat_other_item()
    }

    /// 項目ではないものを報告する。読み飛ばさない
    pub(in crate::syntax::parser) fn report_not_item(&mut self) {
        self.note_context(self.idx, |_| Context::Item { is_member: false });
        if self.report_other_item() || self.eat_other_modifier() {
            return;
        }
        expected(self.here(), "an item");
        let next = self.kind_at(self.idx + 1);
        match self.token_kind() {
            TokenKind::Keyword(Keyword::Let) => self.here().help(GLOBAL_VARIABLE),
            TokenKind::Identifier(name) if name == "var" && self.is_operand(self.idx + 1) => {
                self.here().help(GLOBAL_VARIABLE);
            }
            TokenKind::Keyword(
                Keyword::For | Keyword::If | Keyword::Loop | Keyword::Match | Keyword::While,
            ) => {
                self.here().help(TOP_LEVEL_STATEMENT);
            }
            TokenKind::Identifier(name) if name == "macro_rules" => {
                self.here()
                    .help("a macro cannot be declared, so write a function");
            }
            TokenKind::Identifier(_)
                if matches!(
                    next,
                    TokenKind::Not | TokenKind::Dot | TokenKind::OpenDelim(Delimiter::Parenthesis)
                ) =>
            {
                self.here().help(TOP_LEVEL_STATEMENT);
            }
            _ => (),
        }
    }

    /// 次にある、他の言語の項目を報告する。読み飛ばさない
    fn report_other_item(&self) -> bool {
        // `int f(int x) { }`
        if let (TokenKind::Identifier(_) | TokenKind::Type(_), TokenKind::Identifier(name)) =
            (self.token_kind(), self.kind_at(self.idx + 1))
            && self.is_parenthesized_head(self.idx + 2)
        {
            let ty = self.token_kind().to_string();
            let is_word = |(words, ..): &(&[&str], _, _)| words.contains(&ty.as_str());
            if !ITEM_WORDS.iter().any(is_word) {
                let rettype = match type_name(&ty) {
                    "()" => String::new(),
                    ty => format!("-> {ty} "),
                };
                Self::report_other(
                    self.here(),
                    "a function is declared with `fn`, and its return type is written after the parameters",
                    format!("write `fn {name}(..) {rettype}{{ .. }}`"),
                );
                return true;
            }
        }
        let TokenKind::Identifier(word) = self.token_kind() else {
            return false;
        };
        let mut words = ITEM_WORDS.iter();
        let Some((_, purpose, help)) = words.find(|(words, ..)| words.contains(&word.as_str()))
        else {
            return false;
        };
        let has_name = self.is_operand(self.idx + 1);
        if has_name {
            let message = format!("`{word}` is not used to {purpose}");
            let help = match help.contains("..") {
                true => help.into(),
                false => replace(help),
            };
            Self::report_other(self.here(), &message, help);
        }
        has_name
    }

    /// `# comment`か`#include`を報告して、その行の終わりまで読み飛ばす
    pub(in crate::syntax::parser) fn eat_hash_comment(&mut self) -> bool {
        let next = self.kind_at(self.idx + 1);
        if !self.check(TokenKind::Pound)
            || matches!(
                next,
                TokenKind::OpenDelim(Delimiter::Bracket) | TokenKind::Not | TokenKind::Pound
            )
        {
            return false;
        }
        Self::report_other(
            self.here(),
            "`#` is not used to write a comment",
            replace("write `//` before a comment"),
        );
        let line = self.tokens[self.idx].line;
        while !self.is_eof() && self.tokens[self.idx].line == line {
            self.bump();
        }
        true
    }

    /// 構造体`owner`のフィールドの場所に書いた、他の言語の書き方
    pub(in crate::syntax::parser) fn eat_other_field(&mut self, owner: &str) -> bool {
        if self.report_type_before_name("a field") {
            self.idx += 2;
            if !self.eat(TokenKind::Semi) {
                self.eat(TokenKind::Comma);
            }
            return true;
        }
        if self.check(TokenKind::Keyword(Keyword::Fn)) {
            let help = format!("write it in `impl {owner} {{ .. }}`");
            Self::report_other(
                self.here(),
                "a function cannot be written in a struct",
                &help,
            );
            self.skip_item();
            self.eat(TokenKind::Comma);
            return true;
        }
        self.eat_hash_comment() || self.eat_other_modifier()
    }

    /// フィールドの型の後ろの`= 値`
    pub(in crate::syntax::parser) fn reject_field_value(&mut self) {
        if self.check(TokenKind::Assign) {
            Self::report_other(
                self.here(),
                "a field cannot have a default value",
                "write a function that creates the value: `fn new() -> Self { .. }`",
            );
            self.skip_until(self.idx, |kind| {
                matches!(kind, TokenKind::Comma | TokenKind::Semi)
            });
        }
    }

    /// フィールドなどの後ろの`,`。`;`で区切った場合は、最初のものだけを報告する
    pub(in crate::syntax::parser) fn expect_field_separator(&mut self, has_semi: &mut bool) {
        let close = TokenKind::CloseDelim(Delimiter::Brace);
        if self.eat(TokenKind::Comma) || self.check(close.clone()) {
            return;
        }
        let is_semi = self.check(TokenKind::Semi);
        if !is_semi || !*has_semi {
            expected_comma_or(self.here(), close);
        }
        if is_semi && !*has_semi {
            self.here().help("separate them with `,`");
        }
        *has_semi |= is_semi;
        self.eat(TokenKind::Semi);
    }

    /// `impl P : A { }`の、`{`の前まで
    pub(in crate::syntax::parser) fn eat_other_bases(&mut self) {
        if self.check(TokenKind::Colon) {
            Self::report_other(
                self.here(),
                "a trait is not implemented with `:`",
                "write `impl Trait for Type { .. }`",
            );
            self.skip_to_block();
        }
    }

    /// `fn f(): i32 {`か`fn f() i32 {`の、戻り値の型の前まで
    pub(in crate::syntax::parser) fn eat_other_return_arrow(&mut self) -> bool {
        let len = match self.token_kind() {
            TokenKind::Colon => 1,
            TokenKind::Type(_) | TokenKind::Identifier(_) => 0,
            _ => return false,
        };
        // `where`は予約語なので、型とは区別できる
        Self::report_other(
            self.here(),
            "the return type of a function is written after `->`",
            "write `->` before the return type",
        );
        if len == 1 {
            self.here().fix(Fix::Replace(" ->".to_string()));
        }
        self.idx += len;
        true
    }

    /// `fn f() -> i32 = 1;`か`fn f() -> i32 => 1;`の、本体を報告して、読み飛ばす
    pub(in crate::syntax::parser) fn eat_other_fn_body(&mut self) -> bool {
        if !matches!(self.token_kind(), TokenKind::Assign | TokenKind::FatArrow) {
            return false;
        }
        let message = format!(
            "the body of a function is not written after `{}`",
            self.token_kind()
        );
        Self::report_other(self.here(), &message, "write the body in `{ }`");
        self.skip_statement();
        true
    }
}
