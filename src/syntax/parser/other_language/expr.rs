//! 他の言語の演算子と式

use super::{replace, type_name};
use crate::error::{Fix, Help};
use crate::syntax::ast::Node;
use crate::syntax::builder::new_empty_node;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, LiteralKind, TokenKind};

/// `x ? a : b`の`:`を探す時に、先を調べるトークンの数の上限
const MAX_TERNARY: usize = 200;

impl<'a> Parser<'a> {
    /// 他の言語の演算子を報告する
    #[track_caller]
    fn report_operator(&self, len: usize, name: &str, help: impl Into<Help>) {
        let at = self.at(self.idx..self.idx + len);
        Self::report_other(at, &format!("there is no `{name}` operator"), help);
    }

    /// 値の後ろの、`x++`か`x--`。`x--1`は、`x - (-1)`と同じなので、エラーにしない
    pub(in crate::syntax::parser) fn eat_postfix_operator(&mut self) -> bool {
        if self.is_pair(&TokenKind::Plus, &TokenKind::Plus) {
            let fix = Fix::Replace(" += 1".to_string());
            self.report_operator(2, "++", Help::new("write `x += 1`", fix));
        } else if self.is_pair(&TokenKind::Minus, &TokenKind::Minus)
            && matches!(
                self.kind_at(self.idx + 2),
                TokenKind::Semi
                    | TokenKind::Comma
                    | TokenKind::CloseDelim(_)
                    | TokenKind::Eof
                    | TokenKind::Plus
                    | TokenKind::Slash
                    | TokenKind::Percent
                    | TokenKind::EqEq
                    | TokenKind::Ne
                    | TokenKind::Lt
                    | TokenKind::Le
                    | TokenKind::Gt
            )
        {
            let fix = Fix::Replace(" -= 1".to_string());
            self.report_operator(2, "--", Help::new("write `x -= 1`", fix));
        } else {
            return false;
        }
        self.idx += 2;
        true
    }

    /// 次にある、`x and y`、`x or y`、`x <> y`、`x in v`、`x is None`の、演算子から後ろ
    pub(in crate::syntax::parser) fn eat_other_binary(&mut self) -> bool {
        // ブロックの後ろの名前は、次の文の始まりになる
        let is_block_end =
            self.tokens[self.idx - 1].kind == TokenKind::CloseDelim(Delimiter::Brace);
        let next = self.kind_at(self.idx + 1);
        let len = match self.token_kind() {
            TokenKind::Identifier(word) if !is_block_end && *next != TokenKind::FatArrow => {
                match word.as_str() {
                    "and" => self.report_operator(1, word, replace("use `&&`")),
                    "or" => self.report_operator(1, word, replace("use `||`")),
                    "is" => {
                        self.report_operator(1, word, "use `matches!(x, pattern)`, or `==`");
                        self.skip_operand();
                        return true;
                    }
                    "not" if *next == TokenKind::Keyword(Keyword::In) => {
                        self.report_operator(2, "not in", "write `!v.contains(x)`");
                        self.bump();
                    }
                    _ => return false,
                }
                1
            }
            TokenKind::Keyword(Keyword::In) => {
                self.report_operator(1, "in", "write `v.contains(x)`");
                1
            }
            TokenKind::Lt if self.is_pair(&TokenKind::Lt, &TokenKind::Gt) => {
                self.report_operator(2, "<>", replace("use `!=`"));
                2
            }
            _ => return false,
        };
        self.idx += len;
        self.nested(|this| this.parse_binary_op(0));
        true
    }

    /// 式ではないかもしれない、演算子の右側を読み飛ばす
    fn skip_operand(&mut self) {
        while !matches!(
            self.token_kind(),
            TokenKind::OpenDelim(_)
                | TokenKind::CloseDelim(_)
                | TokenKind::Comma
                | TokenKind::Semi
                | TokenKind::AndAnd
                | TokenKind::OrOr
                | TokenKind::Eof
        ) {
            self.bump();
        }
    }

    /// `x!`の`!`。`name!`は既に読んでいる
    pub(in crate::syntax::parser) fn eat_null_forgiving(&mut self) -> bool {
        let is_value = matches!(
            self.kind_at(self.idx + 1),
            TokenKind::Dot
                | TokenKind::Semi
                | TokenKind::Comma
                | TokenKind::CloseDelim(_)
                | TokenKind::Not
        );
        if is_value {
            let help = "write `x.unwrap()`, or handle `None` with `match` or `?`";
            self.report_operator(1, "x!", help);
            while self.eat(TokenKind::Not) {}
        }
        is_value
    }

    /// `===`と`!==`の、最後の`=`。`==`と`!=`は、既に読んでいる
    pub(in crate::syntax::parser) fn eat_strict_equality(&mut self) {
        let operator = &self.tokens[self.idx - 1].kind;
        if !matches!(operator, TokenKind::EqEq | TokenKind::Ne)
            || !self.check(TokenKind::Assign)
            || !self.is_joined(self.idx - 1)
        {
            return;
        }
        Self::report_other(
            self.at(self.idx - 1..=self.idx),
            &format!("there is no `{operator}=` operator"),
            replace(&format!("use `{operator}`")),
        );
        self.bump();
    }

    /// 式の始まりの、`++x`、`+x`、`not x`の演算子
    pub(in crate::syntax::parser) fn eat_prefix_operator(&mut self) -> bool {
        let len = match self.token_kind() {
            TokenKind::Plus if self.is_pair(&TokenKind::Plus, &TokenKind::Plus) => {
                self.report_operator(2, "++", "write `x += 1`");
                2
            }
            TokenKind::Plus => {
                let fix = Fix::Replace(String::new());
                self.report_operator(1, "+x", Help::new("remove `+`", fix));
                1
            }
            TokenKind::Identifier(word) if word == "not" && self.is_operand(self.idx + 1) => {
                self.report_operator(1, "not", replace("use `!`"));
                1
            }
            _ => return false,
        };
        self.idx += len;
        true
    }

    /// `--x;`という文の始まりか
    pub(in crate::syntax::parser) fn is_prefix_decrement(&self) -> bool {
        self.is_pair(&TokenKind::Minus, &TokenKind::Minus)
    }

    /// `begin`から始まる`--x;`。`-(-x)`と同じなので、文としては意味がない
    pub(in crate::syntax::parser) fn report_prefix_decrement(&self, begin: usize) {
        Self::report_other(
            self.at(begin..begin + 2),
            "there is no `--` operator",
            "write `x -= 1`",
        );
    }

    /// 値の後ろの、`x ? a : b`か`x ?? y`の`?`から後ろ
    pub(in crate::syntax::parser) fn parse_other_question(&mut self) -> Option<Node<'a>> {
        if self.is_pair(&TokenKind::Question, &TokenKind::Question) && self.is_operand(self.idx + 2)
        {
            self.report_operator(2, "??", "write `x.unwrap_or(y)`");
            self.idx += 2;
            self.nested(|this| this.parse_binary_op(0));
            return Some(new_empty_node());
        }
        if !self.check(TokenKind::Question) || !self.is_ternary() {
            return None;
        }
        self.report_operator(1, "? :", "write `if x { a } else { b }`");
        self.bump();
        self.parse_expr();
        if self.eat(TokenKind::Colon) {
            self.parse_expr();
        }
        Some(new_empty_node())
    }

    /// 次の`?`が、`x ? a : b`の`?`か
    fn is_ternary(&self) -> bool {
        let mut depth = 0;
        for token in self.tokens[self.idx + 1..].iter().take(MAX_TERNARY) {
            match token.kind {
                TokenKind::Colon if depth == 0 => return true,
                TokenKind::OpenDelim(Delimiter::Brace)
                | TokenKind::CloseDelim(_)
                | TokenKind::Comma
                | TokenKind::Semi
                | TokenKind::Dot
                    if depth == 0 =>
                {
                    return false;
                }
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
        }
        false
    }

    /// `p->x`の`->`。`.`と同じように扱う
    pub(in crate::syntax::parser) fn eat_member_arrow(&mut self) -> bool {
        let is_arrow = self.check(TokenKind::RArrow)
            && matches!(self.kind_at(self.idx + 1), TokenKind::Identifier(_));
        if is_arrow {
            self.report_operator(1, "->", "use `.`");
            self.bump();
        }
        is_arrow
    }

    /// 変数の初期値か引数。他の言語のクロージャは、パターンの後ろの`=>`と区別できる、この場所だけで調べる
    pub(in crate::syntax::parser) fn parse_value(&mut self) -> Node<'a> {
        if self.eat_other_closure() {
            self.nested(Self::parse_value);
            return new_empty_node();
        }
        self.parse_expr()
    }

    /// `x => x + 1`か`(x, y) => x + y`
    fn eat_other_closure(&mut self) -> bool {
        let arrow = match self.token_kind() {
            TokenKind::Identifier(_) | TokenKind::Underscore => self.idx + 1,
            TokenKind::OpenDelim(Delimiter::Parenthesis) => {
                let is_param = |idx: &usize| {
                    matches!(
                        self.kind_at(*idx),
                        TokenKind::Identifier(_)
                            | TokenKind::Underscore
                            | TokenKind::Type(_)
                            | TokenKind::Comma
                            | TokenKind::Colon
                    )
                };
                let begin = self.idx + 1;
                let end = begin + (begin..self.tokens.len()).take_while(is_param).count();
                if *self.kind_at(end) != TokenKind::CloseDelim(Delimiter::Parenthesis) {
                    return false;
                }
                end + 1
            }
            _ => return false,
        };
        // `f(p->x)`は、クロージャではなく、フィールドを使う式とみなす
        let is_arrow = match self.kind_at(arrow) {
            TokenKind::FatArrow => true,
            TokenKind::RArrow => !self.is_joined(arrow - 1),
            _ => false,
        };
        if !is_arrow {
            return false;
        }
        let params = match &self.tokens[self.idx..arrow] {
            [name] => name.kind.to_string(),
            [_, name, _] => name.kind.to_string(),
            [_, _] => String::new(),
            _ => "x, y".to_string(),
        };
        Self::report_other(
            self.at(self.idx..=arrow),
            &format!("a closure is not written with `{}`", self.kind_at(arrow)),
            format!("write `|{params}| ..`"),
        );
        self.idx = arrow + 1;
        true
    }

    /// `(int) x`の、`x`の前まで。`(`は既に読んでいる
    pub(in crate::syntax::parser) fn eat_other_cast(&mut self) -> bool {
        let close = self.idx + 1;
        if *self.kind_at(close) != TokenKind::CloseDelim(Delimiter::Parenthesis) {
            return false;
        }
        let ty = match self.token_kind() {
            TokenKind::Type(ty) => ty.to_string(),
            TokenKind::Identifier(name)
                if type_name(name) != name && self.is_operand(close + 1) =>
            {
                type_name(name).to_string()
            }
            _ => return false,
        };
        Self::report_other(
            self.at(self.idx - 1..=close),
            "the type to convert a value to is written after the value",
            format!("write `x as {ty}`"),
        );
        self.idx = close + 1;
        true
    }

    /// `$"{x}"`か`f"{x}"`の、文字列の前まで
    pub(in crate::syntax::parser) fn eat_format_prefix(&mut self) -> bool {
        let is_prefix = match self.token_kind() {
            TokenKind::Identifier(name) => name == "f",
            TokenKind::Unknown(symbol) => symbol == "$",
            _ => false,
        };
        let is_format = is_prefix
            && self.is_joined(self.idx)
            && matches!(
                self.kind_at(self.idx + 1),
                TokenKind::Literal(LiteralKind::String(_))
            );
        if is_format {
            let message = format!("a string cannot be written with `{}`", self.token_kind());
            Self::report_other(
                self.here(),
                &message,
                "write `format!(\"{x}\")` to put values into a string",
            );
            self.bump();
        }
        is_format
    }
}
