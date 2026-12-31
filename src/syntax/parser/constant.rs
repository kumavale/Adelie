//! 定数
//!
//! ```text
//! ConstantItem :
//!     `const` IDENTIFIER `:` Type `=` Expression `;`
//! ArrayLength :
//!     Expression
//! ```

use crate::error::{Code, Location, expected_token, report_error};
use crate::program::class::ImplKind;
use crate::program::function::Function;
use crate::program::types::{ArrayLen, MAX_ARRAY_LEN, Numeric, RRType, Type};
use crate::syntax::builder::new_block_node;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, LiteralKind, Token, TokenKind};
use std::rc::Rc;

/// 定数の名前に使えるか。パターンでは、小文字で始まる名前は変数になるので、定数の名前には使えない
fn is_constant_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_uppercase()) && !name.contains(char::is_lowercase)
}

/// `maxSize`を`MAX_SIZE`にする
fn to_constant_name(name: &str) -> String {
    let mut result = String::new();
    let mut is_lower = false;
    for c in name.chars() {
        if is_lower && c.is_uppercase() {
            result.push('_');
        }
        is_lower = c.is_lowercase();
        result.extend(c.to_uppercase());
    }
    result
}

impl<'a> Parser<'a> {
    /// `idx`に、定数の宣言があるか。`const`は予約語ではない
    pub(super) fn is_const(&self, idx: usize) -> bool {
        matches!(&self.tokens[idx].kind, TokenKind::Identifier(name) if name == "const")
            && matches!(
                self.tokens[idx + 1].kind,
                TokenKind::Identifier(_) | TokenKind::Underscore | TokenKind::Keyword(Keyword::Fn)
            )
    }

    /// 次に定数の宣言があれば、`const`を読んで`true`を返す
    pub(super) fn eat_const(&mut self) -> bool {
        if !self.is_const(self.idx) {
            return false;
        }
        self.bump();
        if self.check(TokenKind::Keyword(Keyword::Fn)) {
            report_error(
                self.prev(),
                Code::OtherLanguageSyntax,
                "`const fn` is not supported",
            );
            self.prev()
                .help("remove `const`: a constant cannot call functions");
            return false;
        }
        true
    }

    /// `const MAX: i32 = 100;`の、`const`より後ろ
    pub(super) fn parse_item_const(&mut self) -> Function<'a> {
        let begin = self.idx;
        let name = self.expect_ident();
        let token = &self.tokens[begin..=begin];
        if !name.is_empty() && !is_constant_name(&name) {
            let at = Location::new(&self.errors, token);
            report_error(
                at,
                Code::InvalidConstantName,
                &format!("the name of the constant `{name}` must be in uppercase"),
            );
            let upper = to_constant_name(&name);
            if is_constant_name(&upper) {
                at.help(&format!("rename it to `{upper}`"));
            }
        }
        let ty = if self.eat(TokenKind::Colon) {
            self.isolated(Self::any_type)
        } else {
            report_error(
                self.here(),
                Code::UnexpectedToken,
                "the type of the constant is missing",
            );
            self.here()
                .help("write the type after the name: `const MAX: i32 = 100;`");
            None
        };
        let ty = ty.unwrap_or_else(|| RRType::new(Type::Unknown));
        if !self.eat(TokenKind::Assign) {
            expected_token(self.here(), TokenKind::Assign);
            self.skip_until(self.idx, |kind| *kind == TokenKind::Semi);
            self.eat(TokenKind::Semi);
            return Function::new(&name, self.current_mod.clone(), false);
        }
        let err_count = self.errors.borrow().err_count();
        let func = self.parse_constant(&name, ty, token);
        if !self.eat(TokenKind::Semi) && self.errors.borrow().err_count() == err_count {
            expected_token(self.here(), TokenKind::Semi);
            self.skip_until(self.idx, |kind| *kind == TokenKind::Semi);
            self.eat(TokenKind::Semi);
        }
        func
    }

    /// `impl`の中の定数の、`const`より後ろ
    pub(super) fn parse_assoc_const(&mut self) -> Function<'a> {
        let kind = self.current_impl.as_ref().unwrap().kind;
        let message = if kind != ImplKind::Inherent {
            Some("constants are not supported in traits yet")
        } else if self.is_foreign {
            Some("a constant cannot be declared in an extern block")
        } else if !self.type_params.is_empty() {
            Some("constants are not supported in the `impl` of a type with generic parameters yet")
        } else {
            None
        };
        if let Some(message) = message {
            report_error(self.prev(), Code::NotSupportedYet, message);
            self.prev().help("declare it outside");
        }
        self.parse_item_const()
    }

    /// 定数の値になる式。`name`と`token`は、エラーに表示する名前と場所
    pub(super) fn parse_constant(
        &mut self,
        name: &str,
        ty: RRType,
        token: &'a [Token],
    ) -> Function<'a> {
        self.isolated(|this| {
            let begin = this.idx;
            this.enter_function(Function {
                rettype: ty,
                token,
                is_const: true,
                ..Function::new(name, this.current_mod.clone(), false)
            });
            let symbol_table = Rc::clone(&this.current_fn().symbol_table);
            symbol_table.borrow_mut().enter_scope();
            let expr = this.with_struct_expr(true, Self::parse_expr);
            symbol_table.borrow_mut().leave_scope();
            let token = &this.tokens[begin..this.idx.max(begin + 1)];
            this.leave_function(new_block_node(vec![expr], token)).0
        })
    }

    /// `[T; N]`か`[value; N]`の、`;`より後ろ。リテラルではない場合は、全てのファイルを解析した後で決まる
    pub(super) fn parse_array_len(&mut self) -> ArrayLen {
        let close = TokenKind::CloseDelim(Delimiter::Bracket);
        if let TokenKind::Literal(LiteralKind::Integer(len)) = self.token_kind()
            && self.tokens[self.idx + 1].kind == close
        {
            let len = usize::try_from(*len)
                .ok()
                .filter(|len| *len <= MAX_ARRAY_LEN);
            if len.is_none() {
                report_error(
                    self.here(),
                    Code::LimitExceeded,
                    &format!("the length of an array must be at most {MAX_ARRAY_LEN}"),
                );
            }
            self.bump();
            self.bump();
            return ArrayLen::new(len.unwrap_or(0));
        }
        let len = ArrayLen::default();
        let begin = self.idx;
        if self.eat(close.clone()) {
            report_error(
                self.prev(),
                Code::UnexpectedToken,
                "the length of the array is missing",
            );
            self.prev().help("write it after `;`: `[i32; 3]`");
            return len;
        }
        let ty = RRType::new(Type::Numeric(Numeric::I32));
        let mut func = self.parse_constant("the length of an array", ty, &[]);
        func.token = &self.tokens[begin..self.idx.max(begin + 1)];
        self.array_lens.push((len.clone(), Rc::new(func)));
        if !self.eat(close.clone()) {
            expected_token(self.here(), close);
            self.close_delimiter(Delimiter::Bracket);
        }
        len
    }
}
