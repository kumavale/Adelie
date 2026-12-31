//! 型の別名
//!
//! ```text
//! TypeAlias :
//!     `type` IDENTIFIER GenericParams ? `=` Type `;`
//! ```

use crate::error::{Code, expected_token, report_error};
use crate::program::alias::TypeAlias;
use crate::program::types::{RRType, Type};
use crate::syntax::parser::Parser;
use crate::syntax::token::TokenKind;

impl<'a> Parser<'a> {
    /// `idx`番目のトークンから、型の別名の宣言が始まるか。`type`は予約語ではない
    pub(super) fn is_type_alias(&self, idx: usize) -> bool {
        matches!(&self.tokens[idx].kind, TokenKind::Identifier(name) if name == "type")
            && matches!(
                self.tokens[idx + 1].kind,
                TokenKind::Identifier(_) | TokenKind::Underscore
            )
    }

    /// `type Name<T> = Type;`
    pub(super) fn parse_item_type(&mut self) -> TypeAlias<'a> {
        if self.is_foreign {
            report_error(
                self.here(),
                Code::InvalidExtern,
                "a type alias cannot be declared in an extern block",
            );
            self.here().help("declare it outside");
        }
        self.bump();
        let token = &self.tokens[self.idx..=self.idx];
        let name = self.expect_ident();
        let generics = self.parse_type_generics(&name, "a type alias");
        let err_count = self.errors.borrow().err_count();
        let first_type = self.named_types.len();
        let mut ty = None;
        if self.eat(TokenKind::Assign) {
            let begin = self.idx;
            ty = self.any_type();
            let at = self.at(begin..self.idx.max(begin + 1));
            match ty.as_ref().map(RRType::get_type) {
                Some(ty) if ty.is_mut_ref() => {
                    report_error(
                        at,
                        Code::InvalidMutReference,
                        "a type alias cannot be a `&mut` reference",
                    );
                    at.help("write `&mut` where the type alias is used");
                }
                Some(Type::Param(param)) => {
                    let message =
                        format!("the type alias `{name}` is the same as `{}`", param.name);
                    report_error(at, Code::DuplicateName, &message);
                }
                _ => (),
            }
        } else {
            expected_token(self.here(), TokenKind::Assign);
        }
        if !self.eat(TokenKind::Semi) {
            if self.errors.borrow().err_count() == err_count {
                expected_token(self.here(), TokenKind::Semi);
            }
            self.skip_until(self.idx, |kind| *kind == TokenKind::Semi);
            self.eat(TokenKind::Semi);
        }
        self.type_params.clear();
        self.reject_assoc_types("a type alias");
        TypeAlias::new(
            name,
            generics,
            ty.unwrap_or_else(|| RRType::new(Type::Unknown)),
            self.named_types.split_off(first_type),
            token,
        )
    }
}
