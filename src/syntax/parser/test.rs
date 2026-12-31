//! `adelie test`で実行する、`#[test]`の付いた関数とモジュール
//!
//! ```text
//! TestAttr :
//!     `test` ( `(` `panics` `=` STRING_LITERAL `)` ) ?
//! ```
//!
//! `build`と`run`では、読み飛ばして、プログラムに含めない

use crate::error::{Code, Location, report_error};
use crate::syntax::item::{AttrItem, Attribute, ItemKind};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, TokenKind};
use crate::testing::TestFn;

impl<'a> Parser<'a> {
    /// `#[test]`か`#[test(panics = "..")]`の、`test`より後ろ
    pub(super) fn parse_test_attr(&mut self) -> Attribute {
        let begin = self.idx - 1;
        let mut panics = None;
        if self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
            let key_idx = self.idx;
            let key = self.expect_ident();
            if !matches!(key.as_str(), "" | "panics") {
                let at = self.at(key_idx..=key_idx);
                report_error(
                    at,
                    Code::InvalidAttribute,
                    &format!("unknown option `{key}` of `#[test(..)]`"),
                );
                at.help("write a part of the expected message: `#[test(panics = \"..\")]`");
            }
            self.expect(TokenKind::Assign);
            panics = Some(self.expect_string_literal());
            self.expect(TokenKind::CloseDelim(Delimiter::Parenthesis));
        }
        self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
        Attribute {
            item: AttrItem::Test(begin, panics),
        }
    }

    /// 次の項目に付いている属性`attrs`に、`#[test]`があるか。付けられない項目の場合は、エラーを報告して`false`を返す
    pub(super) fn is_test(&self, attrs: &[Attribute]) -> bool {
        let mut tests = attrs.iter().filter_map(|attr| match &attr.item {
            AttrItem::Test(idx, panics) => Some((*idx, panics)),
            _ => None,
        });
        let Some((idx, panics)) = tests.next() else {
            return false;
        };
        let at = self.at(idx..=idx);
        if self.is_local() {
            report_error(
                at,
                Code::MisplacedItem,
                "`#[test]` cannot be used in a function",
            );
            at.help("move the test out of the function");
            return false;
        }
        if let Some((idx, _)) = tests.next() {
            report_error(
                self.at(idx..=idx),
                Code::InvalidAttribute,
                "`#[test]` is written twice",
            );
        }
        match self.item_keyword() {
            Some(Keyword::Fn) if !self.is_foreign => (),
            Some(Keyword::Mod) if !self.is_foreign => {
                if panics.is_some() {
                    report_error(
                        at,
                        Code::InvalidAttribute,
                        "`panics` can be used only for a function",
                    );
                }
            }
            _ => {
                let message = "`#[test]` can be used only for a function or a module";
                report_error(at, Code::InvalidAttribute, message);
                return false;
            }
        }
        true
    }

    /// 公開範囲より後ろにある、項目の種類を表すキーワード
    fn item_keyword(&self) -> Option<Keyword> {
        let mut depth = 0;
        for token in &self.tokens[self.idx..] {
            match &token.kind {
                TokenKind::OpenDelim(Delimiter::Parenthesis) => depth += 1,
                TokenKind::CloseDelim(Delimiter::Parenthesis) => depth -= 1,
                TokenKind::Keyword(Keyword::Pub) => (),
                _ if depth > 0 => (),
                TokenKind::Keyword(keyword) => return Some(*keyword),
                _ => return None,
            }
        }
        None
    }

    /// `#[test]`の付いた`item`を、実行するテストに加える
    pub(super) fn push_test(&mut self, attrs: &[Attribute], item: &ItemKind<'a>) {
        let ItemKind::Fn(func) = item else {
            return;
        };
        let at = Location::new(&self.errors, func.token);
        let name = &func.name;
        if !func.generics.is_empty() || !func.bounds.is_empty() {
            report_error(
                at,
                Code::InvalidMain,
                &format!("the test `{name}` cannot be generic"),
            );
        }
        if !func.params().is_empty() {
            report_error(
                at,
                Code::InvalidMain,
                &format!("the test `{name}` cannot take arguments"),
            );
        }
        let panics = attrs.iter().find_map(|attr| match &attr.item {
            AttrItem::Test(_, panics) => panics.clone(),
            _ => None,
        });
        let test = TestFn {
            path: self.current_mod.clone(),
            name: name.clone(),
            panics,
        };
        self.tests.get_or_insert_default().push(test);
    }
}
