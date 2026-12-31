//! `if`、`match`、ループ
//!
//! ```text
//! ExpressionWithBlock :
//!     BlockExpression
//!   | LoopExpression
//!   | IfExpression
//!   | MatchExpression
//! LoopExpression :
//!     InfiniteLoopExpression
//!   | PredicateLoopExpression
//!   | IteratorLoopExpression
//! InfiniteLoopExpression :
//!     LoopLabel ? `loop` BlockExpression
//! PredicateLoopExpression :
//!     LoopLabel ? `while` Conditions BlockExpression
//! IteratorLoopExpression :
//!     LoopLabel ? `for` Pattern `in` Expression BlockExpression
//! LoopLabel :
//!     LABEL `:`
//! IfExpression :
//!     `if` Conditions BlockExpression
//!     ( `else` ( BlockExpression | IfExpression ) ) ?
//! MatchExpression :
//!     `match` Expression `{` MatchArms ? `}`
//! MatchArms :
//!     ( MatchArm `,` ) * MatchArm `,` ?    // ExpressionWithBlockの後ろの`,`は省略できる
//! MatchArm :
//!     Pattern ( `if` Expression ) ? `=>` ( Expression | `return` Expression ? | `break` LABEL ? Expression ? | `continue` LABEL ? )
//! ```

use crate::error::{Code, Location, expected_comma_or, expected_token, report_error};
use crate::syntax::ast::Node;
use crate::syntax::builder::{
    new_block_node, new_empty_node, new_for_node, new_let_node, new_loop_node, new_match_node,
    new_variable_node,
};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::{Loop, ParsedBlock, Parser, next_loop_seq};
use crate::syntax::pattern::{Arm, MatchKind};
use crate::syntax::token::{Delimiter, TokenKind};
use std::rc::Rc;

impl<'a> Parser<'a> {
    /// 構造体を作る式(`Foo { .. }`)を使えるかどうかを切り替えて解析する
    pub(super) fn with_struct_expr<T>(
        &mut self,
        is_allowed: bool,
        parse: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let outer = std::mem::replace(&mut self.allow_struct_expr, is_allowed);
        let result = parse(self);
        self.allow_struct_expr = outer;
        result
    }

    /// 文や`match`の分岐の先頭にある、ブロックで終わる式。それ以外の式の場合は、読まずに`None`を返す。
    /// `{ a }.f()`のように続きがある場合も`None`を返すので、`parse_expr`で全体を読む。ブロックは2回解析しない
    pub(super) fn parse_leading_block(&mut self) -> Option<Node<'a>> {
        let begin = self.idx;
        let outer_height = std::mem::take(&mut self.height);
        let node = self.parse_expr_with_block();
        let height = self.height;
        self.height = outer_height.max(height);
        let node = node?;
        if !self.check(TokenKind::Dot) && !self.check(TokenKind::Question) {
            return Some(node);
        }
        self.parsed_block = Some(ParsedBlock {
            node,
            end: std::mem::replace(&mut self.idx, begin),
            height,
        });
        None
    }

    /// ブロックで終わる式。それ以外の式の場合は、読まずに`None`を返す
    pub(super) fn parse_expr_with_block(&mut self) -> Option<Node<'a>> {
        if self.eat(TokenKind::OpenDelim(Delimiter::Brace)) {
            Some(self.parse_block_expr())
        } else if self.eat_keyword(Keyword::If) {
            Some(self.parse_if_expr())
        } else if self.eat_keyword(Keyword::Match) {
            Some(self.parse_match_expr())
        } else if matches!(
            self.token_kind(),
            TokenKind::Label(_) | TokenKind::Keyword(Keyword::For | Keyword::Loop | Keyword::While)
        ) {
            Some(self.parse_loop_expr())
        } else {
            None
        }
    }

    /// `'a: loop { .. }`のような、ラベルを付けられる式
    fn parse_loop_expr(&mut self) -> Node<'a> {
        let label = if let TokenKind::Label(name) = self.token_kind() {
            self.bump();
            if !self.eat(TokenKind::Colon) {
                report_error(
                    self.prev(),
                    Code::UnclosedDelimiter,
                    "unterminated character literal",
                );
                self.prev()
                    .help(&format!("to label a loop, write `'{name}: loop {{ .. }}`"));
                if !matches!(
                    self.token_kind(),
                    TokenKind::Keyword(Keyword::For | Keyword::Loop | Keyword::While)
                ) {
                    return new_empty_node();
                }
            }
            Some(name.as_str())
        } else {
            None
        };
        if self.eat_keyword(Keyword::Loop) {
            self.parse_infinite_loop_expr(label)
        } else if self.eat_keyword(Keyword::While) {
            self.parse_predicate_loop_expr(label)
        } else if self.eat_keyword(Keyword::For) {
            self.parse_iterator_loop_expr(label)
        } else {
            report_error(
                self.here(),
                Code::InvalidJump,
                &format!(
                    "expected a loop after the label, found `{}`",
                    self.token_kind()
                ),
            );
            new_empty_node()
        }
    }

    fn parse_cond(&mut self) -> Node<'a> {
        self.with_struct_expr(false, Self::parse_expr)
    }

    fn parse_if_expr(&mut self) -> Node<'a> {
        let begin = self.idx - 1;
        let conditions = self.parse_conditions();
        let Some(conditions) = conditions else {
            self.parse_else();
            return new_empty_node();
        };
        let then = self.parse_braces();
        self.leave_conditions(&conditions);
        let els = self.parse_else();
        self.new_if(conditions, then, els, &self.tokens[begin..self.idx])
    }

    /// `else`の後ろのブロックか`if`
    fn parse_else(&mut self) -> Option<Node<'a>> {
        if self.eat_else_if_word() {
            return Some(self.nested(Self::parse_if_expr));
        }
        self.eat_keyword(Keyword::Else).then(|| {
            if self.eat_keyword(Keyword::If) {
                self.nested(Self::parse_if_expr)
            } else {
                self.parse_braces()
            }
        })
    }

    /// `{`から始まるブロック
    pub(super) fn parse_braces(&mut self) -> Node<'a> {
        let is_colon = self.check(TokenKind::Colon);
        self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        if is_colon {
            self.prev().help("write the block in `{ }`");
        }
        self.parse_block_expr()
    }

    fn parse_match_expr(&mut self) -> Node<'a> {
        let begin = self.idx - 1;
        let expr = self.parse_cond();
        self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        let arms = self.with_struct_expr(true, |this| {
            let mut arms = vec![];
            while !this.eat_close(Delimiter::Brace) {
                this.current_fn_mut()
                    .symbol_table
                    .borrow_mut()
                    .enter_scope();
                let arm = this.parse_arm();
                this.current_fn_mut()
                    .symbol_table
                    .borrow_mut()
                    .leave_scope();
                let Some(arm) = arm else {
                    this.close_delimiter(Delimiter::Brace);
                    break;
                };
                arms.push(arm);
            }
            arms
        });
        new_match_node(MatchKind::Match, expr, arms, &self.tokens[begin..self.idx])
    }

    /// `match`の分岐。構文エラーの場合は`None`を返す
    fn parse_arm(&mut self) -> Option<Arm<'a>> {
        let (pattern, _) = self.parse_pattern(&[])?;
        let guard = self.eat_keyword(Keyword::If).then(|| self.parse_expr());
        if !self.check(TokenKind::FatArrow) {
            expected_token(self.here(), TokenKind::FatArrow);
            return None;
        }
        self.bump();
        if let Some(body) = self.nested(Self::parse_leading_block) {
            self.eat(TokenKind::Comma);
            return Some(Arm {
                pattern,
                guard,
                body,
            });
        }
        let is_end = |kind: &TokenKind| {
            matches!(
                kind,
                TokenKind::Comma | TokenKind::CloseDelim(Delimiter::Brace)
            )
        };
        let body = if self.eat_keyword(Keyword::Return) {
            let has_value = !is_end(self.token_kind());
            self.parse_return_expr(has_value)
        } else if self.eat_keyword(Keyword::Break) || self.eat_keyword(Keyword::Continue) {
            self.parse_jump_expr()
        } else {
            self.parse_expr()
        };
        if !self.eat(TokenKind::Comma) && !is_end(self.token_kind()) {
            expected_comma_or(self.here(), TokenKind::CloseDelim(Delimiter::Brace));
            if self.check(TokenKind::Semi) {
                self.prev()
                    .help("write a statement in a block: `pattern => { .. }`");
            }
            return None;
        }
        Some(Arm {
            pattern,
            guard,
            body,
        })
    }

    fn parse_infinite_loop_expr(&mut self, label: Option<&'a str>) -> Node<'a> {
        let begin = self.idx;
        let (then, exits) = self.parse_loop_body(label, true);
        let token = &self.tokens[begin..self.idx];
        let node = new_loop_node(then, exits.loop_seq, exits.has_break, token);
        let Some(result) = exits.result else {
            return node;
        };
        if let Some(plain_break) = exits.plain_break {
            let at = Location::new(&self.errors, plain_break);
            report_error(
                at,
                Code::InvalidJump,
                "this `break` must return a value, because another `break` of the same loop returns one",
            );
            at.help("write the value after `break`");
        }
        let stmts = vec![
            new_let_node(Rc::clone(&result), None, token),
            node,
            new_variable_node(&result, token),
        ];
        new_block_node(stmts, token)
    }

    fn parse_predicate_loop_expr(&mut self, label: Option<&'a str>) -> Node<'a> {
        let begin = self.idx;
        let conditions = self.parse_loop_cond(label, Self::parse_conditions);
        let Some(conditions) = conditions else {
            return new_empty_node();
        };
        let (then, Loop { loop_seq, .. }) = self.parse_loop_body(label, false);
        self.leave_conditions(&conditions);
        self.new_while(conditions, then, loop_seq, &self.tokens[begin..self.idx])
    }

    /// `for`より後ろ
    fn parse_iterator_loop_expr(&mut self, label: Option<&'a str>) -> Node<'a> {
        if self.eat_other_for() {
            return new_empty_node();
        }
        let begin = self.idx - 1;
        let parsed = self.parse_binding(TokenKind::Keyword(Keyword::In), |this| {
            this.parse_loop_cond(label, Self::parse_cond)
        });
        let Some((pattern, iter)) = parsed else {
            self.skip_body();
            return new_empty_node();
        };
        let (then, Loop { loop_seq, .. }) = self.parse_loop_body(label, false);
        self.current_fn().symbol_table.borrow_mut().leave_scope();
        let token = &self.tokens[begin..self.idx];
        new_for_node(iter, pattern, then, loop_seq, &self.current_mod, token)
    }

    /// `while`の条件か、`for`で繰り返す値。その中では、そのループの`break`と`continue`は使えない
    fn parse_loop_cond<T>(
        &mut self,
        label: Option<&'a str>,
        parse_cond: impl FnOnce(&mut Self) -> T,
    ) -> T {
        self.loops.push(Loop {
            is_condition: true,
            ..Loop::new(0, label)
        });
        let cond = parse_cond(self);
        self.loops.pop();
        cond
    }

    fn parse_loop_body(
        &mut self,
        label: Option<&'a str>,
        is_endless: bool,
    ) -> (Node<'a>, Loop<'a>) {
        self.loops.push(Loop {
            is_endless,
            ..Loop::new(next_loop_seq(), label)
        });
        let body = self.parse_braces();
        (body, self.loops.pop().unwrap())
    }
}
