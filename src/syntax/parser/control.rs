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
//!     LoopLabel ? `while` Condition BlockExpression
//! IteratorLoopExpression :
//!     LoopLabel ? `for` Pattern `in` Expression BlockExpression
//! LoopLabel :
//!     LABEL `:`
//! IfExpression :
//!     `if` Condition BlockExpression
//!     ( `else` ( BlockExpression | IfExpression ) ) ?
//! MatchExpression :
//!     `match` Expression `{` MatchArms ? `}`
//! MatchArms :
//!     ( MatchArm `,` ) * MatchArm `,` ?    // ExpressionWithBlockの後ろの`,`は省略できる
//! MatchArm :
//!     Pattern ( `if` Expression ) ? `=>` ( Expression | `return` Expression ? | ( `break` | `continue` ) LABEL ? )
//! Condition :
//!     Expression
//!   | `let` Pattern `=` Expression
//! ```

use crate::error::{e0000, e0001, e0008};
use crate::syntax::ast::Node;
use crate::syntax::builder::{
    new_block_node, new_break_node, new_empty_node, new_for_node, new_if_let_node, new_if_node,
    new_loop_node, new_match_node, new_while_node,
};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::{Loop, ParsedBlock, Parser};
use crate::syntax::pattern::{Arm, MatchKind, Pattern};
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
                e0000(self.prev(), "unterminated character literal");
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
            e0000(
                self.here(),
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
        if self.eat_keyword(Keyword::Let) {
            let parsed = self.parse_let_cond(
                TokenKind::Assign,
                Self::parse_matched_expr,
                Self::parse_braces,
            );
            let els = self.parse_else();
            let Some((expr, pattern, then)) = parsed else {
                return new_empty_node();
            };
            let kind = MatchKind::IfLet {
                has_else: els.is_some(),
            };
            let els = els.unwrap_or_else(|| new_block_node(vec![], then.token));
            return new_if_let_node(
                kind,
                expr,
                pattern,
                then,
                els,
                &self.tokens[begin..self.idx],
            );
        }
        let cond = self.parse_cond();
        let then = self.parse_braces();
        let els = self.parse_else();
        new_if_node(cond, then, els, &self.tokens[begin..self.idx])
    }

    /// `else`の後ろのブロックか`if`
    fn parse_else(&mut self) -> Option<Node<'a>> {
        self.eat_keyword(Keyword::Else).then(|| {
            if self.eat_keyword(Keyword::If) {
                self.nested(Self::parse_if_expr)
            } else {
                self.parse_braces()
            }
        })
    }

    /// `{`から始まるブロック
    fn parse_braces(&mut self) -> Node<'a> {
        self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        self.parse_block_expr()
    }

    /// `if let`か`while let`の`let`か、`for`より後ろ。調べる式と、パターンと、`parse_body`で解析するブロックを返す。
    /// `separator`は、パターンと式の間にあるもの。
    /// パターンの変数は、ブロックの中だけで使える。構文エラーの場合は、ブロックも読み飛ばして`None`を返す
    fn parse_let_cond<T>(
        &mut self,
        separator: TokenKind,
        parse_expr: impl FnOnce(&mut Self) -> Node<'a>,
        parse_body: impl FnOnce(&mut Self) -> T,
    ) -> Option<(Node<'a>, Pattern<'a>, T)> {
        let symbol_table = Rc::clone(&self.current_fn().symbol_table);
        symbol_table.borrow_mut().enter_scope();
        let pattern = self.parse_pattern(&[]);
        // 調べる式の中では、まだパターンの変数を使えない
        let variables = symbol_table.borrow_mut().scopes.pop().unwrap();
        if pattern.is_none() || !self.check(separator.clone()) {
            if pattern.is_some() {
                e0001(self.here(), separator);
            }
            self.skip_to_block();
            if self.eat(TokenKind::OpenDelim(Delimiter::Brace)) {
                self.close_delimiter(Delimiter::Brace);
            }
            return None;
        }
        self.bump();
        let expr = parse_expr(self);
        if matches!(self.token_kind(), TokenKind::AndAnd | TokenKind::OrOr) {
            self.report_let_chain();
        }
        symbol_table.borrow_mut().scopes.push(variables);
        let body = parse_body(self);
        symbol_table.borrow_mut().leave_scope();
        Some((expr, pattern?.0, body))
    }

    /// `if let`で調べる式。`&&`と`||`は含まない
    fn parse_matched_expr(&mut self) -> Node<'a> {
        self.with_struct_expr(false, |this| this.parse_binary_op(0))
    }

    /// 他の条件とつないだ`let`を報告して、ブロックの前まで読み飛ばす
    pub(super) fn report_let_chain(&mut self) {
        e0000(
            self.here(),
            "joining `let` with another condition by `&&` or `||` is not supported yet",
        );
        self.here()
            .help("write the other condition in another `if`");
        self.skip_to_block();
    }

    fn skip_to_block(&mut self) {
        while !matches!(
            self.token_kind(),
            TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi | TokenKind::Eof
        ) {
            self.bump();
        }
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
            e0001(self.here(), TokenKind::FatArrow);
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
            e0008(self.here(), TokenKind::CloseDelim(Delimiter::Brace));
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
        let (
            then,
            Loop {
                loop_seq,
                has_break,
                ..
            },
        ) = self.parse_loop_body(label);
        new_loop_node(then, loop_seq, has_break, &self.tokens[begin..self.idx])
    }

    fn parse_predicate_loop_expr(&mut self, label: Option<&'a str>) -> Node<'a> {
        let begin = self.idx;
        if self.eat_keyword(Keyword::Let) {
            let parsed = self.parse_let_cond(
                TokenKind::Assign,
                |this| this.parse_loop_cond(label, Self::parse_matched_expr),
                |this| this.parse_loop_body(label),
            );
            let Some((expr, pattern, (then, Loop { loop_seq, .. }))) = parsed else {
                return new_empty_node();
            };
            let token = &self.tokens[begin..self.idx];
            let exit = new_break_node(loop_seq, token);
            return new_loop_node(
                new_if_let_node(MatchKind::WhileLet, expr, pattern, then, exit, token),
                loop_seq,
                true,
                token,
            );
        }
        let cond = self.parse_loop_cond(label, Self::parse_cond);
        let (then, Loop { loop_seq, .. }) = self.parse_loop_body(label);
        new_while_node(cond, then, loop_seq, &self.tokens[begin..self.idx])
    }

    /// `for`より後ろ
    fn parse_iterator_loop_expr(&mut self, label: Option<&'a str>) -> Node<'a> {
        let begin = self.idx - 1;
        let parsed = self.parse_let_cond(
            TokenKind::Keyword(Keyword::In),
            |this| this.parse_loop_cond(label, Self::parse_cond),
            |this| this.parse_loop_body(label),
        );
        let Some((iter, pattern, (then, Loop { loop_seq, .. }))) = parsed else {
            return new_empty_node();
        };
        new_for_node(iter, pattern, then, loop_seq, &self.tokens[begin..self.idx])
    }

    /// `while`の条件か、`for`で繰り返す値。その中では、そのループの`break`と`continue`は使えない
    fn parse_loop_cond(
        &mut self,
        label: Option<&'a str>,
        parse_cond: impl FnOnce(&mut Self) -> Node<'a>,
    ) -> Node<'a> {
        self.loops.push(Loop {
            loop_seq: 0,
            label,
            has_break: false,
            is_condition: true,
        });
        let cond = parse_cond(self);
        self.loops.pop();
        cond
    }

    fn parse_loop_body(&mut self, label: Option<&'a str>) -> (Node<'a>, Loop<'a>) {
        self.loops.push(Loop {
            loop_seq: crate::seq!(),
            label,
            has_break: false,
            is_condition: false,
        });
        self.expect(TokenKind::OpenDelim(Delimiter::Brace));
        let body = self.parse_block_expr();
        (body, self.loops.pop().unwrap())
    }
}
