//! `if`と`while`の条件
//!
//! ```text
//! Conditions :
//!     Expression
//!   | Condition ( `&&` Condition ) *
//! Condition :
//!     Expression    // `&&`と`||`は含まない
//!   | `let` Pattern `=` Expression    // `&&`と`||`は含まない
//! ```

use crate::error::{Code, report_error};
use crate::program::object::Object;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Node, ShortCircuitOpKind};
use crate::syntax::builder::{
    new_assign_node, new_block_node, new_break_node, new_continue_node, new_if_let_node,
    new_if_node, new_let_node, new_loop_node, new_short_circuit_op_node, new_variable_node,
    new_while_node,
};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::{Parser, next_loop_seq};
use crate::syntax::pattern::{MatchKind, Pattern};
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// `&&`で区切った条件
#[derive(Debug)]
pub(super) enum Condition<'a> {
    /// `let`を書いていない場合は、`&&`や`||`を含むこともある
    Expr(Node<'a>),
    Let(Box<Pattern<'a>>, Node<'a>),
}

impl<'a> Parser<'a> {
    /// `if`か`while`の条件。`let`の変数は、`leave_conditions`を呼び出すまで使える。
    /// 構文エラーの場合は、本体も読み飛ばして`None`を返す
    pub(super) fn parse_conditions(&mut self) -> Option<Vec<Condition<'a>>> {
        let parse = |this: &mut Self| this.nested(Self::parse_condition_chain);
        let conditions = self.with_struct_expr(false, parse)?;
        self.reject_assignment();
        Some(conditions)
    }

    /// 条件の後ろに`=`などがあれば報告して、その後ろを読み飛ばす。代入と範囲は条件にできない
    fn reject_assignment(&mut self) {
        let is_assign = self.check(TokenKind::Assign);
        if !is_assign && self.compound_operator().is_none() && !self.is_range_operator() {
            return;
        }
        let (operator, len) = self.peek_operator();
        let at = self.at(self.idx..self.idx + len);
        report_error(
            at,
            Code::UnexpectedToken,
            &format!("expected `{{`, found `{operator}`"),
        );
        if is_assign {
            at.help("write `==` to compare the values");
        }
        self.skip_to_block();
    }

    /// 条件の`let`で宣言した変数を、使えないようにする
    pub(super) fn leave_conditions(&mut self, conditions: &[Condition]) {
        let mut symbol_table = self.current_fn().symbol_table.borrow_mut();
        for _ in conditions.iter().filter(|condition| condition.is_let()) {
            symbol_table.leave_scope();
        }
    }

    fn parse_condition_chain(&mut self) -> Option<Vec<Condition<'a>>> {
        let mut begins = vec![];
        let mut conditions = vec![];
        loop {
            begins.push(self.idx);
            if self.eat_keyword(Keyword::Let) {
                let binding = self.parse_binding(TokenKind::Assign, |this| this.parse_binary_op(0));
                let Some((pattern, expr)) = binding else {
                    self.leave_conditions(&conditions);
                    self.skip_body();
                    return None;
                };
                conditions.push(Condition::Let(Box::new(pattern), expr));
            } else {
                conditions.push(Condition::Expr(self.parse_binary_op(0)));
            }
            if !self.eat(TokenKind::AndAnd) {
                break;
            }
            self.grow();
        }
        if conditions.iter().any(Condition::is_let) {
            if self.check(TokenKind::OrOr) {
                report_error(
                    self.here(),
                    Code::InvalidLetCondition,
                    "`let` in a condition cannot be connected with `||`",
                );
                self.here()
                    .help("use `match`, or write the conditions in separate `if`s");
                self.skip_to_block();
            }
            return Some(conditions);
        }
        let end = self.idx;
        let exprs = conditions.into_iter().zip(&begins).rev();
        let exprs = exprs.filter_map(|(condition, begin)| match condition {
            Condition::Expr(expr) => Some((expr, *begin)),
            Condition::Let(..) => None,
        });
        let (expr, begin) = exprs.reduce(|(rhs, _), (lhs, begin)| {
            let token = &self.tokens[begin..end];
            let node = new_short_circuit_op_node(ShortCircuitOpKind::And, lhs, rhs, token);
            (node, begin)
        })?;
        let expr = self.parse_logical_or_rest(begin, expr);
        Some(vec![Condition::Expr(expr)])
    }

    /// `let`か`for`より後ろの、パターンと、`separator`と、`parse_expr`で解析する式。
    /// パターンの変数は、その後のスコープの中で使える。構文エラーの場合は`None`を返す
    pub(super) fn parse_binding(
        &mut self,
        separator: TokenKind,
        parse_expr: impl FnOnce(&mut Self) -> Node<'a>,
    ) -> Option<(Pattern<'a>, Node<'a>)> {
        let symbol_table = Rc::clone(&self.current_fn().symbol_table);
        symbol_table.borrow_mut().enter_scope();
        let pattern = self.parse_pattern(&[]);
        // 式の中では、まだパターンの変数を使えない
        let variables = symbol_table.borrow_mut().scopes.pop()?;
        let (pattern, _) = pattern?;
        if !self.check(separator.clone()) {
            self.expect_binding_separator(separator);
            return None;
        }
        self.bump();
        let expr = parse_expr(self);
        symbol_table.borrow_mut().scopes.push(variables);
        Some((pattern, expr))
    }

    /// 条件に構文エラーがある場合に、本体も読み飛ばす
    pub(super) fn skip_body(&mut self) {
        self.skip_to_block();
        if self.eat(TokenKind::OpenDelim(Delimiter::Brace)) {
            self.close_delimiter(Delimiter::Brace);
        }
    }

    pub(super) fn skip_to_block(&mut self) {
        while !matches!(
            self.token_kind(),
            TokenKind::OpenDelim(Delimiter::Brace) | TokenKind::Semi | TokenKind::Eof
        ) {
            self.bump();
        }
    }

    /// `if`か`while`の条件ではない場所に書いた`let`を報告して、その後ろを読み飛ばす。`let`は既に読んでいる
    pub(super) fn report_misplaced_let(&mut self) {
        report_error(
            self.prev(),
            Code::InvalidLetCondition,
            "`let` can only be a condition of `if` or `while`, not a part of another expression",
        );
        self.prev().help(
            "connect the conditions only with `&&`, and without parentheses: `if let Some(x) = y && x > 0 { .. }`",
        );
        let mut depth = 0;
        loop {
            match self.token_kind() {
                TokenKind::Eof | TokenKind::Semi | TokenKind::OpenDelim(Delimiter::Brace) => return,
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) if depth == 0 => return,
                TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
            self.bump();
        }
    }

    /// `conditions`が全て成り立つ場合は`then`、それ以外の場合は`els`を実行する式
    pub(super) fn new_if(
        &mut self,
        mut conditions: Vec<Condition<'a>>,
        then: Node<'a>,
        els: Option<Node<'a>>,
        token: &'a [Token],
    ) -> Node<'a> {
        if conditions.len() == 1 {
            return conditions.remove(0).then(then, els, false, token);
        }
        let Some(els) = els else {
            return nest(conditions, then, token);
        };
        // どの条件が成り立たない場合も`els`を実行するので、`then`を実行した後で、`els`の外側まで抜ける。
        // `{ let result; loop { if a { if b { result = then; break; } } result = els; break; } result }`
        let result = self.declare_operand();
        let loop_seq = next_loop_seq();
        let exit_with = |value| new_exit_node(&result, value, loop_seq, token);
        let body = vec![nest(conditions, exit_with(then), token), exit_with(els)];
        let stmts = vec![
            new_let_node(Rc::clone(&result), None, token),
            new_loop_node(new_block_node(body, token), loop_seq, true, token),
            new_variable_node(&result, token),
        ];
        new_block_node(stmts, token)
    }

    /// `conditions`が全て成り立つ間、`then`を繰り返す式
    pub(super) fn new_while(
        &mut self,
        mut conditions: Vec<Condition<'a>>,
        then: Node<'a>,
        loop_seq: usize,
        token: &'a [Token],
    ) -> Node<'a> {
        let exit = new_break_node(loop_seq, token);
        let body = if conditions.len() > 1 {
            // `loop { if a { if b { then; continue; } } break; }`
            let result = self.declare_operand();
            result.borrow_mut().ty = RRType::new(Type::Unit);
            let body_token = then.result_token();
            let stmts = vec![
                new_let_node(result, Some(then), body_token),
                new_continue_node(loop_seq, token),
            ];
            let repeat = new_block_node(stmts, token);
            new_block_node(vec![nest(conditions, repeat, token), exit], token)
        } else {
            match conditions.remove(0) {
                Condition::Expr(cond) => return new_while_node(cond, then, loop_seq, token),
                Condition::Let(pattern, expr) => {
                    new_if_let_node(MatchKind::WhileLet, expr, *pattern, then, exit, token)
                }
            }
        };
        new_loop_node(body, loop_seq, true, token)
    }
}

impl<'a> Condition<'a> {
    fn is_let(&self) -> bool {
        matches!(self, Condition::Let(..))
    }

    /// 成り立つ場合は`then`、それ以外の場合は`els`を実行する式。`is_chained`は、`&&`の後ろに書いた条件か
    fn then(
        self,
        then: Node<'a>,
        els: Option<Node<'a>>,
        is_chained: bool,
        token: &'a [Token],
    ) -> Node<'a> {
        let (pattern, expr) = match self {
            Condition::Expr(cond) => return new_if_node(cond, then, els, token),
            Condition::Let(pattern, expr) => (*pattern, expr),
        };
        let kind = MatchKind::IfLet {
            has_else: els.is_some(),
            is_chained,
        };
        let els = els.unwrap_or_else(|| new_block_node(vec![], then.token));
        new_if_let_node(kind, expr, pattern, then, els, token)
    }
}

/// `if a { if b { then } }`のように、条件を順番に調べる式
fn nest<'a>(conditions: Vec<Condition<'a>>, then: Node<'a>, token: &'a [Token]) -> Node<'a> {
    let conditions = conditions.into_iter().enumerate().rev();
    conditions.fold(then, |then, (i, condition)| {
        condition.then(then, None, i > 0, token)
    })
}

/// `loop_seq`のループが返す値を`result`に入れて、ループを抜ける式。`token`は、`break`のトークン
pub(super) fn new_exit_node<'a>(
    result: &Rc<RefCell<Object>>,
    value: Node<'a>,
    loop_seq: usize,
    token: &'a [Token],
) -> Node<'a> {
    let value_token = value.token;
    let assign = new_assign_node(new_variable_node(result, value_token), value, value_token);
    new_block_node(vec![assign, new_break_node(loop_seq, token)], token)
}
