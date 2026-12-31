//! 代入
//!
//! ```text
//! AssignmentExpression :
//!     Expression `=` Expression
//!   | TupleTarget `=` Expression
//! TupleTarget :
//!     `(` ( Target `,` ) + Target ? `)`    // `..`がある場合は、1つだけでもよい
//!   | `[` ( Target ( `,` Target ) * `,` ? ) ? `]`
//! Target :
//!     `_`
//!   | `..`    // 1回だけ
//!   | TupleTarget
//!   | Expression
//! CompoundAssignmentExpression :
//!     Expression `+=` Expression
//!   | Expression `-=` Expression
//!   | Expression `*=` Expression
//!   | Expression `/=` Expression
//!   | Expression `%=` Expression
//!   | Expression `&=` Expression
//!   | Expression `|=` Expression
//!   | Expression `^=` Expression
//!   | Expression `<<=` Expression
//!   | Expression `>>=` Expression
//! ```

use crate::error::{expected_comma_or, invalid_assignment};
use crate::program::object::{OPERAND_PREFIX, Object};
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{BinaryOpKind, Node, NodeKind, UnaryOpKind};
use crate::syntax::builder::{
    new_array_ref_node, new_assign_node, new_binary_op_node, new_block_node, new_empty_node,
    new_field_node, new_let_node, new_let_pattern_node, new_unary_op_node, new_variable_node,
};
use crate::syntax::parser::Parser;
use crate::syntax::pattern::{MatchKind, Pattern, PatternFields, PatternKind};
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// 代入する場所と、そこに入れる値が入っている変数
type Target<'a> = (Node<'a>, Rc<RefCell<Object>>);

impl<'a> Parser<'a> {
    pub(super) fn parse_assign(&mut self) -> Node<'a> {
        let begin = self.idx;
        if self.is_tuple_target()
            && self
                .after_group()
                .is_some_and(|kind| *kind == TokenKind::Assign)
        {
            return self.parse_tuple_assign();
        }
        let lhs = self.parse_range();
        self.parse_assign_rest(begin, lhs)
    }

    /// 次にある括弧の後ろのトークン
    fn after_group(&self) -> Option<&'a TokenKind> {
        let mut depth = 0;
        let mut tokens = self.tokens[self.idx..].iter();
        let end = tokens.by_ref().find(|token| {
            match token.kind {
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) => depth -= 1,
                _ => (),
            }
            depth <= 0
        });
        end.and_then(|_| tokens.next()).map(|token| &token.kind)
    }

    /// 次にあるのが、`(a)`や`[0; 3]`ではなく、`(a, b)`か`(..)`か`[a]`か
    fn is_tuple_target(&self) -> bool {
        let is_list = self.check(TokenKind::OpenDelim(Delimiter::Bracket));
        if !is_list && !self.check(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
            return false;
        }
        let mut depth = 0;
        for token in &self.tokens[self.idx..] {
            match token.kind {
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) if depth <= 1 => return is_list,
                TokenKind::Semi if depth == 1 => return false,
                TokenKind::CloseDelim(_) => depth -= 1,
                TokenKind::Comma | TokenKind::DotDot if depth == 1 => return true,
                _ => (),
            }
        }
        false
    }

    /// `(a, b) = (b, a)`。右辺を先に計算して、左の場所から順番に入れる
    fn parse_tuple_assign(&mut self) -> Node<'a> {
        let begin = self.idx;
        let mut targets = vec![];
        let pattern = self.parse_tuple_target(&mut targets);
        let token = &self.tokens[begin..self.idx];
        if !self.eat(TokenKind::Assign) {
            return new_empty_node();
        }
        let value = self.parse_expr();
        let ty = RRType::new(Type::Unknown);
        let mut stmts = vec![new_let_pattern_node(
            MatchKind::Assign,
            pattern,
            ty,
            value,
            None,
            token,
        )];
        for (target, obj) in targets {
            let token = target.token;
            let value = new_variable_node(&obj, token);
            stmts.push(self.new_assign(target, value, vec![], token));
        }
        new_block_node(stmts, &self.tokens[begin..self.idx])
    }

    /// 値を分けて入れる場所。`(`か`[`は、まだ読んでいない
    fn parse_tuple_target(&mut self, targets: &mut Vec<Target<'a>>) -> Pattern<'a> {
        let begin = self.idx;
        let delim = if self.check(TokenKind::OpenDelim(Delimiter::Bracket)) {
            Delimiter::Bracket
        } else {
            Delimiter::Parenthesis
        };
        self.bump();
        let mut fields = PatternFields::new(delim);
        while !self.eat_close(delim) {
            if self.eat(TokenKind::DotDot) {
                if fields.rest.replace(fields.patterns.len()).is_some() {
                    self.report_second_rest(delim);
                }
            } else {
                let target = self.nested(|this| this.parse_target(targets));
                fields.patterns.push(target);
            }
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::CloseDelim(delim)) {
                expected_comma_or(self.here(), TokenKind::CloseDelim(delim));
                self.close_delimiter(delim);
                break;
            }
        }
        if delim == Delimiter::Bracket {
            self.check_list_len(begin, fields.patterns.len());
        }
        Pattern {
            kind: PatternKind::Constructor {
                path: None,
                fields: Some(fields),
                found: Default::default(),
            },
            token: &self.tokens[begin..self.idx],
        }
    }

    fn parse_target(&mut self, targets: &mut Vec<Target<'a>>) -> Pattern<'a> {
        let begin = self.idx;
        let is_nested = self.is_tuple_target()
            && matches!(
                self.after_group(),
                Some(TokenKind::Comma | TokenKind::CloseDelim(_))
            );
        if is_nested {
            return self.parse_tuple_target(targets);
        }
        let kind = if self.eat(TokenKind::Underscore) {
            PatternKind::Wildcard
        } else {
            let target = self.with_struct_expr(true, Self::parse_expr);
            forget_read(&target);
            if target.denotes_place() || matches!(target.kind, NodeKind::Path { .. }) {
                // 参照の先の値を分ける場合は、`mut`を付けられない
                let obj = self.declare_operand();
                obj.borrow_mut().mutable = false;
                targets.push((target, Rc::clone(&obj)));
                PatternKind::Variable(obj)
            } else {
                invalid_assignment(self.at(begin..self.idx.max(begin + 1)));
                PatternKind::Wildcard
            }
        };
        Pattern {
            kind,
            token: &self.tokens[begin..self.idx],
        }
    }

    /// 次に`+=`などがある場合の、`+`の部分
    pub(super) fn compound_operator(&self) -> Option<BinaryOpKind> {
        Some(match self.peek_operator().0 {
            TokenKind::PlusEq => BinaryOpKind::Add,
            TokenKind::MinusEq => BinaryOpKind::Sub,
            TokenKind::StarEq => BinaryOpKind::Mul,
            TokenKind::SlashEq => BinaryOpKind::Div,
            TokenKind::PercentEq => BinaryOpKind::Rem,
            TokenKind::AndEq => BinaryOpKind::BitAnd,
            TokenKind::CaretEq => BinaryOpKind::BitXor,
            TokenKind::OrEq => BinaryOpKind::BitOr,
            TokenKind::ShlEq => BinaryOpKind::Shl,
            TokenKind::ShrEq => BinaryOpKind::Shr,
            _ => return None,
        })
    }

    /// `lhs`の後ろの、`=`か`+=`など
    pub(super) fn parse_assign_rest(&mut self, begin: usize, lhs: Node<'a>) -> Node<'a> {
        if self.eat(TokenKind::Assign) {
            forget_read(&lhs);
            let rhs = self.parse_expr();
            return self.new_assign(lhs, rhs, vec![], &self.tokens[begin..self.idx]);
        }

        let Some(kind) = self.compound_operator() else {
            return lhs;
        };
        self.idx += self.peek_operator().1;
        forget_read(&lhs);
        // `a += b` -> `a = a + b`。どちらかの計算で変数の値が変わることがある場合は、`b`を先に計算する
        let mut rhs = self.parse_expr();
        let token = &self.tokens[begin..self.idx];
        if let NodeKind::Path { .. } = lhs.kind {
            // 変数が見つからないことは、型検査で報告する
            return new_assign_node(lhs, rhs, token);
        }
        if !lhs.denotes_place() {
            invalid_assignment(self.at(begin..self.idx));
            return new_empty_node();
        }
        let mut stmts = vec![];
        let has_effects = !has_no_effects(&lhs);
        if has_effects || !has_no_effects(&rhs) {
            rhs = self.bind(rhs, &mut stmts);
        }
        let lhs = self.bind_operands(lhs, has_effects, &mut stmts);
        // `grid[x, y] += 1`では、値を読む時と書き込む時に、別の関数を呼び出すので、複製したままにはしない
        let old = self.bind_operands(lhs.clone(), false, &mut stmts);
        let value = new_binary_op_node(kind, old, rhs, token);
        self.new_assign(lhs, value, stmts, token)
    }

    /// `stmts`の後の代入。`v[f()] = g()`は、`g()`を先に計算する。
    /// 左辺の場所を先に求めると、右辺で`Vec`などが変わった時に、値を入れる場所がなくなってしまう。
    /// `f().x.y = g()`は、`f()`の値が参照かどうかを調べられるように、`f()`も変数に入れる
    fn new_assign(
        &mut self,
        lhs: Node<'a>,
        rhs: Node<'a>,
        mut stmts: Vec<Node<'a>>,
        token: &'a [Token],
    ) -> Node<'a> {
        let is_ordered = match (&lhs.kind, &rhs.kind) {
            (NodeKind::Variable { .. }, _)
            | (_, NodeKind::Integer { .. } | NodeKind::Float { .. } | NodeKind::String { .. }) => {
                true
            }
            _ => has_no_effects(&lhs) && has_no_effects(&rhs),
        };
        let rhs = if is_ordered {
            rhs
        } else {
            self.bind(rhs, &mut stmts)
        };
        let lhs = match lhs.kind {
            NodeKind::Field { .. } => self.bind_operands(lhs, false, &mut stmts),
            _ => lhs,
        };
        let assign = new_assign_node(lhs, rhs, token);
        if stmts.is_empty() {
            return assign;
        }
        stmts.push(assign);
        new_block_node(stmts, token)
    }

    /// 式の値を変数に入れて、その変数を使う式を返す
    pub(super) fn bind(&mut self, node: Node<'a>, stmts: &mut Vec<Node<'a>>) -> Node<'a> {
        let token = node.token;
        let obj = self.declare_operand();
        stmts.push(new_let_node(Rc::clone(&obj), Some(node), token));
        new_variable_node(&obj, token)
    }

    /// 式の途中の値を入れる変数
    pub(super) fn declare_operand(&mut self) -> Rc<RefCell<Object>> {
        let name = format!("{OPERAND_PREFIX}{}", crate::seq!());
        self.declare_local(name, RRType::new(Type::Unknown), true)
    }

    /// 構造体の値の`..base`。`values`は、その前に書いたフィールドの値。
    /// `base`は、残りのフィールドごとに複製するので、変数の中の場所ではない場合は、変数に入れる
    pub(super) fn bind_base(
        &mut self,
        base: Node<'a>,
        values: &mut [Node<'a>],
        stmts: &mut Vec<Node<'a>>,
    ) -> Node<'a> {
        if is_part_of_variable(&base) {
            return base;
        }
        // 書いた順番に計算する
        for value in values {
            if !is_constant(value) {
                let written = std::mem::replace(value, new_empty_node());
                *value = self.bind(written, stmts);
            }
        }
        self.bind(base, stmts)
    }

    /// 場所を表す式の途中にある式を、先に変数に入れて、その変数に置き換える。
    /// 例えば`v[f()] += 1`の左辺を複製しても、`f()`を1回だけ呼ぶようにする。
    /// `has_effects`の場合は、`v[i][f()] += 1`の`f()`で`i`の値が変わることがあるので、`i`も変数に入れる
    fn bind_operands(
        &mut self,
        node: Node<'a>,
        has_effects: bool,
        stmts: &mut Vec<Node<'a>>,
    ) -> Node<'a> {
        let token = node.token;
        match node.kind {
            NodeKind::Variable { .. } | NodeKind::Integer { .. } => node,
            NodeKind::Field { expr, ident, .. } => {
                let expr = self.bind_operands(*expr, has_effects, stmts);
                new_field_node(expr, ident, token)
            }
            NodeKind::UnaryOp {
                kind: kind @ UnaryOpKind::Deref,
                expr,
            } => {
                let expr = self.bind_operands(*expr, has_effects, stmts);
                new_unary_op_node(kind, expr, token)
            }
            NodeKind::ArrayRef { expr, idx, .. } => {
                let expr = self.bind_operands(*expr, has_effects, stmts);
                let idx = if has_effects && !matches!(idx.kind, NodeKind::Integer { .. }) {
                    self.bind(*idx, stmts)
                } else {
                    self.bind_operands(*idx, has_effects, stmts)
                };
                new_array_ref_node(expr, idx, token)
            }
            _ => self.bind(node, stmts),
        }
    }
}

/// 代入の左辺を、変数の値を使う場所として数えないようにする
fn forget_read(lhs: &Node) {
    if let NodeKind::Variable { obj } = &lhs.kind {
        let mut obj = obj.borrow_mut();
        obj.reads = obj.reads.saturating_sub(1);
    }
}

/// 変数か、変数の中のフィールドか、それらの参照の先か
fn is_part_of_variable(node: &Node) -> bool {
    match &node.kind {
        NodeKind::Variable { .. } => true,
        NodeKind::Field { expr, .. }
        | NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => is_part_of_variable(expr),
        _ => false,
    }
}

/// いつ計算しても、同じ値になる式か
fn is_constant(node: &Node) -> bool {
    matches!(
        node.kind,
        NodeKind::Integer { .. }
            | NodeKind::Float { .. }
            | NodeKind::String { .. }
            | NodeKind::Path { .. }
            | NodeKind::Lambda { .. }
    )
}

/// 計算しても、変数の値が変わることのない式か
fn has_no_effects(node: &Node) -> bool {
    match &node.kind {
        NodeKind::Integer { .. }
        | NodeKind::Float { .. }
        | NodeKind::String { .. }
        | NodeKind::Path { .. }
        | NodeKind::Variable { .. }
        | NodeKind::Lambda { .. } => true,
        NodeKind::Field { expr, .. }
        | NodeKind::Cast { expr, .. }
        | NodeKind::UnaryOp { expr, .. } => has_no_effects(expr),
        NodeKind::ArrayRef {
            expr: lhs,
            idx: rhs,
            ..
        }
        | NodeKind::BinaryOp { lhs, rhs, .. } => has_no_effects(lhs) && has_no_effects(rhs),
        NodeKind::Struct {
            values, base: None, ..
        }
        | NodeKind::Array { items: values, .. }
        | NodeKind::Tuple { items: values } => values.iter().all(has_no_effects),
        _ => false,
    }
}
