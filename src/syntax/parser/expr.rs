//! 式
//!
//! ```text
//! Expression :
//!     ExpressionWithoutBlock
//!   | ExpressionWithBlock
//! ExpressionWithoutBlock :
//!     LiteralExpression
//!   | PathExpression
//!   | OperatorExpression
//!   | GroupedExpression
//!   | ArrayExpression
//!   | TupleExpression
//!   | StructExpression
//!   | CallExpression
//!   | MacroCall
//!   | ArrayRefExpression
//!   | FieldExpression
//!   | ReturnExpression
//!   | LambdaExpression
//! LiteralExpression :
//!     CHAR_LITERAL
//!   | STRING_LITERAL
//!   | INTEGER_LITERAL
//!   | BOOLEAN_LITERAL
//! OperatorExpression :
//!     BorrowExpression
//!   | DereferenceExpression
//!   | NegationExpression
//!   | TryExpression
//!   | RangeExpression
//!   | ArithmeticOrLogicalExpression
//!   | ComparisonExpression
//!   | LazyBooleanExpression
//!   | TypeCastExpression
//!   | AssignmentExpression
//!   | CompoundAssignmentExpression
//! GroupedExpression :
//!     `(` Expression `)`
//! TupleExpression :
//!     `(` ( Expression `,` ) + Expression ? `)`
//! ArrayExpression :
//!     `[` ( Expression ( `,` Expression ) * `,` ? ) ? `]`
//!   | `[` Expression `;` INTEGER_LITERAL `]`
//! StructExpression :
//!     PathExpression `{` StructExprFields ? `}`
//! StructExprFields :
//!     StructExprField ( `,` StructExprField ) * `,` ?
//! StructExprField :
//!     IDENTIFIER ( `:` Expression ) ?
//! PathExpression :
//!     ( `crate` | `self` | `super` | `Self` | IDENTIFIER ) ( `::` ( `super` | `.ctor` | IDENTIFIER | GenericArgs ) ) *
//! CallExpression :
//!     Expression ( `.` IDENTIFIER ( `::` GenericArgs ) ? ) ? `(` CallParams ? `)`
//! CallParams :
//!     Expression ( `,` Expression ) * `,` ?
//! MacroCall :
//!     IDENTIFIER `!` `(` CallParams ? `)`
//! FieldExpression :
//!     Expression `.` ( IDENTIFIER | TUPLE_INDEX )
//! ArrayRefExpression :
//!     Expression `[` Expression `]`
//! TryExpression :
//!     Expression `?`
//! RangeExpression :
//!     Expression ( `..` | `..=` ) Expression
//! BorrowExpression :
//!     ( `&` | `&&` ) Expression
//! DereferenceExpression :
//!     `*` Expression
//! NegationExpression :
//!     `-` Expression
//!   | `!` Expression
//! ArithmeticOrLogicalExpression :
//!     Expression `+` Expression
//!   | Expression `-` Expression
//!   | Expression `*` Expression
//!   | Expression `/` Expression
//!   | Expression `%` Expression
//!   | Expression `&` Expression
//!   | Expression `|` Expression
//!   | Expression `^` Expression
//!   | Expression `<<` Expression
//!   | Expression `>>` Expression
//! ComparisonExpression :
//!     Expression `==` Expression
//!   | Expression `!=` Expression
//!   | Expression `>` Expression
//!   | Expression `<` Expression
//!   | Expression `>=` Expression
//!   | Expression `<=` Expression
//! LazyBooleanExpression :
//!     Expression `||` Expression
//!   | Expression `&&` Expression
//! TypeCastExpression :
//!     Expression `as` TypeNoBounds
//! AssignmentExpression :
//!     Expression `=` Expression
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
//!
//! 演算子の優先順位は、低い順に次のようになる。`=`と`+=`などは右から、比較と`+`などは左から順に結び付く
//!
//! 1. `=` `+=` `-=` `*=` `/=` `%=` `&=` `|=` `^=` `<<=` `>>=`
//! 2. `..` `..=`
//! 3. `||`
//! 4. `&&`
//! 5. `==` `!=`
//! 6. `<` `<=` `>` `>=`
//! 7. `|`
//! 8. `^`
//! 9. `&`
//! 10. `<<` `>>`
//! 11. `+` `-`
//! 12. `*` `/` `%`
//! 13. `as`
//! 14. 前に付ける`-` `!` `&` `*`
//! 15. 後ろに付ける`?` `.` `( )` `[ ]`

use crate::embed::Text;
use crate::error::{Location, e0000, e0001, e0006, e0008, e0019};
use crate::program::assoc::assoc_name;
use crate::program::class::ImplKind;
use crate::program::object::OPERAND_PREFIX;
use crate::program::types::{Float, Numeric, RRType, RefKind, Type};
use crate::snippet::{macro_args, position, source_text};
use crate::syntax::ast::{
    BinaryOpKind, Builtin, FieldName, FormatKind, FormatSpec, Node, NodeKind, Path,
    ShortCircuitOpKind, UnaryOpKind,
};
use crate::syntax::builder::{
    new_array_node, new_array_ref_node, new_assign_node, new_binary_op_node, new_block_node,
    new_bool_node, new_builtin_call_node, new_call_value_node, new_cast_node, new_char_node,
    new_empty_node, new_field_node, new_float_node, new_function_call_node, new_let_node,
    new_method_call_node, new_num_node, new_path_node, new_range_node, new_repeat_node,
    new_semi_node, new_short_circuit_op_node, new_string_node, new_struct_expr_node, new_try_node,
    new_tuple_node, new_unary_op_node, new_unit_node, new_variable_node,
};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::Token;
use crate::syntax::token::{Delimiter, LiteralKind, TokenKind};
use std::rc::Rc;

impl<'a> Parser<'a> {
    pub(super) fn parse_expr(&mut self) -> Node<'a> {
        self.nested(|this| {
            if this.eat(TokenKind::Or) {
                this.parse_lambda_expr(true)
            } else if this.eat(TokenKind::OrOr) {
                this.parse_lambda_expr(false)
            } else {
                this.parse_assign()
            }
        })
    }

    /// 次にある演算子と、そのトークンの数。
    /// `Box<Box<i32>>`を解析できるように、`>`で始まる演算子は、字句解析では1文字ずつに分かれている
    fn peek_operator(&self) -> (&'a TokenKind, usize) {
        // `> =`のように、間に空白がある場合は、別の演算子になる
        let is_joined = |i: usize| {
            let [left, right] = [&self.tokens[i - 1], &self.tokens[i]];
            left.line == right.line && left.cur.end == right.cur.start
        };
        let kinds = [0, 1, 2].map(|i| {
            let token = self.tokens.get(self.idx + i)?;
            (self.idx + 1..=self.idx + i)
                .all(is_joined)
                .then_some(&token.kind)
        });
        match kinds {
            [
                Some(TokenKind::Gt),
                Some(TokenKind::Gt),
                Some(TokenKind::Assign),
            ] => (&TokenKind::ShrEq, 3),
            [Some(TokenKind::Gt), Some(TokenKind::Gt), _] => (&TokenKind::Shr, 2),
            [Some(TokenKind::Gt), Some(TokenKind::Assign), _] => (&TokenKind::Ge, 2),
            _ => (self.token_kind(), 1),
        }
    }

    fn parse_assign(&mut self) -> Node<'a> {
        let begin = self.idx;
        let lhs = self.parse_range();
        if self.eat(TokenKind::Assign) {
            forget_read(&lhs);
            let rhs = self.parse_expr();
            return self.new_assign(lhs, rhs, vec![], &self.tokens[begin..self.idx]);
        }

        let (operator, len) = self.peek_operator();
        let kind = match operator {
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
            _ => return lhs,
        };
        self.idx += len;
        forget_read(&lhs);
        // `a += b` -> `a = a + b`。どちらかの計算で変数の値が変わることがある場合は、`b`を先に計算する
        let begin_rhs = self.idx;
        let mut rhs = self.parse_expr();
        let rhs_token = &self.tokens[begin_rhs..self.idx];
        if !lhs.denotes_place() {
            e0019(self.at(begin..self.idx));
            return new_empty_node();
        }
        let mut stmts = vec![];
        let has_effects = !has_no_effects(&lhs);
        if has_effects || !has_no_effects(&rhs) {
            rhs = self.bind(rhs, &mut stmts);
        }
        let lhs = self.bind_operands(lhs, has_effects, &mut stmts);
        let value = new_binary_op_node(kind, lhs.clone(), rhs, rhs_token);
        self.new_assign(lhs, value, stmts, &self.tokens[begin..self.idx])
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
        let obj = self.declare_local(
            format!("{OPERAND_PREFIX}{}", crate::seq!()),
            RRType::new(Type::Unknown),
            true,
        );
        stmts.push(new_let_node(Rc::clone(&obj), Some(node), token));
        new_variable_node(&obj, token)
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

    /// `begin..end`か`begin..=end`。それ以外の場合は、`||`より優先順位の高い式
    fn parse_range(&mut self) -> Node<'a> {
        let begin_idx = self.idx;
        let is_operator =
            |kind: &TokenKind| matches!(kind, TokenKind::DotDot | TokenKind::DotDotEq);
        let begin = if is_operator(self.token_kind()) {
            e0000(self.here(), "the start of the range is missing");
            new_empty_node()
        } else {
            self.parse_logical_or()
        };
        if !is_operator(self.token_kind()) {
            return begin;
        }
        let is_inclusive = self.check(TokenKind::DotDotEq);
        self.bump();
        let is_end = matches!(
            self.token_kind(),
            TokenKind::CloseDelim(_) | TokenKind::Comma | TokenKind::Semi | TokenKind::Eof
        ) || self.check(TokenKind::OpenDelim(Delimiter::Brace))
            && !self.allow_struct_expr;
        if is_end {
            e0000(self.prev(), "the end of the range is missing");
            return new_empty_node();
        }
        let end = self.parse_logical_or();
        new_range_node(begin, end, is_inclusive, &self.tokens[begin_idx..self.idx])
    }

    fn parse_logical_or(&mut self) -> Node<'a> {
        let begin = self.idx;
        let mut node = self.parse_logical_and();
        while self.eat(TokenKind::OrOr) {
            let rhs = self.nested(Self::parse_logical_and);
            self.grow();
            node = new_short_circuit_op_node(
                ShortCircuitOpKind::Or,
                node,
                rhs,
                &self.tokens[begin..self.idx],
            );
        }
        node
    }

    fn parse_logical_and(&mut self) -> Node<'a> {
        let begin = self.idx;
        let node = self.parse_binary_op(0);
        if self.eat(TokenKind::AndAnd) {
            if self.check(TokenKind::Keyword(Keyword::Let)) {
                self.report_let_chain();
                return node;
            }
            let rhs = self.nested(Self::parse_logical_and);
            return new_short_circuit_op_node(
                ShortCircuitOpKind::And,
                node,
                rhs,
                &self.tokens[begin..self.idx],
            );
        }
        node
    }

    /// 優先順位が`min_precedence`以上の二項演算子でつながった式。左から順に結び付く
    pub(super) fn parse_binary_op(&mut self, min_precedence: u8) -> Node<'a> {
        let begin = self.idx;
        let mut node = self.parse_cast();
        loop {
            let (operator, len) = self.peek_operator();
            // 優先順位が大きいほど、先に結び付く
            let (kind, precedence) = match operator {
                TokenKind::EqEq => (BinaryOpKind::Eq, 0),
                TokenKind::Ne => (BinaryOpKind::Ne, 0),
                TokenKind::Lt => (BinaryOpKind::Lt, 1),
                TokenKind::Le => (BinaryOpKind::Le, 1),
                TokenKind::Gt => (BinaryOpKind::Gt, 1),
                TokenKind::Ge => (BinaryOpKind::Ge, 1),
                TokenKind::Or => (BinaryOpKind::BitOr, 2),
                TokenKind::Caret => (BinaryOpKind::BitXor, 3),
                TokenKind::And => (BinaryOpKind::BitAnd, 4),
                TokenKind::Shl => (BinaryOpKind::Shl, 5),
                TokenKind::Shr => (BinaryOpKind::Shr, 5),
                TokenKind::Plus => (BinaryOpKind::Add, 6),
                TokenKind::Minus => (BinaryOpKind::Sub, 6),
                TokenKind::Star => (BinaryOpKind::Mul, 7),
                TokenKind::Slash => (BinaryOpKind::Div, 7),
                TokenKind::Percent => (BinaryOpKind::Rem, 7),
                _ => return node,
            };
            if precedence < min_precedence {
                return node;
            }
            self.idx += len;
            let rhs = self.nested(|this| this.parse_binary_op(precedence + 1));
            self.grow();
            node = new_binary_op_node(kind, node, rhs, &self.tokens[begin..self.idx]);
        }
    }

    fn parse_cast(&mut self) -> Node<'a> {
        let begin = self.idx;
        let mut node = self.parse_unary();
        while self.eat_keyword(Keyword::As) {
            if let Some(ty) = self.inferred_type() {
                self.grow();
                node = new_cast_node(ty, node, &self.tokens[begin..self.idx]);
            } else {
                self.bump();
            }
        }
        node
    }

    fn parse_unary(&mut self) -> Node<'a> {
        let begin = self.idx;
        let kind = match self.token_kind() {
            TokenKind::Minus => UnaryOpKind::Neg,
            TokenKind::Not => UnaryOpKind::Not,
            TokenKind::And => UnaryOpKind::Ref(RefKind::Shared),
            TokenKind::Star => UnaryOpKind::Deref,
            _ => return self.parse_postfix(),
        };
        self.bump();
        let kind = match kind {
            UnaryOpKind::Ref(_) => UnaryOpKind::Ref(self.parse_ref_kind()),
            kind => kind,
        };
        let expr = self.nested(Self::parse_unary);
        let token = &self.tokens[begin..self.idx];
        match expr.kind {
            // `i32`などの最小値を表せるように、負のリテラルとして扱う
            NodeKind::Integer { ty, num }
                if kind == UnaryOpKind::Neg
                    && let Type::Numeric(ty) = ty.get_type() =>
            {
                new_num_node(ty, -num, token)
            }
            _ => new_unary_op_node(kind, expr, token),
        }
    }

    /// フィールド、メソッド呼び出し、添字、`?`
    fn parse_postfix(&mut self) -> Node<'a> {
        let term = self.idx;
        let mut node = self.parse_term();
        loop {
            let begin = self.idx;
            // 字句解析では、`.ctor`は1つのトークンになる
            let is_ctor = self.eat_keyword(Keyword::Ctor);
            let name_idx = begin + !is_ctor as usize;
            node = if is_ctor || self.eat(TokenKind::Dot) {
                let ident = if is_ctor {
                    "ctor".to_string()
                } else {
                    self.expect_ident()
                };
                // `t.0(..)`は、メソッドではなく、フィールドの値の呼び出しになる
                if ident.starts_with(|c: char| c.is_ascii_digit()) {
                    node = new_field_node(node, ident, &self.tokens[begin + 1..self.idx]);
                    self.grow();
                    continue;
                }
                let generics = self.eat(TokenKind::PathSep).then(|| {
                    if !self.check(TokenKind::Lt) {
                        e0001(self.here(), TokenKind::Lt);
                        return vec![];
                    }
                    self.parse_inferred_type_arguments()
                });
                if generics.is_some() {
                    self.expect(TokenKind::OpenDelim(Delimiter::Parenthesis));
                }
                if generics.is_some() || self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
                    let args = self.parse_args();
                    new_method_call_node(
                        node,
                        ident,
                        generics,
                        args,
                        &self.current_mod,
                        &self.tokens[name_idx..self.idx],
                    )
                } else {
                    new_field_node(node, ident, &self.tokens[name_idx..self.idx])
                }
            } else if self.eat(TokenKind::OpenDelim(Delimiter::Bracket)) {
                let idx = self.with_struct_expr(true, Self::parse_expr);
                self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
                new_array_ref_node(node, idx, &self.tokens[begin..self.idx])
            } else if self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
                let args = self.parse_args();
                let path = match &node.kind {
                    NodeKind::Variable { obj } => Some(self.path(vec![obj.borrow().name.clone()])),
                    _ => None,
                };
                new_call_value_node(node, path, args, &self.tokens[term..self.idx])
            } else if self.eat(TokenKind::Question) {
                new_try_node(
                    node,
                    self.current_fn().rettype.clone(),
                    &self.tokens[term..self.idx],
                )
            } else {
                return node;
            };
            self.grow();
        }
    }

    /// 開き括弧より後ろの、`,`で区切られた式の並び
    fn parse_args(&mut self) -> Vec<Node<'a>> {
        let delim = Delimiter::Parenthesis;
        self.with_struct_expr(true, |this| {
            let mut args = vec![];
            while !this.eat_close(delim) {
                args.push(this.parse_expr());
                if !this.eat(TokenKind::Comma) && !this.check(TokenKind::CloseDelim(delim)) {
                    e0008(this.here(), TokenKind::CloseDelim(delim));
                    this.close_delimiter(delim);
                    break;
                }
            }
            args
        })
    }

    /// 次にあるのが、値やパターンを省略したフィールドか。`offset`は、名前までのトークンの数
    pub(super) fn is_field_shorthand(&self, offset: usize) -> bool {
        let next = self.tokens.get(self.idx + offset + 1);
        matches!(
            next.map(|token| &token.kind),
            Some(TokenKind::Comma | TokenKind::CloseDelim(Delimiter::Brace))
        )
    }

    /// `x:`か、`x`だけを書いたフィールドの、名前と`:`を読む。`x`だけの場合は、名前も読まない
    pub(super) fn parse_field_name(&mut self) -> Option<FieldName<'a>> {
        let field = FieldName {
            name: match self.token_kind() {
                TokenKind::Identifier(name) if name != "_" => name.clone(),
                _ => return None,
            },
            token: &self.tokens[self.idx..=self.idx],
        };
        if !self.is_field_shorthand(0) {
            if self.tokens[self.idx + 1].kind != TokenKind::Colon {
                return None;
            }
            self.idx += 2;
        }
        Some(field)
    }

    /// 開き括弧より後ろの、構造体のフィールドの名前と値
    fn parse_struct_fields(&mut self) -> (Vec<FieldName<'a>>, Vec<Node<'a>>) {
        let delim = Delimiter::Brace;
        self.with_struct_expr(true, |this| {
            let (mut names, mut values) = (vec![], vec![]);
            while !this.eat_close(delim) {
                let Some(name) = this.parse_field_name() else {
                    e0000(this.here(), "expected the name of a field");
                    this.here()
                        .help("write the name of the field before the value: `name: value`");
                    this.close_delimiter(delim);
                    break;
                };
                names.push(name);
                values.push(this.parse_expr());
                if !this.eat(TokenKind::Comma) && !this.check(TokenKind::CloseDelim(delim)) {
                    e0008(this.here(), TokenKind::CloseDelim(delim));
                    this.close_delimiter(delim);
                    break;
                }
            }
            (names, values)
        })
    }

    /// `[a, b, c]`か`[value; 3]`の、`[`より後ろ
    fn parse_array(&mut self) -> Node<'a> {
        let begin = self.idx - 1;
        let delim = Delimiter::Bracket;
        self.with_struct_expr(true, |this| {
            let mut items = vec![];
            while !this.eat_close(delim) {
                let item = this.parse_expr();
                if items.is_empty() && this.eat(TokenKind::Semi) {
                    let len = this.parse_array_len();
                    return new_repeat_node(item, len, &this.tokens[begin..this.idx]);
                }
                items.push(item);
                if !this.eat(TokenKind::Comma) && !this.check(TokenKind::CloseDelim(delim)) {
                    e0008(this.here(), TokenKind::CloseDelim(delim));
                    this.close_delimiter(delim);
                    break;
                }
            }
            new_array_node(items, &this.tokens[begin..this.idx])
        })
    }

    /// `(a)`か、タプルの`(a, b)`の、`(`より後ろ
    fn parse_parentheses(&mut self) -> Node<'a> {
        let begin = self.idx - 1;
        let delim = Delimiter::Parenthesis;
        self.with_struct_expr(true, |this| {
            let first = this.parse_expr();
            if !this.check(TokenKind::Comma) {
                this.expect(TokenKind::CloseDelim(delim));
                return first;
            }
            let mut items = vec![first];
            while this.eat(TokenKind::Comma) && !this.check(TokenKind::CloseDelim(delim)) {
                items.push(this.parse_expr());
            }
            if !this.eat_close(delim) {
                e0008(this.here(), TokenKind::CloseDelim(delim));
                this.close_delimiter(delim);
            }
            this.check_tuple_len(begin, items.len());
            new_tuple_node(items, &this.tokens[begin..this.idx])
        })
    }

    fn parse_term(&mut self) -> Node<'a> {
        if let Some(block) = self.parsed_block.take() {
            self.idx = block.end;
            self.height = self.height.max(block.height);
            return block.node;
        }
        let begin = self.idx;
        if self.eat_unit() {
            return new_unit_node(&self.tokens[begin..self.idx]);
        }
        let kind = self.token_kind();
        self.bump();
        match kind {
            TokenKind::OpenDelim(Delimiter::Parenthesis) => self.parse_parentheses(),
            TokenKind::OpenDelim(Delimiter::Bracket) => self.parse_array(),
            TokenKind::OpenDelim(Delimiter::Brace)
            | TokenKind::Label(_)
            | TokenKind::Keyword(
                Keyword::If | Keyword::Match | Keyword::For | Keyword::Loop | Keyword::While,
            ) => {
                self.idx = begin;
                self.parse_expr_with_block().unwrap()
            }
            TokenKind::Literal(lit) => self.parse_lit(lit),
            TokenKind::Identifier(name) if self.check(TokenKind::Not) => {
                self.parse_macro_call(name)
            }
            // `I::Item::f(..)`
            TokenKind::Identifier(name)
                if self.type_params.iter().any(|param| param.name == *name)
                    && self.eat_assoc_segment() =>
            {
                let item = self.expect_ident();
                let base = self.assoc_type(name, &item, begin);
                self.parse_path_expr(Path {
                    base: Some(base),
                    ..self.path(vec![assoc_name(name, &item)])
                })
            }
            TokenKind::Identifier(_)
            | TokenKind::Keyword(Keyword::Crate | Keyword::SelfLower | Keyword::Super) => {
                self.parse_path_expr(self.path(vec![kind.to_string()]))
            }
            TokenKind::Keyword(Keyword::SelfUpper) => {
                match self.self_type().map(|im| (im.kind, im.path.clone())) {
                    // `Self::Item::f(..)`
                    Some((ImplKind::Trait | ImplKind::TraitDef, _)) if self.eat_assoc_segment() => {
                        let base = self.self_assoc_type();
                        self.parse_path_expr(Path {
                            base: Some(base),
                            ..self.path(vec!["Self".to_string()])
                        })
                    }
                    Some((_, path)) => self.parse_path_expr(path),
                    None => new_empty_node(),
                }
            }
            // `i32::f(..)`
            TokenKind::Type(ty) if self.check(TokenKind::PathSep) => self.parse_path_expr(Path {
                base: Some(RRType::new(ty.clone())),
                ..self.path(vec![ty.to_string()])
            }),
            TokenKind::Keyword(Keyword::True) => new_bool_node(true, &self.tokens[begin..self.idx]),
            TokenKind::Keyword(Keyword::False) => {
                new_bool_node(false, &self.tokens[begin..self.idx])
            }
            _ => {
                e0006(self.at(begin..=begin));
                new_empty_node()
            }
        }
    }

    /// `println!(..)`など。`name`は既に読んでいる
    fn parse_macro_call(&mut self, name: &str) -> Node<'a> {
        let begin = self.idx - 1;
        self.expect(TokenKind::Not);
        let kind = Builtin::from_name(name);
        if kind.is_none() {
            e0000(
                self.at(begin..=begin),
                &format!("cannot find macro `{name}` in this scope"),
            );
            if name == "vec" {
                self.at(begin..=begin)
                    .help("use `Vec::from([..])` or `Vec::new()`");
            }
            if self.eat(TokenKind::OpenDelim(Delimiter::Bracket)) {
                self.parse_array();
                return new_empty_node();
            }
        }
        self.expect(TokenKind::OpenDelim(Delimiter::Parenthesis));
        let args = self.parse_args();
        let mut stmts = vec![];
        let args = match kind {
            Some(Builtin::Print | Builtin::Eprint | Builtin::Format) if args.is_empty() => {
                let message = "requires at least a format string argument";
                e0000(self.at(begin..self.idx), message);
                args
            }
            Some(Builtin::Dbg) => return self.expand_dbg(args, begin),
            Some(
                Builtin::Print
                | Builtin::Println
                | Builtin::Eprint
                | Builtin::Eprintln
                | Builtin::Format
                | Builtin::Panic,
            ) => self.expand_format(args, begin, &mut stmts),
            Some(kind @ (Builtin::IncludeBytes | Builtin::IncludeDir | Builtin::IncludeStr)) => {
                self.expand_include(kind, &args, begin)
            }
            _ => args,
        };
        let token = &self.tokens[begin..self.idx];
        let node = kind.map_or(new_empty_node(), |kind| {
            new_builtin_call_node(kind, args, token)
        });
        if stmts.is_empty() {
            return node;
        }
        stmts.push(node);
        new_block_node(stmts, token)
    }

    /// `dbg!(f())`を、`{ let x = f(); eprintln!("[main.ad:2:5] f() = {:#?}", x); x }`に置き換える
    fn expand_dbg(&mut self, mut args: Vec<Node<'a>>, begin: usize) -> Node<'a> {
        let token = &self.tokens[begin..self.idx];
        let arg = args.pop().filter(|_| args.is_empty());
        let Some(arg) = arg else {
            let message = "`dbg!` takes 1 argument, the value to show";
            e0000(Location::new(&self.errors, token), message);
            return new_empty_node();
        };
        let (position, expr) = (position(token), source_text(macro_args(token)));
        let label = new_string_node(&format!("[{position}] {expr} = "), arg.token);
        let mut stmts = vec![];
        let value = self.bind(arg, &mut stmts);
        let spec = FormatSpec {
            kind: FormatKind::Debug,
            is_alternate: true,
            ..FormatSpec::default()
        };
        let shown =
            new_builtin_call_node(Builtin::Formatted(spec), vec![value.clone()], value.token);
        let write = new_builtin_call_node(Builtin::Eprintln, vec![label, shown], token);
        stmts.extend([new_semi_node(write, token), value]);
        new_block_node(stmts, token)
    }

    /// `include_str!`などのファイルを読み込んで、引数のパスを、文字列リテラルか、リソースの中の位置に置き換える
    fn expand_include(&mut self, kind: Builtin, args: &[Node<'a>], begin: usize) -> Vec<Node<'a>> {
        let [
            Node {
                kind: NodeKind::String { str: path, .. },
                token,
                ..
            },
        ] = args
        else {
            let message = "the argument must be a string literal, which is the path of the file";
            e0000(self.at(begin..self.idx), message);
            return vec![];
        };
        let source = &self.source.file.path;
        let new_start_node = |start: i32| new_num_node(Numeric::I32, start.into(), token);
        let node = match kind {
            Builtin::IncludeBytes => self.embedder.bytes(source, path).map(new_start_node),
            Builtin::IncludeDir => self.embedder.dir(source, path).map(new_start_node),
            _ => self.embedder.text(source, path).map(|text| match text {
                Text::Literal(text) => new_string_node(&text, token),
                Text::Resource(start) => new_start_node(start),
            }),
        };
        match node {
            Ok(node) => vec![node],
            Err(error) => {
                let at = Location::new(&self.errors, token);
                e0000(at, &error.message);
                if let Some(help) = &error.help {
                    at.help(help);
                }
                vec![]
            }
        }
    }

    pub(super) fn parse_lit(&mut self, kind: &LiteralKind) -> Node<'a> {
        let begin = self.idx - 1;
        match kind {
            LiteralKind::Char(c) => new_char_node(*c, &self.tokens[begin..self.idx]),
            LiteralKind::String(s) => new_string_node(s, &self.tokens[begin..self.idx]),
            LiteralKind::Integer(i) => {
                if let Some(ty) = self.eat_float_suffix() {
                    return new_float_node(
                        Type::Float(ty),
                        &i.to_string(),
                        &self.tokens[begin..self.idx],
                    );
                }
                let suffix = Numeric::ALL
                    .into_iter()
                    .find(|ty| self.eat(TokenKind::Type(Type::Numeric(*ty))));
                new_num_node(
                    suffix.unwrap_or(Numeric::Integer),
                    *i,
                    &self.tokens[begin..self.idx],
                )
            }
            LiteralKind::Float(s) => {
                let ty = self.eat_float_suffix().unwrap_or(Float::F);
                new_float_node(Type::Float(ty), s, &self.tokens[begin..self.idx])
            }
        }
    }

    fn eat_float_suffix(&mut self) -> Option<Float> {
        [Float::F32, Float::F64]
            .into_iter()
            .find(|ty| self.eat(TokenKind::Type(Type::Float(ty.clone()))))
    }

    /// 名前やパスで始まる式。`path`は、既に読んだ部分
    fn parse_path_expr(&mut self, path: Path) -> Node<'a> {
        let begin = self.idx - 1;
        let mut path = self.parse_path_rest(path, true);
        let path_end = self.idx;
        if path.base.is_none()
            && path.segments.len() > 1
            && let Some(param) = self
                .type_params
                .iter()
                .find(|param| param.name == path.segments[0])
        {
            path.base = Some(RRType::new(Type::Param(param.clone())));
        }
        if self.allow_struct_expr && self.eat(TokenKind::OpenDelim(Delimiter::Brace)) {
            // struct expression
            let name = path.name().to_string();
            let args = path.generics_from_end(0).cloned().unwrap_or_default();
            let ty = match &path.base {
                // `Self { .. }`
                Some(base) if path.segments.len() == 1 => base.clone(),
                _ => self.named_type(path.clone(), args, true, &self.tokens[begin..path_end]),
            };
            let (names, values) = self.parse_struct_fields();
            let obj = self.declare_local(format!("{}:{}", name, crate::seq!()), ty, false);
            obj.borrow_mut().assigned = true;
            new_struct_expr_node(obj, path, names, values, &self.tokens[begin..self.idx])
        } else if let [name] = &path.segments[..]
            && path.generics.is_empty()
            && let Some(obj) = self.find_variable(name)
        {
            // local variable or parameter
            new_variable_node(&obj, &self.tokens[begin..self.idx])
        } else if self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
            // function
            let args = self.parse_args();
            new_function_call_node(path, args, &self.tokens[begin..self.idx])
        } else {
            new_path_node(path, &self.tokens[begin..self.idx])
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
        NodeKind::Struct { values, .. }
        | NodeKind::Array { items: values, .. }
        | NodeKind::Tuple { items: values } => values.iter().all(has_no_effects),
        _ => false,
    }
}
