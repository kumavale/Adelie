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
//!     PathExpression ( `(` CallParams ? `)` ) ? `{` StructExprFields ? `}`
//! StructExprFields :
//!     StructExprField ( `,` StructExprField ) * ( `,` StructBase | `,` ? )
//!   | StructBase
//! StructBase :
//!     `..` Expression
//! StructExprField :
//!     IDENTIFIER ( `:` Expression ) ?
//! PathExpression :
//!     ( `crate` | `self` | `super` | `Self` | IDENTIFIER ) ( `::` ( `super` | IDENTIFIER | GenericArgs ) ) *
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
//!     Expression ( `..<` | `..<=` ) Expression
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
//! ```
//!
//! 演算子の優先順位は、低い順に次のようになる。`=`と`+=`などは右から、比較と`+`などは左から順に結び付く
//!
//! 1. `=` `+=` `-=` `*=` `/=` `%=` `&=` `|=` `^=` `<<=` `>>=`
//! 2. `..<` `..<=`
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
use crate::error::{Code, Location, expected, expected_comma_or, expected_token, report_error};
use crate::program::assoc::assoc_name;
use crate::program::class::ImplKind;
use crate::program::types::{Float, Numeric, RRType, RefKind, Type};
use crate::snippet::{macro_args, position, source_text};
use crate::syntax::ast::{
    Args, BUILTINS, BinaryOpKind, Builtin, FieldName, FormatKind, FormatSpec, INDEX_FROM_METHOD,
    INDEX_RANGE_METHOD, Node, NodeKind, Path, ShortCircuitOpKind, UnaryOpKind,
};
use crate::syntax::builder::{
    new_array_node, new_array_ref_node, new_binary_op_node, new_block_node, new_bool_node,
    new_builtin_call_node, new_call_value_node, new_cast_node, new_char_node, new_empty_node,
    new_field_node, new_float_node, new_function_call_node, new_matches_node, new_method_call_node,
    new_num_node, new_path_node, new_range_node, new_repeat_node, new_semi_node,
    new_short_circuit_op_node, new_string_node, new_struct_expr_node, new_try_node, new_tuple_node,
    new_unary_op_node, new_unit_node, new_variable_node,
};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::Parser;
use crate::syntax::token::{Delimiter, LiteralKind, Primitive, TokenKind};
use crate::utils::similar;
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

    /// 式。`v[a..<b]`の`a`のように、後ろに範囲の記号がある場合は、その前まで
    fn parse_expr_before_range(&mut self) -> Node<'a> {
        if self.check(TokenKind::Or) || self.check(TokenKind::OrOr) {
            return self.parse_expr();
        }
        self.nested(|this| {
            let begin = this.idx;
            let node = this.parse_logical_or();
            if this.is_range_operator() {
                node
            } else {
                this.parse_assign_rest(begin, node)
            }
        })
    }

    /// 次にある演算子と、そのトークンの数。
    /// `Box<Box<i32>>`を解析できるように、`>`で始まる演算子は、字句解析では1文字ずつに分かれている
    pub(super) fn peek_operator(&self) -> (&'a TokenKind, usize) {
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

    /// `begin`から始まる、`||`より優先順位の高い式`node`から続く式
    pub(super) fn parse_expr_rest(&mut self, begin: usize, node: Node<'a>) -> Node<'a> {
        let node = self.parse_logical_or_rest(begin, node);
        let node = self.parse_range_rest(begin, node);
        self.parse_assign_rest(begin, node)
    }

    /// `begin..<end`か`begin..<=end`。それ以外の場合は、`||`より優先順位の高い式
    pub(super) fn parse_range(&mut self) -> Node<'a> {
        let begin_idx = self.idx;
        let begin = if self.is_range_operator() {
            report_error(
                self.here(),
                Code::UnexpectedToken,
                "the start of the range is missing",
            );
            new_empty_node()
        } else {
            self.parse_logical_or()
        };
        self.parse_range_rest(begin_idx, begin)
    }

    /// `begin`の後ろの、`..<`か`..<=`
    fn parse_range_rest(&mut self, begin_idx: usize, begin: Node<'a>) -> Node<'a> {
        if !self.is_range_operator() {
            return begin;
        }
        let operator = self.idx;
        self.bump();
        let is_end = matches!(
            self.token_kind(),
            TokenKind::CloseDelim(_) | TokenKind::Comma | TokenKind::Semi | TokenKind::Eof
        ) || self.check(TokenKind::OpenDelim(Delimiter::Brace))
            && !self.allow_struct_expr;
        if is_end {
            report_error(
                self.prev(),
                Code::UnexpectedToken,
                "the end of the range is missing",
            );
            return new_empty_node();
        }
        let is_inclusive = self.is_inclusive_range(operator);
        let end = self.parse_logical_or();
        new_range_node(begin, end, is_inclusive, &self.tokens[begin_idx..self.idx])
    }

    fn parse_logical_or(&mut self) -> Node<'a> {
        let begin = self.idx;
        let node = self.parse_logical_and();
        self.parse_logical_or_rest(begin, node)
    }

    /// `node`の後ろの`||`
    fn parse_logical_or_rest(&mut self, begin: usize, mut node: Node<'a>) -> Node<'a> {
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
            if self.eat_postfix_operator() || self.eat_other_binary() {
                continue;
            }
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
            self.eat_strict_equality();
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
        if self.eat_prefix_operator() {
            return self.nested(Self::parse_unary);
        }
        let begin = self.idx;
        let kind = match self.token_kind() {
            TokenKind::Minus => UnaryOpKind::Neg,
            TokenKind::Not => UnaryOpKind::Not,
            TokenKind::And | TokenKind::AndAnd => UnaryOpKind::Ref(RefKind::Shared),
            TokenKind::Star => UnaryOpKind::Deref,
            _ => return self.parse_postfix(),
        };
        // `&&x`は、`&(&x)`と同じ
        let is_double = self.check(TokenKind::AndAnd);
        self.bump();
        let kind = match kind {
            UnaryOpKind::Ref(_) => UnaryOpKind::Ref(self.parse_ref_kind()),
            kind => kind,
        };
        let expr = self.nested(Self::parse_unary);
        let token = &self.tokens[begin..self.idx];
        if kind == UnaryOpKind::Ref(RefKind::Mut) && expr.is_range_index() {
            let at = self.at(begin..self.idx);
            report_error(
                at,
                Code::InvalidSlice,
                "a slice cannot be changed, so there is no `&mut` reference to it",
            );
            at.help("use `&mut v` and the indexes to change the values");
            return new_empty_node();
        }
        if is_double {
            let inner = new_unary_op_node(kind, expr, token);
            return new_unary_op_node(UnaryOpKind::Ref(RefKind::Shared), inner, token);
        }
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
            node = if is_ctor || self.eat(TokenKind::Dot) || self.eat_member_arrow() {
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
                        expected_token(self.here(), TokenKind::Lt);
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
                self.with_struct_expr(true, |this| this.parse_index(node, begin))
            } else if self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
                let args = self.parse_args();
                let path = match &node.kind {
                    NodeKind::Variable { obj } => Some(self.path(vec![obj.borrow().name.clone()])),
                    _ => None,
                };
                new_call_value_node(node, path, args, &self.tokens[term..self.idx])
            } else if let Some(node) = self.parse_other_question() {
                return node;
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

    /// `node`の後ろの、`[1]`や`[1..<3]`の、`[`より後ろ。`begin`は`[`の位置
    fn parse_index(&mut self, node: Node<'a>, begin: usize) -> Node<'a> {
        let start = if self.is_range_operator() {
            None
        } else {
            let start = self.idx;
            let mut idx = self.parse_expr_before_range();
            if self.check(TokenKind::Comma) {
                // `grid[x, y]`は、`grid[(x, y)]`と同じ
                let mut items = vec![idx];
                while self.eat(TokenKind::Comma) {
                    items.push(self.parse_expr());
                }
                self.check_tuple_len(start, items.len());
                idx = new_tuple_node(items, &self.tokens[start..self.idx]);
            }
            if !self.is_range_operator() {
                self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
                return new_array_ref_node(node, idx, &self.tokens[begin..self.idx]);
            }
            Some(idx)
        };
        let operator = self.idx;
        self.bump();
        if self.check(TokenKind::CloseDelim(Delimiter::Bracket)) {
            self.bump();
            let token = &self.tokens[begin..self.idx];
            if self.tokens[operator].kind != TokenKind::DotDot {
                let at = self.at(operator..=operator);
                report_error(at, Code::UnexpectedToken, "the end of the range is missing");
                at.help("write `..` for the values until the last one");
            }
            let start = start.unwrap_or_else(|| new_num_node(Numeric::I32, 0, token));
            let name = INDEX_FROM_METHOD.to_string();
            return new_method_call_node(node, name, None, vec![start].into(), &[], token);
        }
        let is_inclusive = self.is_inclusive_range(operator);
        let end = self.parse_logical_or();
        self.expect(TokenKind::CloseDelim(Delimiter::Bracket));
        let token = &self.tokens[begin..self.idx];
        let start = start.unwrap_or_else(|| new_num_node(Numeric::I32, 0, token));
        let args = vec![start, end, new_bool_node(is_inclusive, token)];
        let name = INDEX_RANGE_METHOD.to_string();
        new_method_call_node(node, name, None, args.into(), &[], token)
    }

    /// 開き括弧より後ろの、`,`で区切られた引数の並び
    fn parse_args(&mut self) -> Args<'a> {
        let delim = Delimiter::Parenthesis;
        self.with_struct_expr(true, |this| {
            let mut args = Args::default();
            while !this.eat_close(delim) {
                let mut name = this.parse_arg_name();
                let mut value = this.parse_value();
                if name.is_none() {
                    (name, value) = this.check_assigned_arg(value);
                }
                if let (None, Some(last)) = (&name, args.names.last()) {
                    let at = Location::new(&this.errors, value.token);
                    report_error(
                        at,
                        Code::WrongNamedArgs,
                        "an argument without a name cannot follow an argument with one",
                    );
                    at.help(&format!(
                        "write the name of its parameter too, or move it before `{}`",
                        last.name
                    ));
                } else {
                    args.values.push(value);
                    args.names.extend(name);
                }
                if !this.eat(TokenKind::Comma) && !this.check(TokenKind::CloseDelim(delim)) {
                    expected_comma_or(this.here(), TokenKind::CloseDelim(delim));
                    this.close_delimiter(delim);
                    break;
                }
            }
            args
        })
    }

    /// `width: 3`の、`width:`の部分。.NETの仮引数の名前には、この言語の予約語もある
    fn parse_arg_name(&mut self) -> Option<FieldName<'a>> {
        let name = match self.token_kind() {
            TokenKind::Identifier(name) => name.clone(),
            TokenKind::Keyword(keyword) => keyword.to_string(),
            _ => return None,
        };
        if self.tokens[self.idx + 1].kind != TokenKind::Colon {
            return None;
        }
        let token = &self.tokens[self.idx..=self.idx];
        self.bump();
        self.bump();
        Some(FieldName { name, token })
    }

    /// `f(width = 3)`のように、変数ではない名前に代入する式を引数に書いた場合は、`width: 3`の書き方を案内する
    fn check_assigned_arg(&self, value: Node<'a>) -> (Option<FieldName<'a>>, Node<'a>) {
        let name = match &value.kind {
            NodeKind::Assign { lhs, .. } => match &lhs.kind {
                NodeKind::Path { path, .. } if path.segments.len() == 1 => FieldName {
                    name: path.name().to_string(),
                    token: lhs.token,
                },
                _ => return (None, value),
            },
            _ => return (None, value),
        };
        let at = Location::new(&self.errors, value.token);
        report_error(
            at,
            Code::OtherLanguageSyntax,
            "use `:` instead of `=` to pass an argument by name",
        );
        at.help(&format!("write `{}: ..`", name.name));
        (Some(name), value)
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
                TokenKind::Identifier(name) => name.clone(),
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

    /// 開き括弧より後ろの、構造体のフィールドの名前と値と、`..`の後ろの、残りのフィールドの値を持つ式
    #[allow(clippy::type_complexity)]
    fn parse_struct_fields(&mut self) -> (Vec<FieldName<'a>>, Vec<Node<'a>>, Option<Node<'a>>) {
        let delim = Delimiter::Brace;
        self.with_struct_expr(true, |this| {
            let (mut names, mut values) = (vec![], vec![]);
            while !this.eat_close(delim) {
                if this.eat(TokenKind::DotDot) {
                    let base = this.parse_struct_base();
                    return (names, values, base);
                }
                let Some(name) = this.parse_field_name() else {
                    report_error(
                        this.here(),
                        Code::UnexpectedToken,
                        "expected the name of a field",
                    );
                    this.here()
                        .help("write the name of the field before the value: `name: value`");
                    this.close_delimiter(delim);
                    break;
                };
                names.push(name);
                values.push(this.parse_expr());
                if !this.eat(TokenKind::Comma) && !this.check(TokenKind::CloseDelim(delim)) {
                    expected_comma_or(this.here(), TokenKind::CloseDelim(delim));
                    this.close_delimiter(delim);
                    break;
                }
            }
            (names, values, None)
        })
    }

    /// `Point { x: 1, ..base }`の、`..`より後ろ
    fn parse_struct_base(&mut self) -> Option<Node<'a>> {
        let delim = Delimiter::Brace;
        if self.check(TokenKind::CloseDelim(delim)) {
            report_error(
                self.prev(),
                Code::UnexpectedToken,
                "the value after `..` is missing",
            );
            self.prev()
                .help("write the value that the rest of the fields are taken from: `..value`");
            self.bump();
            return None;
        }
        let base = self.parse_expr();
        if !self.eat(TokenKind::CloseDelim(delim)) {
            let at = self.here();
            expected_comma_or(at, TokenKind::CloseDelim(delim));
            if self.check(TokenKind::Comma) {
                at.help("`..` must be at the end of the fields");
            }
            self.close_delimiter(delim);
        }
        Some(base)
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
                    expected_comma_or(this.here(), TokenKind::CloseDelim(delim));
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
        if self.eat_other_cast() {
            return self.nested(Self::parse_unary);
        }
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
                expected_comma_or(this.here(), TokenKind::CloseDelim(delim));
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
        self.eat_format_prefix();
        let begin = self.idx;
        if self.eat_unit() {
            return new_unit_node(&self.tokens[begin..self.idx]);
        }
        let kind = self.token_kind();
        self.bump();
        match kind {
            // C#の`new DateTime(..)`
            TokenKind::Identifier(name) if name == "new" && self.is_path_start() => {
                report_error(
                    self.prev(),
                    Code::OtherLanguageSyntax,
                    "`new` is not used to create an object",
                );
                self.prev()
                    .help("remove `new`, and write only the type and the arguments");
                self.nested(Self::parse_term)
            }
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
            TokenKind::Identifier(_) if self.check(TokenKind::Not) && self.eat_null_forgiving() => {
                new_empty_node()
            }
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
                base: Some(RRType::new((*ty).into())),
                ..self.path(vec![ty.to_string()])
            }),
            TokenKind::Keyword(Keyword::True) => new_bool_node(true, &self.tokens[begin..self.idx]),
            TokenKind::Keyword(Keyword::False) => {
                new_bool_node(false, &self.tokens[begin..self.idx])
            }
            TokenKind::Keyword(Keyword::Let) => {
                self.report_misplaced_let();
                new_empty_node()
            }
            _ => {
                let at = self.at(begin..=begin);
                expected(at, "an expression");
                if *kind == TokenKind::Underscore {
                    at.help(if self.check(TokenKind::Assign) {
                        "to ignore a value, write `let _ = ..`"
                    } else {
                        "`_` can be used only in a pattern or a type"
                    });
                }
                new_empty_node()
            }
        }
    }

    /// ない組み込み関数`name!(..)`を報告して、括弧の中を読み飛ばす。中には、式として正しくないものも書ける
    fn report_unknown_macro(&mut self, name: &str, begin: usize) {
        let at = self.at(begin..=begin);
        report_error(
            at,
            Code::NameNotFound,
            &format!("cannot find macro `{name}` in this scope"),
        );
        let names = BUILTINS.map(|(name, _)| name.to_string());
        match name {
            "vec" => at.help("use `Vec::from([..])` or `Vec::new()`"),
            "todo" | "unimplemented" | "unreachable" => at.help("use `panic!(..)` instead"),
            _ => {
                if let Some(similar) = similar(name, &names).first() {
                    at.help(&format!("there is a similar name: `{similar}!`"));
                }
            }
        }
        if let TokenKind::OpenDelim(delim) = self.token_kind() {
            self.bump();
            self.close_delimiter(*delim);
        }
    }

    /// `println!(..)`など。`name`は既に読んでいる
    fn parse_macro_call(&mut self, name: &str) -> Node<'a> {
        let begin = self.idx - 1;
        self.expect(TokenKind::Not);
        let kind = Builtin::from_name(name);
        if kind.is_none() {
            self.report_unknown_macro(name, begin);
            return new_empty_node();
        }
        self.expect(TokenKind::OpenDelim(Delimiter::Parenthesis));
        if kind == Some(Builtin::Matches) {
            return self.parse_matches(begin);
        }
        let Args {
            values: args,
            names,
        } = self.parse_args();
        if let Some(name) = names.first() {
            let at = Location::new(&self.errors, name.token);
            report_error(
                at,
                Code::InvalidMacroArgs,
                "the arguments of a macro cannot have names",
            );
            at.help(&format!("remove `{}:`", name.name));
        }
        let mut stmts = vec![];
        let args = match kind {
            Some(Builtin::Print | Builtin::Eprint | Builtin::Format) if args.is_empty() => {
                let message = "requires at least a format string argument";
                report_error(self.at(begin..self.idx), Code::InvalidMacroArgs, message);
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

    /// `matches!(value, pattern if guard)`の、`(`より後ろ。
    /// `match value { pattern if guard => true, _ => false }`に置き換える
    fn parse_matches(&mut self, begin: usize) -> Node<'a> {
        let delim = Delimiter::Parenthesis;
        let node = self.with_struct_expr(true, |this| {
            if this.check(TokenKind::CloseDelim(delim)) {
                let message = "`matches!` takes 2 arguments, the value and the pattern";
                report_error(this.here(), Code::InvalidMacroArgs, message);
                return None;
            }
            let value = this.parse_expr();
            let binding = this.eat(TokenKind::Comma) && !this.check(TokenKind::CloseDelim(delim));
            if !binding {
                report_error(
                    this.here(),
                    Code::InvalidMacroArgs,
                    "the pattern of `matches!` is missing",
                );
                this.here()
                    .help("write it after the value: `matches!(value, Some(_))`");
                return None;
            }
            let symbol_table = Rc::clone(&this.current_fn().symbol_table);
            symbol_table.borrow_mut().enter_scope();
            let pattern = this.parse_pattern(&[]);
            let guard = this.eat_keyword(Keyword::If).then(|| this.parse_expr());
            symbol_table.borrow_mut().leave_scope();
            let (pattern, _) = pattern?;
            this.eat(TokenKind::Comma);
            if !this.check(TokenKind::CloseDelim(delim)) {
                expected_comma_or(this.here(), TokenKind::CloseDelim(delim));
                return None;
            }
            Some((value, pattern, guard))
        });
        let Some((value, pattern, guard)) = node else {
            self.close_delimiter(delim);
            return new_empty_node();
        };
        self.bump();
        let token = &self.tokens[begin..self.idx];
        new_matches_node(value, pattern, guard, token)
    }

    /// `dbg!(f())`を、`{ let x = f(); eprintln!("[main.ad:2:5] f() = {:#?}", x); x }`に置き換える
    fn expand_dbg(&mut self, mut args: Vec<Node<'a>>, begin: usize) -> Node<'a> {
        let token = &self.tokens[begin..self.idx];
        let arg = args.pop().filter(|_| args.is_empty());
        let Some(arg) = arg else {
            let message = "`dbg!` takes 1 argument, the value to show";
            report_error(
                Location::new(&self.errors, token),
                Code::InvalidMacroArgs,
                message,
            );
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
            report_error(self.at(begin..self.idx), Code::InvalidMacroArgs, message);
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
                report_error(at, Code::FileNotLoaded, &error.message);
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
            LiteralKind::Byte(byte) => {
                let token = &self.tokens[begin..self.idx];
                new_num_node(Numeric::U8, i128::from(*byte), token)
            }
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
                    .find(|ty| self.eat_suffix(Primitive::Numeric(*ty)));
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
            .find(|ty| self.eat_suffix(Primitive::Float(*ty)))
    }

    /// `1u8`のように、数字のすぐ後ろに書いた型`ty`があれば進めて、`true`を返す
    fn eat_suffix(&mut self, ty: Primitive) -> bool {
        if !self.eat(TokenKind::Type(ty)) {
            return false;
        }
        if !self.is_joined(self.idx - 2) {
            report_error(
                self.prev(),
                Code::UnexpectedToken,
                &format!("a space is not allowed between a number and its type `{ty}`"),
            );
            self.prev()
                .help("write the type right after the number, such as `1u8`");
        }
        true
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
            self.parse_struct_expr(path, None, begin, path_end)
        } else if let [name] = &path.segments[..]
            && path.generics.is_empty()
            && let Some(obj) = self.find_variable(name)
        {
            // local variable or parameter
            new_variable_node(&obj, &self.tokens[begin..self.idx])
        } else if self.eat(TokenKind::OpenDelim(Delimiter::Parenthesis)) {
            // function
            let args = self.parse_args();
            if self.allow_struct_expr && self.is_struct_body(self.idx) {
                self.bump();
                return self.parse_struct_expr(path, Some(args), begin, path_end);
            }
            new_function_call_node(path, args, &self.tokens[begin..self.idx])
        } else {
            new_path_node(path, &self.tokens[begin..self.idx])
        }
    }

    /// `idx`番目から始まるのが、文のブロックではなく、`{ x: 1 }`のような、名前と値の並びか
    pub(super) fn is_struct_body(&self, idx: usize) -> bool {
        let kind = |offset: usize| self.tokens.get(idx + offset).map(|token| &token.kind);
        let is_name_end = |kind: Option<&TokenKind>| {
            matches!(
                kind,
                Some(TokenKind::Colon | TokenKind::Comma | TokenKind::CloseDelim(Delimiter::Brace))
            )
        };
        kind(0) == Some(&TokenKind::OpenDelim(Delimiter::Brace))
            && match kind(1) {
                Some(TokenKind::CloseDelim(Delimiter::Brace) | TokenKind::DotDot) => true,
                Some(TokenKind::Identifier(_)) => is_name_end(kind(2)),
                _ => false,
            }
    }

    /// `Point { x: 1 }`か`Button(owner) { Text: "OK" }`の、`{`より後ろ。`args`は、`( )`の中の引数。
    /// パスは、`begin`から`path_end`までのトークンにある
    fn parse_struct_expr(
        &mut self,
        path: Path,
        args: Option<Args<'a>>,
        begin: usize,
        path_end: usize,
    ) -> Node<'a> {
        let name = path.name().to_string();
        let generics = path.generics_from_end(0).cloned().unwrap_or_default();
        let ty = match &path.base {
            // `Self { .. }`
            Some(base) if path.segments.len() == 1 => base.clone(),
            _ => {
                let token = &self.tokens[begin..path_end];
                self.named_type(path.clone(), generics, true, token)
            }
        };
        let (names, mut values, base) = self.parse_struct_fields();
        let mut stmts = vec![];
        let base = base.map(|base| self.bind_base(base, &mut values, &mut stmts));
        let obj = self.declare_local(format!("{}:{}", name, crate::seq!()), ty, false);
        obj.borrow_mut().assigned = true;
        let token = &self.tokens[begin..self.idx];
        let node = new_struct_expr_node(obj, path, args, names, values, base, token);
        if stmts.is_empty() {
            return node;
        }
        stmts.push(node);
        new_block_node(stmts, token)
    }
}
