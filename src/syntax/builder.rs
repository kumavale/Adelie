//! 構文木のノードを作る関数

use crate::program::callee::{CalleeCell, Derefs};
use crate::program::object::Object;
use crate::program::types::{ArrayLen, FloatLit, Numeric, RRType, Type};
use crate::syntax::ast::{
    Args, BinaryOpKind, Builtin, FieldName, IterCall, Node, NodeKind, Path, ShortCircuitOpKind,
    StructBase, UnaryOpKind,
};
use crate::syntax::pattern::{Arm, MatchKind, Pattern, PatternKind};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

pub fn new_binary_op_node<'a>(
    kind: BinaryOpKind,
    lhs: Node<'a>,
    rhs: Node<'a>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::BinaryOp {
            kind,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
        },
        token,
    }
}

pub fn new_unary_op_node<'a>(kind: UnaryOpKind, expr: Node<'a>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::UnaryOp {
            kind,
            expr: Box::new(expr),
        },
        token,
    }
}

pub fn new_assign_node<'a>(lhs: Node<'a>, rhs: Node<'a>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Assign {
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
        },
        token,
    }
}

pub fn new_short_circuit_op_node<'a>(
    kind: ShortCircuitOpKind,
    lhs: Node<'a>,
    rhs: Node<'a>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::ShortCircuitOp {
            kind,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
        },
        token,
    }
}

pub fn new_if_node<'a>(
    cond: Node<'a>,
    then: Node<'a>,
    els: Option<Node<'a>>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::If {
            cond: Box::new(cond),
            then: Box::new(then),
            els: els.map(Box::new),
            result: RRType::new(Type::Unknown),
        },
        token,
    }
}

/// `matches!`を表す`match`
pub fn new_matches_node<'a>(
    value: Node<'a>,
    pattern: Pattern<'a>,
    guard: Option<Node<'a>>,
    token: &'a [Token],
) -> Node<'a> {
    let [then, els] = [true, false].map(|value| new_bool_node(value, token));
    let mut node = new_if_let_node(MatchKind::Matches, value, pattern, then, els, token);
    if let NodeKind::Match { arms, .. } = &mut node.kind {
        arms[0].guard = guard;
    }
    node
}

/// `if let`か`while let`を表す`match`。`pattern`に当てはまらない場合の値は`els`になる
pub fn new_if_let_node<'a>(
    kind: MatchKind,
    expr: Node<'a>,
    pattern: Pattern<'a>,
    then: Node<'a>,
    els: Node<'a>,
    token: &'a [Token],
) -> Node<'a> {
    let others = Pattern {
        kind: PatternKind::Wildcard,
        token: pattern.token,
    };
    let arms = vec![
        Arm {
            pattern,
            guard: None,
            body: then,
        },
        Arm {
            pattern: others,
            guard: None,
            body: els,
        },
    ];
    new_match_node(kind, expr, arms, token)
}

pub fn new_match_node<'a>(
    kind: MatchKind,
    expr: Node<'a>,
    arms: Vec<Arm<'a>>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::Match {
            kind,
            expr: Box::new(expr),
            ty: RRType::new(Type::Unknown),
            result: RRType::new(Type::Unknown),
            arms,
        },
        token,
    }
}

pub fn new_while_node<'a>(
    cond: Node<'a>,
    then: Node<'a>,
    loop_seq: usize,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::While {
            cond: Box::new(cond),
            then: Box::new(then),
            loop_seq,
        },
        token,
    }
}

pub fn new_loop_node<'a>(
    then: Node<'a>,
    loop_seq: usize,
    has_break: bool,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::Loop {
            then: Box::new(then),
            loop_seq,
            has_break,
        },
        token,
    }
}

pub fn new_for_node<'a>(
    iter: Node<'a>,
    pattern: Pattern<'a>,
    body: Node<'a>,
    loop_seq: usize,
    scope: &[String],
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::For {
            iter: Box::new(iter),
            call: IterCall {
                scope: Rc::from(scope),
                callee: CalleeCell::default(),
                derefs: Derefs::default(),
            },
            arm: Box::new(Arm {
                pattern,
                guard: None,
                body,
            }),
            loop_seq,
        },
        token,
    }
}

pub fn new_range_node<'a>(
    begin: Node<'a>,
    end: Node<'a>,
    is_inclusive: bool,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::Range {
            begin: Box::new(begin),
            end: Box::new(end),
            is_inclusive,
            callee: Default::default(),
        },
        token,
    }
}

pub fn new_block_node<'a>(stmts: Vec<Node<'a>>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Block { stmts },
        token,
    }
}

pub fn new_return_node<'a>(
    expr: Option<Node<'a>>,
    func_retty: RRType,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::Return {
            expr: expr.map(Box::new),
            func_retty,
        },
        token,
    }
}

pub fn new_try_node<'a>(expr: Node<'a>, func_retty: RRType, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Try {
            expr: Box::new(expr),
            ty: RRType::new(Type::Unknown),
            func_retty,
            conversion: CalleeCell::default(),
        },
        token,
    }
}

pub fn new_break_node(loop_seq: usize, token: &[Token]) -> Node<'_> {
    Node {
        kind: NodeKind::Break { loop_seq },
        token,
    }
}

pub fn new_continue_node(loop_seq: usize, token: &[Token]) -> Node<'_> {
    Node {
        kind: NodeKind::Continue { loop_seq },
        token,
    }
}

pub fn new_num_node(ty: Numeric, num: i128, token: &[Token]) -> Node<'_> {
    Node {
        kind: NodeKind::Integer {
            ty: RRType::new(Type::Numeric(ty)),
            num,
        },
        token,
    }
}

pub fn new_float_node<'a>(ty: Type, num: &FloatLit, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Float {
            ty: RRType::new(ty),
            num: num.to_string(),
        },
        token,
    }
}

pub fn new_char_node(c: char, token: &[Token]) -> Node<'_> {
    Node {
        kind: NodeKind::Integer {
            ty: RRType::new(Type::Char),
            num: c as i128,
        },
        token,
    }
}

pub fn new_string_node<'a>(s: &str, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::String {
            ty: RRType::new(Type::String),
            str: s.to_string(),
        },
        token,
    }
}

pub fn new_bool_node(b: bool, token: &[Token]) -> Node<'_> {
    Node {
        kind: NodeKind::Integer {
            ty: RRType::new(Type::Bool),
            num: b as i128,
        },
        token,
    }
}

pub fn new_cast_node<'a>(ty: RRType, expr: Node<'a>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Cast {
            ty,
            expr: Box::new(expr),
        },
        token,
    }
}

pub fn new_builtin_call_node<'a>(
    kind: Builtin,
    args: Vec<Node<'a>>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::Builtin { kind, args },
        token,
    }
}

pub fn new_function_call_node<'a>(path: Path, args: Args<'a>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Call {
            path,
            args,
            callee: CalleeCell::default(),
        },
        token,
    }
}

pub fn new_struct_expr_node<'a>(
    obj: Rc<RefCell<Object>>,
    path: Path,
    args: Option<Args<'a>>,
    names: Vec<FieldName<'a>>,
    values: Vec<Node<'a>>,
    base: Option<Node<'a>>,
    token: &'a [Token],
) -> Node<'a> {
    let base = base.map(|expr| {
        Box::new(StructBase {
            expr,
            rest: Default::default(),
        })
    });
    Node {
        kind: NodeKind::Struct {
            obj,
            path,
            args,
            names,
            values,
            base,
            constructor: Default::default(),
        },
        token,
    }
}

pub fn new_field_node<'a>(expr: Node<'a>, ident: String, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Field {
            expr: Box::new(expr),
            ident,
            derefs: Derefs::default(),
        },
        token,
    }
}

pub fn new_method_call_node<'a>(
    expr: Node<'a>,
    ident: String,
    generics: Option<Vec<RRType>>,
    args: Args<'a>,
    scope: &[String],
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::Method {
            expr: Box::new(expr),
            ident,
            generics,
            args,
            scope: Rc::from(scope),
            callee: CalleeCell::default(),
            derefs: Derefs::default(),
        },
        token,
    }
}

pub fn new_call_value_node<'a>(
    expr: Node<'a>,
    path: Option<Path>,
    args: Args<'a>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::CallValue {
            expr: Box::new(expr),
            path,
            args,
            callee: CalleeCell::default(),
        },
        token,
    }
}

pub fn new_lambda_node<'a>(name: String, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Lambda { name },
        token,
    }
}

pub fn new_variable_node<'a>(obj: &Rc<RefCell<Object>>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Variable {
            obj: Rc::clone(obj),
        },
        token,
    }
}

pub fn new_array_node<'a>(items: Vec<Node<'a>>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Array {
            ty: RRType::new(Type::Unknown),
            items,
        },
        token,
    }
}

pub fn new_tuple_node<'a>(items: Vec<Node<'a>>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Tuple { items },
        token,
    }
}

pub fn new_repeat_node<'a>(value: Node<'a>, len: ArrayLen, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Repeat {
            ty: RRType::new(Type::Unknown),
            value: Box::new(value),
            len,
        },
        token,
    }
}

pub fn new_array_ref_node<'a>(expr: Node<'a>, idx: Node<'a>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::ArrayRef {
            expr: Box::new(expr),
            idx: Box::new(idx),
            callee: CalleeCell::default(),
        },
        token,
    }
}

pub fn new_path_node(path: Path, token: &[Token]) -> Node<'_> {
    Node {
        kind: NodeKind::Path {
            path,
            value: Rc::default(),
        },
        token,
    }
}

pub fn new_let_node<'a>(
    obj: Rc<RefCell<Object>>,
    init: Option<Node<'a>>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::Let {
            obj,
            init: init.map(Box::new),
        },
        token,
    }
}

/// `ty`は、`init`の型。書いていない場合は、型検査で決まる
pub fn new_let_pattern_node<'a>(
    kind: MatchKind,
    pattern: Pattern<'a>,
    ty: RRType,
    init: Node<'a>,
    els: Option<Node<'a>>,
    token: &'a [Token],
) -> Node<'a> {
    Node {
        kind: NodeKind::LetPattern {
            kind,
            pattern: Box::new(pattern),
            ty,
            init: Box::new(init),
            els: els.map(Box::new),
        },
        token,
    }
}

pub fn new_empty_node<'a>() -> Node<'a> {
    Node {
        kind: NodeKind::Empty,
        token: &[],
    }
}

/// `()`型の値
pub fn new_unit_node<'a>(token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Empty,
        token,
    }
}

pub fn new_semi_node<'a>(expr: Node<'a>, token: &'a [Token]) -> Node<'a> {
    Node {
        kind: NodeKind::Semi {
            expr: Box::new(expr),
        },
        token,
    }
}
