//! ブロック、`if`、`match`、ループ

use crate::analysis::typing::closure::infer_closures;
use crate::analysis::typing::infer::{type_inference, type_inference_both};
use crate::analysis::typing::pattern::typing_pattern;
use crate::analysis::typing::{declare_matched, declare_temporary, typing};
use crate::error::{Result, e0012};
use crate::program::Program;
use crate::program::object::SymbolTable;
use crate::program::types::{Numeric, RRType, Type};
use crate::syntax::ast::{Access, Node};
use crate::syntax::pattern::{Arm, MatchKind};
use std::cell::RefCell;

/// `bool`型でなければならない式
fn typing_condition(st: &RefCell<SymbolTable>, p: &Program, cond: Node) -> Result<()> {
    let token = cond.token;
    let ty = typing(cond, st, p, Access::Value)?;
    type_inference(p, &RRType::new(Type::Bool), &ty);
    let ty = ty.get_type();
    if !Type::Bool.accepts(&ty) {
        e0012(p.at(token), &Type::Bool, &ty);
    }
    Ok(())
}

pub(super) fn typing_block(
    st: &RefCell<SymbolTable>,
    p: &Program,
    stmts: Vec<Node>,
) -> Result<RRType> {
    let mut ty = RRType::new(Type::Unit);
    let mut diverges = false;
    st.borrow_mut().enter_scope();
    for stmt in stmts {
        ty = typing(stmt, st, p, Access::Value)?;
        // この文で仮引数の型が決まった、前の文のクロージャ
        infer_closures(p);
        diverges |= ty.get_type() == Type::Never;
    }
    st.borrow_mut().leave_scope();
    Ok(ty.or_never(diverges))
}

pub(super) fn typing_if(
    st: &RefCell<SymbolTable>,
    p: &Program,
    cond: Node,
    then: Node,
    els: Option<Box<Node>>,
) -> Result<RRType> {
    typing_condition(st, p, cond)?;
    let then_type = typing(then, st, p, Access::Value)?;
    let Some(els) = els else {
        return Ok(RRType::new(Type::Unit));
    };
    let els_type = typing(*els, st, p, Access::Value)?;
    // 片方が`return`などで終わる場合は、もう片方の型になる
    if then_type.get_type() == Type::Never {
        return Ok(els_type);
    }
    type_inference_both(p, &els_type, &then_type);
    Ok(common_type(then_type, els_type))
}

/// 2つの分岐の値の型。片方が`&T`で、もう片方が`&mut T`などの場合は、`gen_il`の`common_ref`と同じ型にする
fn common_type(l: RRType, r: RRType) -> RRType {
    let (left, right) = (l.get_type(), r.get_type());
    match left.common_slice(&right).or_else(|| left.unify(&right)) {
        Some(ty) if ty != left && ty.is_il_ref_struct() => RRType::new(ty),
        _ => l,
    }
}

/// `match`。`matched_ty`を、`expr`の型にする
pub(super) fn typing_match(
    st: &RefCell<SymbolTable>,
    p: &Program,
    kind: MatchKind,
    expr: Node,
    matched_ty: &RRType,
    arms: Vec<Arm>,
) -> Result<RRType> {
    let is_address = expr.is_fixed_variable();
    let ty = typing(expr, st, p, Access::Value)?;
    matched_ty.set_same(&ty);
    declare_matched(st, p.next_temporary(), &ty, is_address);
    let mut result = RRType::new(Type::Never);
    for Arm {
        pattern,
        guard,
        body,
    } in arms
    {
        st.borrow_mut().enter_scope();
        typing_pattern(p, st, &pattern, &ty, None)?;
        if let Some(guard) = guard {
            if pattern.has_variable_in_alternatives() {
                // 条件が成り立たない場合に、次に試す`|`のパターンの番号
                let index = RRType::new(Type::Numeric(Numeric::I32));
                declare_temporary(st, p.next_temporary(), &index);
            }
            typing_condition(st, p, guard)?;
        }
        let arm_ty = typing(body, st, p, Access::Value)?;
        st.borrow_mut().leave_scope();
        // `return`などで終わる分岐がある場合は、それ以外の分岐の型になる
        if result.get_type() == Type::Never || kind.is_if_let_without_else() {
            result = arm_ty;
        } else {
            type_inference_both(p, &result, &arm_ty);
            result = common_type(result, arm_ty);
        }
    }
    Ok(if ty.get_type() == Type::Never {
        ty
    } else {
        result
    })
}

pub(super) fn typing_while(
    st: &RefCell<SymbolTable>,
    p: &Program,
    cond: Node,
    then: Node,
) -> Result<RRType> {
    typing_condition(st, p, cond)?;
    typing(then, st, p, Access::Value)?;
    Ok(RRType::new(Type::Unit))
}

pub(super) fn typing_loop(
    st: &RefCell<SymbolTable>,
    p: &Program,
    then: Node,
    has_break: bool,
) -> Result<RRType> {
    typing(then, st, p, Access::Value)?;
    Ok(RRType::new(if has_break {
        Type::Unit
    } else {
        Type::Never
    }))
}

pub(super) fn typing_return(
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Option<Box<Node>>,
    func_retty: RRType,
) -> Result<RRType> {
    let rettype = if let Some(expr) = expr {
        typing(*expr, st, p, Access::Value)?
    } else {
        RRType::new(Type::Unit)
    };

    type_inference_both(p, &func_retty, &rettype);
    Ok(RRType::new(Type::Never))
}
