//! ブロック、`if`、`match`、ループ

use crate::analysis::typing::closure::infer_closures;
use crate::analysis::typing::infer::{type_inference, type_inference_both};
use crate::analysis::typing::pattern::typing_pattern;
use crate::analysis::typing::{
    declare_matched, declare_temporary, recover, typing, typing_expected, typing_into,
};
use crate::error::{Result, mismatched_types};
use crate::program::Program;
use crate::program::object::SymbolTable;
use crate::program::types::{Numeric, RRType, Type};
use crate::syntax::ast::{Access, Node, NodeKind};
use crate::syntax::pattern::{Arm, MatchKind};
use std::cell::RefCell;

/// `bool`型でなければならない式
fn typing_condition(st: &RefCell<SymbolTable>, p: &Program, cond: Node) -> Result<()> {
    let token = cond.token;
    let ty = typing(cond, st, p, Access::Value)?;
    type_inference(p, &RRType::new(Type::Bool), &ty);
    let ty = ty.get_type();
    if !Type::Bool.accepts(&ty) {
        mismatched_types(p.at(token), &Type::Bool, &ty);
    }
    Ok(())
}

pub(super) fn typing_block(
    st: &RefCell<SymbolTable>,
    p: &Program,
    stmts: Vec<Node>,
    expect: Option<&RRType>,
) -> Result<RRType> {
    let mut ty = RRType::new(Type::Unit);
    let mut diverges = false;
    if let Some(expect) = expect
        && let Some(NodeKind::Variable { obj }) = stmts.last().map(|stmt| &stmt.kind)
        && obj.borrow().is_operand()
    {
        // `if a && let Some(x) = b { x } else { y }`の、それぞれの分岐の値を入れる変数
        type_inference(p, expect, &obj.borrow().ty);
    }
    st.borrow_mut().enter_scope();
    let mut stmts = stmts.into_iter().peekable();
    while let Some(stmt) = stmts.next() {
        let expect = expect.filter(|_| stmts.peek().is_none());
        ty = typing_expected(stmt, st, p, Access::Value, expect)?;
        // この文で仮引数の型が決まった、前の文のクロージャ
        infer_closures(p);
        diverges |= ty.get_type() == Type::Never;
    }
    st.borrow_mut().leave_scope();
    Ok(ty.or_never(diverges))
}

/// 分岐の値を、それぞれ`dyn Shape`に変換する場合の、分岐の型。`result`は、`NodeKind::If`の`result`
fn erased_branch(p: &Program, result: &RRType, ty: RRType) -> RRType {
    if ty.get_type() == Type::Never || result.get_type().as_dyn().is_none() {
        return ty;
    }
    type_inference_both(p, result, &ty);
    if result.get_type().accepts_erased(&ty.get_type()) {
        result.clone()
    } else {
        // 変換できない分岐があることは、ILを生成する時に報告する
        ty
    }
}

/// `result`は、`NodeKind::If`の`result`
pub(super) fn typing_if(
    st: &RefCell<SymbolTable>,
    p: &Program,
    cond: Node,
    then: Node,
    els: Option<Box<Node>>,
    result: &RRType,
) -> Result<RRType> {
    typing_condition(st, p, cond)?;
    let then_type = typing_into(then, st, p, result)?;
    let Some(els) = els else {
        return Ok(RRType::new(Type::Unit));
    };
    let els_type = typing_into(*els, st, p, result)?;
    let [then_type, els_type] = [then_type, els_type].map(|ty| erased_branch(p, result, ty));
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

/// `match`。`matched_ty`を、`expr`の型にする。`expect`は、`NodeKind::Match`の`result`
pub(super) fn typing_match(
    st: &RefCell<SymbolTable>,
    p: &Program,
    kind: MatchKind,
    expr: Node,
    matched_ty: &RRType,
    arms: Vec<Arm>,
    expect: &RRType,
) -> Result<RRType> {
    let is_address = expr.is_matched_in_place(&arms);
    let access = if is_address {
        Access::Reference
    } else {
        Access::Value
    };
    let ty = typing(expr, st, p, access)?;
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
        recover(p, typing_pattern(p, st, &pattern, &ty, None))?;
        if let Some(guard) = guard {
            if pattern.has_variable_in_alternatives() {
                // 条件が成り立たない場合に、次に試す`|`のパターンの番号
                let index = RRType::new(Type::Numeric(Numeric::I32));
                declare_temporary(st, p.next_temporary(), &index);
            }
            typing_condition(st, p, guard)?;
        }
        let arm_ty = typing_into(body, st, p, expect)?;
        let arm_ty = erased_branch(p, expect, arm_ty);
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
        typing_into(*expr, st, p, &func_retty)?
    } else {
        RRType::new(Type::Unit)
    };

    type_inference_both(p, &func_retty, &rettype);
    Ok(RRType::new(Type::Never))
}
