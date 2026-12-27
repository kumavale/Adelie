//! ブロック、`if`、`match`、ループ

use crate::analysis::coverage::check_arms;
use crate::codegen::call::push_il_unreachable;
use crate::codegen::check::check_type;
use crate::codegen::drops::{
    enter_block, enter_statement, leave_scope, push_il_discard, push_il_drop_scopes, scope_count,
};
use crate::codegen::inst::Inst;
use crate::codegen::pattern::{Matched, Source, gen_il_pattern, own_pattern};
use crate::codegen::unit::push_il_unit;
use crate::codegen::{drops, gen_il, gen_il_operand, gen_il_read, label_seq};
use crate::error::{Result, e0012, e0018};
use crate::program::types::{RRType, Type};
use crate::program::{ActiveLoop, Program};
use crate::syntax::ast::{Access, Node, NodeKind};
use crate::syntax::builder::new_empty_node;
use crate::syntax::pattern::{Arm, MatchKind, Pattern};
use crate::syntax::token::Token;

/// 式の途中で`return`や`break`をする時に、スタックに残っている値を捨てる
pub fn push_il_unwind(p: &Program, base: usize) {
    for _ in base..p.stacked.get() {
        p.push_il(Inst::Pop);
    }
}

/// `bool`型でなければならない式。途中で使った一時的な値は、ここで使い終わる
pub(super) fn gen_il_condition(p: &Program, cond: Node) -> Result<()> {
    let token = cond.token;
    enter_statement(p);
    let ty = gen_il(cond, p, Access::Value)?;
    leave_scope(p);
    check_type(p.at(token), &Type::Bool, &ty.get_type());
    Ok(())
}

pub(super) fn gen_il_block(p: &Program, stmts: Vec<Node>) -> Result<RRType> {
    let mut ty = RRType::new(Type::Unit);
    let mut diverges = false;
    let mut stmts = stmts.into_iter().peekable();
    enter_block(p);
    while let Some(stmt) = stmts.next() {
        let is_return = matches!(stmt.kind, NodeKind::Return { .. });
        enter_statement(p);
        ty = gen_il(stmt, p, Access::Value)?;
        diverges |= ty.get_type() == Type::Never;
        if !is_return && stmts.peek().is_some() && ty.get_type().has_value() {
            // 途中の文の値は使わないので捨てる
            push_il_discard(p, &ty.get_type());
        }
        leave_scope(p);
        if is_return {
            break;
        }
    }
    leave_scope(p);
    Ok(ty.or_never(diverges))
}

pub(super) fn gen_il_if(
    token: &[Token],
    p: &Program,
    cond: Node,
    then: Node,
    els: Option<Box<Node>>,
) -> Result<RRType> {
    gen_il_condition(p, cond)?;
    let seq = label_seq();
    let else_label = format!("IL_else{seq}");
    let end_label = format!("IL_end{seq}");
    p.push_il(Inst::Brfalse(else_label.clone()));
    let then_type = gen_il(then, p, Access::Value)?;
    p.push_il(Inst::Br(end_label.clone()));
    p.push_il_label(&else_label);
    let els = els.map(|els| (els.token, gen_il(*els, p, Access::Value)));
    p.push_il_label(&end_label);
    let Some((els_token, els_type)) = els else {
        if then_type.get_type().has_value() {
            e0018(p.at(token), &then_type.get_type());
            return Err(());
        }
        return Ok(RRType::new(Type::Unit));
    };
    let (then_type, els_type) = (then_type.get_type(), els_type?.get_type());
    then_type
        .unify(&els_type)
        .map(RRType::new)
        .ok_or_else(|| e0012(p.at(els_token), &then_type, &els_type))
}

pub(super) fn gen_il_match(
    token: &[Token],
    p: &Program,
    kind: MatchKind,
    expr: Node,
    arms: Vec<Arm>,
) -> Result<RRType> {
    let expr_token = expr.token;
    enter_statement(p);
    let (ty, variable, source) = gen_il_scrutinee(p, expr)?;
    check_arms(p, kind, expr_token, &ty.get_type(), &arms);
    let matched = Matched::new(variable, ty.get_type());
    let seq = label_seq();
    let end_label = format!("IL_end{seq}");
    let mut result = Type::Never;
    for (
        i,
        Arm {
            pattern,
            guard,
            body,
        },
    ) in arms.into_iter().enumerate()
    {
        let next_label = format!("IL_arm{seq}_{i}");
        enter_block(p);
        gen_il_pattern(p, &pattern, &matched, &next_label, true)?;
        if let Some(guard) = guard {
            gen_il_condition(p, guard)?;
            p.push_il(Inst::Brfalse(next_label.clone()));
        }
        own_pattern(p, &pattern, &matched, &source)?;
        let body_token = body.token;
        let arm_ty = gen_il(body, p, Access::Value)?.get_type();
        leave_scope(p);
        p.push_il(Inst::Br(end_label.clone()));
        p.push_il_label(&next_label);
        if i > 0 && kind == (MatchKind::IfLet { has_else: false }) && result.has_value() {
            e0018(p.at(token), &result);
            return Err(());
        }
        result = result
            .unify(&arm_ty)
            .ok_or_else(|| e0012(p.at(body_token), &result, &arm_ty))?;
    }
    // 全ての値に当てはまる分岐があることは、`check_arms`で調べている
    push_il_unreachable(p);
    p.push_il_label(&end_label);
    leave_scope(p);
    Ok(if ty.get_type() == Type::Never {
        ty
    } else {
        RRType::new(result)
    })
}

/// `match`などで調べる値を、一時的な変数に入れる。値の型と、変数の名前と、元の場所を返す
fn gen_il_scrutinee(p: &Program, expr: Node) -> Result<(RRType, String, Source)> {
    let is_place = expr.denotes_place();
    let root = drops::root_of(p, &expr);
    let ty = if is_place {
        gen_il_read(expr, p, 0)?
    } else {
        gen_il_operand(expr, p, 0)?
    };
    let variable = p.next_temporary();
    p.push_il(Inst::Stloc(variable.clone()));
    let source = match root {
        Some((Some(obj), path)) => Source::Variable(obj, path),
        Some((None, path)) => {
            let owned = if is_place {
                drops::take_receiver(p)
            } else {
                drops::own_temporary(p, &variable, &ty.get_type(), false)
            };
            owned.map_or(Source::Fixed, |owned| Source::Temporary(owned, path))
        }
        None => Source::Fixed,
    };
    Ok((ty, variable, source))
}

/// `let (a, b) = t;`。`ty`は、パターンで調べる値の型
pub(super) fn gen_il_let_pattern(
    token: &[Token],
    p: &Program,
    kind: MatchKind,
    pattern: Pattern,
    ty: &Type,
    init: Node,
) -> Result<RRType> {
    drops::extend_temporary(p, &init);
    let (init_ty, variable, source) = gen_il_scrutinee(p, init)?;
    let init_ty = init_ty.get_type();
    check_type(p.at(token), ty, &init_ty);
    let arm = Arm {
        pattern,
        guard: None,
        body: new_empty_node(),
    };
    check_arms(p, kind, token, ty, std::slice::from_ref(&arm));
    // 全ての値に当てはまるパターンだけなので、実際には移動しない
    let fail_label = format!("IL_let{}", label_seq());
    let matched = Matched::new(variable, ty.clone());
    gen_il_pattern(p, &arm.pattern, &matched, &fail_label, true)?;
    own_pattern(p, &arm.pattern, &matched, &source)?;
    p.push_il_label(&fail_label);
    Ok(init_ty.without_value())
}

/// `break`で移動する場所
pub fn break_label(loop_seq: usize) -> String {
    format!("IL_break{loop_seq}")
}

/// `continue`で移動する場所
pub fn continue_label(loop_seq: usize) -> String {
    format!("IL_continue{loop_seq}")
}

pub(super) fn gen_il_while(p: &Program, cond: Node, then: Node, loop_seq: usize) -> Result<RRType> {
    p.push_il_label(&continue_label(loop_seq));
    gen_il_condition(p, cond)?;
    p.push_il(Inst::Brfalse(break_label(loop_seq)));
    gen_il_loop_body(p, then, loop_seq, scope_count(p))?;
    p.push_il(Inst::Br(continue_label(loop_seq)));
    p.push_il_label(&break_label(loop_seq));
    Ok(RRType::new(Type::Unit))
}

/// ループの本体。値が残ると、繰り返すたびにスタックに積まれてしまう
/// `scopes`は、1回分の処理の外側にある、後始末をする値のスコープの数
pub fn gen_il_loop_body(p: &Program, then: Node, loop_seq: usize, scopes: usize) -> Result<()> {
    let token = then.result_token();
    p.loops.borrow_mut().push(ActiveLoop {
        loop_seq,
        stacked: p.stacked.get(),
        scopes,
    });
    enter_statement(p);
    let ty = gen_il(then, p, Access::Value);
    leave_scope(p);
    p.loops.borrow_mut().pop();
    let ty = ty?.get_type();
    if ty.has_value() {
        e0012(p.at(token), &Type::Unit, &ty);
        return Err(());
    }
    Ok(())
}

pub(super) fn gen_il_loop(
    p: &Program,
    then: Node,
    loop_seq: usize,
    has_break: bool,
) -> Result<RRType> {
    p.push_il_label(&continue_label(loop_seq));
    gen_il_loop_body(p, then, loop_seq, scope_count(p))?;
    p.push_il(Inst::Br(continue_label(loop_seq)));
    p.push_il_label(&break_label(loop_seq));
    Ok(RRType::new(if has_break {
        Type::Unit
    } else {
        Type::Never
    }))
}

pub(super) fn gen_il_return(
    token: &[Token],
    p: &Program,
    expr: Option<Box<Node>>,
    func_retty: RRType,
) -> Result<RRType> {
    push_il_unwind(p, 0);
    let stacked = p.stacked.replace(0);
    let rettype = expr.map_or(Ok(RRType::new(Type::Unit)), |expr| {
        gen_il(*expr, p, Access::Value)
    });
    p.stacked.set(stacked);
    let rettype = rettype?.get_type();
    check_type(p.at(token), &func_retty.get_type(), &rettype);
    if p.returns_unit.get() && rettype == Type::Unit {
        push_il_unit(p);
    }
    // 残っている値の後始末は、`finally`で行う
    p.push_il(Inst::Ret);
    Ok(RRType::new(Type::Never))
}

/// ループの中から、`label`に移動する
pub(super) fn gen_il_jump(p: &Program, loop_seq: usize, label: &str) -> Result<RRType> {
    let target = p
        .loops
        .borrow()
        .iter()
        .position(|active| active.loop_seq == loop_seq)
        .unwrap();
    let ActiveLoop {
        stacked, scopes, ..
    } = p.loops.borrow()[target];
    push_il_unwind(p, stacked);
    push_il_drop_scopes(p, scopes);
    p.push_il(Inst::Br(label.to_string()));
    Ok(RRType::new(Type::Never))
}

pub(super) fn gen_il_semi(p: &Program, expr: Node) -> Result<RRType> {
    let ty = gen_il(expr, p, Access::Value)?;
    if ty.get_type().has_value() {
        push_il_discard(p, &ty.get_type());
    }
    Ok(ty.get_type().without_value())
}
