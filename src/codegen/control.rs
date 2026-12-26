//! ブロック、`if`、`match`、ループ

use crate::analysis::coverage::check_arms;
use crate::codegen::call::push_il_unreachable;
use crate::codegen::check::check_type;
use crate::codegen::for_loop::push_il_dispose;
use crate::codegen::pattern::{Matched, gen_il_pattern};
use crate::codegen::unit::push_il_unit;
use crate::codegen::{gen_il, gen_il_operand, label_seq};
use crate::error::{Result, e0012, e0018};
use crate::program::types::{RRType, Type};
use crate::program::{ActiveLoop, Program};
use crate::syntax::ast::{Access, Node, NodeKind};
use crate::syntax::pattern::{Arm, MatchKind};
use crate::syntax::token::Token;

/// 出力しているループのうち、外側から`base`個を残して抜ける。関数から戻る場合は、`base`は0になる
pub fn push_il_dispose_loops(p: &Program, base: usize) {
    for active in p.loops.borrow()[base..].iter().rev() {
        if let Some(enumerator) = &active.enumerator {
            push_il_dispose(p, enumerator);
        }
    }
}

/// 式の途中で`return`や`break`をする時に、スタックに残っている値を捨てる
pub fn push_il_unwind(p: &Program, base: usize) {
    for _ in base..p.stacked.get() {
        p.push_il_text("pop");
    }
}

/// `bool`型でなければならない式
pub(super) fn gen_il_condition(p: &Program, cond: Node) -> Result<()> {
    let token = cond.token;
    let ty = gen_il(cond, p, Access::Value)?;
    check_type(p.at(token), &Type::Bool, &ty.get_type());
    Ok(())
}

pub(super) fn gen_il_block(p: &Program, stmts: Vec<Node>) -> Result<RRType> {
    let mut ty = RRType::new(Type::Unit);
    let mut diverges = false;
    let mut stmts = stmts.into_iter().peekable();
    while let Some(stmt) = stmts.next() {
        let is_return = matches!(stmt.kind, NodeKind::Return { .. });
        ty = gen_il(stmt, p, Access::Value)?;
        diverges |= ty.get_type() == Type::Never;
        if is_return {
            break;
        }
        if stmts.peek().is_some() && ty.get_type().has_value() {
            // 途中の文の値は使わないので捨てる
            p.push_il_text("pop");
        }
    }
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
    p.push_il_text(format!("brfalse {else_label}"));
    let then_type = gen_il(then, p, Access::Value)?;
    p.push_il_text(format!("br {end_label}"));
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
    let ty = gen_il_operand(expr, p, 0)?;
    let variable = p.next_temporary();
    p.push_il_text(format!("stloc {variable}"));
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
        gen_il_pattern(p, &pattern, &matched, &next_label)?;
        if let Some(guard) = guard {
            gen_il_condition(p, guard)?;
            p.push_il_text(format!("brfalse {next_label}"));
        }
        let body_token = body.token;
        let arm_ty = gen_il(body, p, Access::Value)?.get_type();
        p.push_il_text(format!("br {end_label}"));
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
    Ok(if ty.get_type() == Type::Never {
        ty
    } else {
        RRType::new(result)
    })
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
    p.push_il_text(format!("brfalse {}", break_label(loop_seq)));
    gen_il_loop_body(p, then, loop_seq, None)?;
    p.push_il_text(format!("br {}", continue_label(loop_seq)));
    p.push_il_label(&break_label(loop_seq));
    Ok(RRType::new(Type::Unit))
}

/// ループの本体。値が残ると、繰り返すたびにスタックに積まれてしまう
/// `enumerator`は、ループを抜ける時に`Dispose`を呼び出す変数
pub fn gen_il_loop_body(
    p: &Program,
    then: Node,
    loop_seq: usize,
    enumerator: Option<&str>,
) -> Result<()> {
    let token = then.result_token();
    p.loops.borrow_mut().push(ActiveLoop {
        loop_seq,
        stacked: p.stacked.get(),
        enumerator: enumerator.map(str::to_string),
    });
    let ty = gen_il(then, p, Access::Value);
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
    gen_il_loop_body(p, then, loop_seq, None)?;
    p.push_il_text(format!("br {}", continue_label(loop_seq)));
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
    push_il_dispose_loops(p, 0);
    p.push_il_text("ret");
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
    let stacked = p.loops.borrow()[target].stacked;
    push_il_unwind(p, stacked);
    push_il_dispose_loops(p, target + 1);
    p.push_il_text(format!("br {label}"));
    Ok(RRType::new(Type::Never))
}

pub(super) fn gen_il_semi(p: &Program, expr: Node) -> Result<RRType> {
    let ty = gen_il(expr, p, Access::Value)?;
    if ty.get_type().has_value() {
        p.push_il_text("pop");
    }
    Ok(ty.get_type().without_value())
}
