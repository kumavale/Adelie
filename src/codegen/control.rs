//! ブロック、`if`、`match`、ループ

use crate::analysis::coverage::check_arms;
use crate::analysis::node_type::type_of;
use crate::codegen::call::push_il_unreachable;
use crate::codegen::check::{Discarded, check_type, push_il_result};
use crate::codegen::debug::{at_span, body_span, push_il_block_end, push_il_position, span_of};
use crate::codegen::drops::{
    enter_block, enter_statement, leave_scope, push_il_discard, push_il_drop_scopes, scope_count,
};
use crate::codegen::inst::Inst;
use crate::codegen::pattern::{Matched, Source, gen_il_pattern, moves_value, own_pattern};
use crate::codegen::reference::push_il_reborrow;
use crate::codegen::unit::push_il_unit;
use crate::codegen::{drops, gen_il, gen_il_operand, gen_il_read, label_seq};
use crate::error::{Code, Help, Result, mismatched_types, missing_else, report_error};
use crate::program::types::{RRType, Type};
use crate::program::{ActiveLoop, Program};
use crate::syntax::ast::{Access, Node};
use crate::syntax::builder::new_empty_node;
use crate::syntax::pattern::{Arm, MatchKind, Pattern, PatternKind};
use crate::syntax::token::Token;

/// 条件を付けた1つの分岐で、別々に試すパターンの数の上限
const MAX_ALTERNATIVES: usize = 100;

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

/// パターンに付けた条件
fn gen_il_guard(p: &Program, guard: Node) -> Result<()> {
    let span = span_of(p, &guard);
    at_span(p, span, || gen_il_condition(p, guard))
}

pub(super) fn gen_il_block(token: &[Token], p: &Program, stmts: Vec<Node>) -> Result<RRType> {
    let mut ty = RRType::new(Type::Unit);
    let mut diverges = false;
    let mut stmts = stmts.into_iter().peekable();
    enter_block(p);
    while let Some(stmt) = stmts.next() {
        let is_statement = !stmt.binds_operand();
        let discarded = stmts.peek().map(|_| Discarded::new(p, &stmt));
        if is_statement {
            enter_statement(p);
        }
        let span = span_of(p, &stmt);
        ty = at_span(p, span, || gen_il(stmt, p, Access::Value))?;
        diverges |= ty.get_type() == Type::Never;
        if let Some(discarded) = discarded
            && ty.get_type().has_value()
        {
            // 途中の文の値は使わないので捨てる
            discarded.check(p, &ty.get_type());
            push_il_discard(p, &ty.get_type());
        }
        if is_statement {
            leave_scope(p);
        }
    }
    push_il_block_end(p, token);
    leave_scope(p);
    Ok(ty.or_never(diverges))
}

/// 分岐の値を、それぞれ変換する型。`&mut T`や`&&T`は、`&T`とはILでの表し方が違うので、`&T`の分岐がある場合は変換する必要がある。
/// `result`は、`NodeKind::If`の`result`
fn common_type<'n, 'a: 'n>(
    p: &Program,
    result: &Type,
    branches: impl IntoIterator<Item = &'n Node<'a>>,
) -> Option<Type> {
    if result.as_dyn().is_some() {
        return Some(result.clone());
    }
    let types = branches.into_iter().filter_map(|node| type_of(p, node));
    let types = types.filter(|ty| *ty != Type::Never);
    let ty = types.reduce(|l, r| l.unify(&r).unwrap_or(l))?;
    ty.is_il_ref_struct().then_some(ty)
}

/// 分岐の値。`common`は、`common_type`の結果
fn gen_il_branch(node: Node, p: &Program, common: Option<&Type>) -> Result<RRType> {
    let token = node.result_token();
    let span = body_span(p, &node);
    let ty = at_span(p, span, || gen_il(node, p, Access::Value))?;
    match common {
        Some(common) if ty.get_type().erased_as(common).is_some() => {
            push_il_result(p, token, common, &ty.get_type());
            Ok(RRType::new(common.clone()))
        }
        Some(common) if ty.get_type() != Type::Never && common.accepts(&ty.get_type()) => {
            push_il_reborrow(p, common, &ty.get_type());
            Ok(RRType::new(common.clone()))
        }
        _ => Ok(ty),
    }
}

pub(super) fn gen_il_if(
    token: &[Token],
    p: &Program,
    cond: Node,
    then: Node,
    els: Option<Box<Node>>,
    result: &Type,
) -> Result<RRType> {
    gen_il_condition(p, cond)?;
    let seq = label_seq();
    let else_label = format!("IL_else{seq}");
    let end_label = format!("IL_end{seq}");
    p.push_il(Inst::Brfalse(else_label.clone()));
    let then_token = then.result_token();
    let common = els
        .as_deref()
        .and_then(|els| common_type(p, result, [els, &then]));
    let then_type = gen_il_branch(then, p, common.as_ref())?;
    p.push_il(Inst::Br(end_label.clone()));
    p.push_il_label(&else_label);
    let els = els.map(|els| {
        let tokens = (els.token, els.result_token());
        (tokens, gen_il_branch(*els, p, common.as_ref()))
    });
    p.push_il_label(&end_label);
    let Some(((els_token, els_result), els_type)) = els else {
        if then_type.get_type().has_value() {
            missing_else(p.at(token), &then_type.get_type());
            return Err(());
        }
        return Ok(RRType::new(Type::Unit));
    };
    let (then_type, els_type) = (then_type.get_type(), els_type?.get_type());
    if let Some(ty) = then_type.unify(&els_type) {
        if ty == Type::Unit {
            // 両方の値を捨てた場合は、`if`の値も捨てたことにする
            let mut discarded = p.discarded.borrow_mut();
            let types = [then_token, els_result].map(|token| discarded.get(&token.as_ptr()));
            if let [Some(then), Some(els)] = types
                && let Some(ty) = then.unify(els)
            {
                discarded.insert(token.as_ptr(), ty);
            }
        }
        return Ok(RRType::new(ty));
    }
    let at = p.at(els_token);
    mismatched_types(at, &then_type, &els_type);
    if is_discarded(p, then_token, &els_type) || is_discarded(p, els_result, &then_type) {
        at.help(REMOVE_SEMICOLON);
    }
    Err(())
}

/// `;`で捨てた値が必要だった場合の、直し方
pub(super) const REMOVE_SEMICOLON: &str = "remove the `;` at the end of the block to use the value";

/// `token`の文が、`expect`型の場所に入れられる値を、`;`で捨てたか
pub(super) fn is_discarded(p: &Program, token: &[Token], expect: &Type) -> bool {
    let discarded = p.discarded.borrow();
    (discarded.get(&token.as_ptr()))
        .is_some_and(|ty| expect.accepts_erased(ty) || expect.may_equal(ty))
}

pub(super) fn gen_il_match(
    token: &[Token],
    p: &Program,
    kind: MatchKind,
    expr: Node,
    arms: Vec<Arm>,
    common: &Type,
) -> Result<RRType> {
    let expr_token = expr.token;
    // `match`で調べる一時的な値は、`match`を含む文の終わりまで残る。`if let`などでは、分岐の終わりまで残る
    let has_scope = kind != MatchKind::Match;
    if has_scope {
        enter_statement(p);
    }
    let is_target = expr.is_matched_in_place(&arms);
    let (matched, source) = gen_il_scrutinee(p, expr, None, is_target)?;
    let ty = matched.ty.clone();
    check_arms(p, kind, expr_token, &ty, &arms);
    let seq = label_seq();
    let end_label = format!("IL_end{seq}");
    let mut result = Type::Never;
    // 前の分岐の値
    let mut results = vec![];
    let else_arm = kind.is_if_let_with_else().then(|| arms.len() - 1);
    let common = common_type(p, common, arms.iter().map(|arm| &arm.body));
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
        if else_arm == Some(i) {
            // `else`の中では、調べた値を使わない
            push_il_drop_scopes(p, scope_count(p) - 1);
        }
        push_il_position(p);
        enter_block(p);
        if let Some(guard) = guard {
            gen_il_guarded(p, &pattern, guard, &matched, &source, &next_label)?;
        } else {
            gen_il_pattern(p, &pattern, &matched, &next_label, true)?;
            own_pattern(p, &pattern, &matched, &source)?;
        }
        let (body_token, body_result) = (body.token, body.result_token());
        let arm_ty = gen_il_branch(body, p, common.as_ref())?.get_type();
        leave_scope(p);
        p.push_il(Inst::Br(end_label.clone()));
        p.push_il_label(&next_label);
        if i > 0 && kind.is_if_let_without_else() && result.has_value() {
            missing_else(p.at(token), &result);
            return Err(());
        }
        result = result.unify(&arm_ty).ok_or_else(|| {
            mismatched_types(p.at(body_token), &result, &arm_ty);
            let mut results = results.iter().copied();
            if is_discarded(p, body_result, &result)
                || results.any(|token| is_discarded(p, token, &arm_ty))
            {
                p.at(body_token).help(REMOVE_SEMICOLON);
            }
        })?;
        results.push(body_result);
    }
    // 全ての値に当てはまる分岐があることは、`check_arms`で調べている
    push_il_unreachable(p);
    p.push_il_label(&end_label);
    if has_scope {
        leave_scope(p);
    }
    Ok(RRType::new(if ty == Type::Never { ty } else { result }))
}

/// 条件を付けたパターン。`A(x, _) | A(_, x) if x > 0`のように、変数に入れる値の選び方が複数ある場合は、
/// 条件が成り立つまで順番に試す
fn gen_il_guarded(
    p: &Program,
    pattern: &Pattern,
    guard: Node,
    matched: &Matched,
    source: &Source,
    fail: &str,
) -> Result<()> {
    if !pattern.has_variable_in_alternatives() {
        gen_il_pattern(p, pattern, matched, fail, true)?;
        gen_il_guard(p, guard)?;
        p.push_il(Inst::Brfalse(fail.to_string()));
        return own_pattern(p, pattern, matched, source);
    }
    let index = p.next_temporary();
    let Some(patterns) = pattern.expand(MAX_ALTERNATIVES) else {
        let at = p.at(pattern.token);
        report_error(
            at,
            Code::LimitExceeded,
            "this pattern with a condition has too many alternatives",
        );
        at.help("write an arm for each of the alternatives");
        return Err(());
    };
    let seq = label_seq();
    let label = |i: usize| {
        if i < patterns.len() {
            format!("IL_or{seq}_{i}")
        } else {
            fail.to_string()
        }
    };
    let guard_label = format!("IL_guard{seq}");
    let matched_label = format!("IL_matched{seq}");
    for (i, pattern) in patterns.iter().enumerate() {
        p.push_il_label(&label(i));
        gen_il_pattern(p, pattern, matched, &label(i + 1), true)?;
        p.push_il(Inst::LdcI4(i as i32 + 1));
        p.push_il(Inst::Stloc(index.clone()));
        p.push_il(Inst::Br(guard_label.clone()));
    }
    p.push_il_label(&guard_label);
    gen_il_guard(p, guard)?;
    p.push_il(Inst::Brtrue(matched_label.clone()));
    for i in 1..patterns.len() {
        p.push_il(Inst::Ldloc(index.clone()));
        p.push_il(Inst::LdcI4(i as i32));
        p.push_il(Inst::Beq(label(i)));
    }
    p.push_il(Inst::Br(fail.to_string()));
    p.push_il_label(&matched_label);
    if !moves_value(p, pattern) {
        return Ok(());
    }
    // 値を移動した場所は、当てはまったパターンによって違う
    let owned_label = format!("IL_owned{seq}");
    for (i, pattern) in patterns.iter().enumerate() {
        let next = format!("IL_own{seq}_{i}");
        p.push_il(Inst::Ldloc(index.clone()));
        p.push_il(Inst::LdcI4(i as i32 + 1));
        p.push_il(Inst::BneUn(next.clone()));
        own_pattern(p, pattern, matched, source)?;
        p.push_il(Inst::Br(owned_label.clone()));
        p.push_il_label(&next);
    }
    p.push_il_label(&owned_label);
    Ok(())
}

/// `match`などで調べる値を、一時的な変数に入れる。調べる場所と、元の場所を返す
/// `expect`は、変数の型。`None`の場合は、値と同じ型になる。`is_target`は、参照の代わりに、参照先のアドレスを入れるか
fn gen_il_scrutinee(
    p: &Program,
    expr: Node,
    expect: Option<&Type>,
    is_target: bool,
) -> Result<(Matched, Source)> {
    if is_target && let Some(ty @ Type::Ptr(..)) = type_of(p, &expr) {
        // 参照先のアドレスを入れて、参照先の値をコピーしないようにする
        gen_il(expr, p, Access::Reference)?;
        let variable = p.next_temporary();
        p.push_il(Inst::Stloc(variable.clone()));
        return Ok((Matched::at_target(variable, ty), Source::Fixed));
    }
    let is_place = expr.denotes_place();
    let root = drops::root_of(p, &expr);
    let ty = if is_place {
        gen_il_read(expr, p, 0)?
    } else {
        gen_il_operand(expr, p, 0)?
    };
    if let Some(expect) = expect {
        push_il_reborrow(p, expect, &ty.get_type());
    }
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
    Ok((Matched::new(variable, ty.get_type()), source))
}

/// `let (a, b) = t;`。`ty`は、パターンで調べる値の型。`els`は、当てはまらない場合に実行するブロック
pub(super) fn gen_il_let_pattern(
    token: &[Token],
    p: &Program,
    kind: MatchKind,
    pattern: Pattern,
    ty: &Type,
    init: Node,
    els: Option<Node>,
) -> Result<RRType> {
    drops::extend_temporary(p, &init);
    let is_target = init.is_fixed_variable();
    let (mut matched, source) = gen_il_scrutinee(p, init, Some(ty), is_target)?;
    let init_ty = matched.ty.clone();
    check_type(p.at(token), ty, &init_ty);
    let others = Pattern {
        kind: PatternKind::Wildcard,
        token: pattern.token,
    };
    let patterns = std::iter::once(pattern).chain(els.is_some().then_some(others));
    let arms = patterns.map(|pattern| Arm {
        pattern,
        guard: None,
        body: new_empty_node(),
    });
    let arms = arms.collect::<Vec<_>>();
    check_arms(p, kind, token, ty, &arms);
    // `els`がない場合は、全ての値に当てはまるパターンだけなので、実際には移動しない
    let seq = label_seq();
    let fail_label = format!("IL_let{seq}");
    matched.ty = ty.clone();
    gen_il_pattern(p, &arms[0].pattern, &matched, &fail_label, true)?;
    own_pattern(p, &arms[0].pattern, &matched, &source)?;
    let Some(els) = els else {
        p.push_il_label(&fail_label);
        return Ok(init_ty.without_value());
    };
    let end_label = format!("IL_end{seq}");
    p.push_il(Inst::Br(end_label.clone()));
    p.push_il_label(&fail_label);
    let els_token = els.result_token();
    enter_statement(p);
    let els_ty = gen_il(els, p, Access::Value)?.get_type();
    leave_scope(p);
    if els_ty != Type::Never {
        let at = p.at(els_token);
        report_error(
            at,
            Code::ElseContinues,
            "the `else` block of `let` must not continue to the next statement, because the variables have no values",
        );
        at.help("end the block with `return`, `break`, `continue` or `panic!`");
        return Err(());
    }
    push_il_unreachable(p);
    p.push_il_label(&end_label);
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
        mismatched_types(p.at(token), &Type::Unit, &ty);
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
    let (expect, actual) = (func_retty.get_type(), rettype?.get_type());
    let rettype = push_il_result(p, token, &expect, &actual);
    if !expect.accepts_erased(&actual) {
        p.at(token)
            .help_if_none(suggest_return(p, &func_retty, &actual));
    }
    if p.returns_unit.get() && rettype == Type::Unit {
        push_il_unit(p);
    }
    // 残っている値の後始末は、`finally`で行う
    p.push_il(Inst::Ret);
    Ok(RRType::new(Type::Never))
}

/// `func_retty`を返す関数で、`actual`型の値を`return`で返せない場合の、直し方
fn suggest_return(p: &Program, func_retty: &RRType, actual: &Type) -> Option<Help> {
    if *actual == Type::Unit {
        return Some("write the value to return: `return x;`".into());
    }
    if !func_retty.is_type(&Type::Unit) {
        return None;
    }
    let is_main = p
        .main()
        .is_some_and(|main| main.rettype.is_same(func_retty));
    Some(if is_main {
        "`main` cannot return this value, so write only `return;`".into()
    } else {
        suggest_rettype(actual).into()
    })
}

/// 値を返すのに、`-> i32`などを書いていない関数の、直し方
pub(super) fn suggest_rettype(actual: &Type) -> String {
    format!("write the type of the result after the parameters: `-> {actual}`")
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
    let token = expr.token;
    let discarded = Discarded::new(p, &expr);
    let ty = gen_il(expr, p, Access::Value)?;
    if ty.get_type().has_value() {
        (p.discarded.borrow_mut()).insert(token.as_ptr(), ty.get_type());
        discarded.check(p, &ty.get_type());
        push_il_discard(p, &ty.get_type());
    }
    Ok(ty.get_type().without_value())
}
