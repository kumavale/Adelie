//! `for`文
//!
//! 範囲と`Vec`は、`while`と同じように、番号を1つずつ増やしながら繰り返す。
//! `Iterator`を実装している型は、`next`が`None`を返すまで繰り返す。
//! .NETのコレクションは、`IEnumerable<T>`の関数を呼び出して繰り返す。この言語には例外を受け取る方法がないので、
//! `Dispose`は、`try`と`finally`を使わずに、ループを抜ける場所ごとに呼び出す

use crate::analysis::coverage::check_arms;
use crate::analysis::typing::for_loop::{Enumeration, iterator_next, report_iter};
use crate::codegen::call::{gen_il_result, push_il_trait_fn};
use crate::codegen::control::{break_label, continue_label, gen_il_loop_body};
use crate::codegen::field::push_il_ldfld;
use crate::codegen::pattern::{Matched, gen_il_pattern, push_il_variant_tag};
use crate::codegen::variable::{push_il_deref, push_il_element};
use crate::codegen::{gen_il, gen_il_operand};
use crate::error::{Result, e0000};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::traits::StdTrait;
use crate::program::types::{Numeric, RRType, Type};
use crate::syntax::ast::{Access, Node, NodeKind};
use crate::syntax::pattern::{Arm, MatchKind};
use crate::syntax::token::Token;

/// スタックにあるオブジェクトの、引数のない関数を呼び出す
fn push_il_callvirt(p: &Program, callee: &Callee) {
    let owner = callee.owner.as_ref().unwrap().to_il_owner();
    p.push_il_text(format!(
        "callvirt instance {} {owner}::'{}'()",
        callee.to_il_rettype(),
        callee.name
    ));
}

/// `for`で使った、変数`enumerator`の`IEnumerator<T>`の後始末をする
pub fn push_il_dispose(p: &Program, enumerator: &str) {
    p.push_il_text(format!("ldloc {enumerator}"));
    p.push_il_text("callvirt instance void [System.Runtime]System.IDisposable::Dispose()");
}

pub fn gen_il_for(p: &Program, iter: Node, arm: Arm, loop_seq: usize) -> Result<RRType> {
    let next_label = format!("IL_next{loop_seq}");
    let break_label = break_label(loop_seq);
    let push = |inst: String| p.push_il_text(inst);
    if let NodeKind::Range {
        begin,
        end,
        is_inclusive,
        ..
    } = iter.kind
    {
        let token = iter.token;
        let (begin_ty, counter) = gen_il_temporary(p, *begin)?;
        let (end_ty, last) = gen_il_temporary(p, *end)?;
        if [&begin_ty, &end_ty].contains(&&Type::Never) {
            return gen_il_unreachable_body(p, arm, loop_seq);
        }
        let Some(ty) = begin_ty.unify(&end_ty) else {
            e0000(
                p.at(token),
                &format!(
                    "the types of both ends of the range are different: `{begin_ty}` and `{end_ty}`"
                ),
            );
            return Err(());
        };
        if !matches!(ty, Type::Numeric(_) | Type::Char) {
            e0000(
                p.at(token),
                &format!("cannot iterate over a range of `{ty}`"),
            );
            p.at(token)
                .help("the ends of the range must be `i32`, `i64` or `char`");
            return Err(());
        }
        push(format!("ldloc {counter}"));
        push(format!("ldloc {last}"));
        push(format!(
            "{} {break_label}",
            if is_inclusive { "bgt" } else { "bge" }
        ));
        p.push_il_label(&next_label);
        gen_il_body(p, token, arm, &counter, &ty, loop_seq, None)?;
        p.push_il_label(&continue_label(loop_seq));
        push(format!("ldloc {counter}"));
        if is_inclusive {
            // `end`が最大の値の場合でも、あふれる前に終わる
            push(format!("ldloc {last}"));
            push(format!("bge {break_label}"));
            push(format!("ldloc {counter}"));
        }
        push(
            if ty == Type::Numeric(Numeric::I64) {
                "ldc.i8 1"
            } else {
                "ldc.i4 1"
            }
            .to_string(),
        );
        push("add".to_string());
        if ty == Type::Char {
            push("conv.u2".to_string());
        }
        push(format!("stloc {counter}"));
        if is_inclusive {
            push(format!("br {next_label}"));
        } else {
            push(format!("ldloc {counter}"));
            push(format!("ldloc {last}"));
            push(format!("blt {next_label}"));
        }
        p.push_il_label(&break_label);
        return Ok(RRType::new(Type::Unit));
    }

    let token = iter.token;
    let ty = gen_il(iter, p, Access::Value)?.get_type();
    if ty == Type::Never {
        return gen_il_unreachable_body(p, arm, loop_seq);
    }
    let vec_ty = push_il_deref(p, &ty);
    let Type::Vec(item_ty) = &vec_ty else {
        if p.implements(&vec_ty, StdTrait::Iterator) {
            return gen_il_iterator(p, token, &vec_ty, arm, loop_seq);
        }
        let Some(enumeration) = Enumeration::new(p, token, &vec_ty) else {
            // 型検査の後で、`Iterator`の条件を満たさない型に決まった
            report_iter(p, token, &vec_ty);
            return Err(());
        };
        return gen_il_enumeration(p, token, &vec_ty, enumeration?, arm, loop_seq);
    };
    let [items, index, item] = [p.next_temporary(), p.next_temporary(), p.next_temporary()];
    let is_ref = matches!(ty, Type::Ptr(_));
    push(format!("stloc {items}"));
    push("ldc.i4 0".to_string());
    push(format!("stloc {index}"));
    p.push_il_label(&next_label);
    // 本体で長さが変わってもよいように、毎回調べる
    push(format!("ldloc {index}"));
    push(format!("ldloc {items}"));
    push(format!(
        "call instance int32 {}::get_Count()",
        vec_ty.to_ilstr()
    ));
    push(format!("bge {break_label}"));
    push(format!("ldloc {items}"));
    push(format!("ldloc {index}"));
    push_il_element(p, &vec_ty, is_ref);
    push(format!("stloc {item}"));
    let ty = if is_ref {
        Type::Ptr(item_ty.clone())
    } else {
        item_ty.get_type()
    };
    gen_il_body(p, token, arm, &item, &ty, loop_seq, None)?;
    p.push_il_label(&continue_label(loop_seq));
    push(format!("ldloc {index}"));
    push("ldc.i4 1".to_string());
    push("add".to_string());
    push(format!("stloc {index}"));
    push(format!("br {next_label}"));
    p.push_il_label(&break_label);
    Ok(RRType::new(Type::Unit))
}

/// スタックにある、`Iterator`を実装している値を繰り返す
fn gen_il_iterator(
    p: &Program,
    token: &[Token],
    ty: &Type,
    arm: Arm,
    loop_seq: usize,
) -> Result<RRType> {
    let [iterator, next, item] = [p.next_temporary(), p.next_temporary(), p.next_temporary()];
    let (continue_label, break_label) = (continue_label(loop_seq), break_label(loop_seq));
    let push = |inst: String| p.push_il_text(inst);
    push(format!("stloc {iterator}"));
    p.push_il_label(&continue_label);
    push(format!("ldloca {iterator}"));
    let next_ty = push_il_trait_fn(p.at(token), p, iterator_next(p, ty))?.get_type();
    push(format!("stloc {next}"));
    push(format!("ldloca {next}"));
    push_il_variant_tag(p, &next_ty);
    let some = p.variant_index(&next_ty, "Some");
    push(format!("ldc.i4 {some}"));
    push(format!("bne.un {break_label}"));
    for field in p.variant_slots(&next_ty, some) {
        push(format!("ldloca {next}"));
        push_il_ldfld(p, Access::Value, &next_ty, &field.borrow());
    }
    push(format!("stloc {item}"));
    gen_il_body(
        p,
        token,
        arm,
        &item,
        &next_ty.type_args()[0].get_type(),
        loop_seq,
        None,
    )?;
    push(format!("br {continue_label}"));
    p.push_il_label(&break_label);
    Ok(RRType::new(Type::Unit))
}

/// スタックにある.NETのコレクションの値を繰り返す
fn gen_il_enumeration(
    p: &Program,
    token: &[Token],
    ty: &Type,
    enumeration: Enumeration,
    arm: Arm,
    loop_seq: usize,
) -> Result<RRType> {
    let Enumeration { start, current } = enumeration;
    let [enumerator, item] = [p.next_temporary(), p.next_temporary()];
    let (continue_label, break_label) = (continue_label(loop_seq), break_label(loop_seq));
    if ty.is_valuetype() {
        p.push_il_text(format!("box {}", ty.to_ilstr()));
    }
    push_il_callvirt(p, &start);
    p.push_il_text(format!("stloc {enumerator}"));
    p.push_il_label(&continue_label);
    p.push_il_text(format!("ldloc {enumerator}"));
    p.push_il_text(
        "callvirt instance bool [System.Runtime]System.Collections.IEnumerator::MoveNext()",
    );
    p.push_il_text(format!("brfalse {break_label}"));
    p.push_il_text(format!("ldloc {enumerator}"));
    push_il_callvirt(p, &current);
    let item_ty = gen_il_result(p, &current, false).get_type();
    p.push_il_text(format!("stloc {item}"));
    gen_il_body(p, token, arm, &item, &item_ty, loop_seq, Some(&enumerator))?;
    p.push_il_text(format!("br {continue_label}"));
    p.push_il_label(&break_label);
    push_il_dispose(p, &enumerator);
    Ok(RRType::new(Type::Unit))
}

/// 式の値を、一時的な変数に入れる。値の型と、変数の名前を返す
fn gen_il_temporary(p: &Program, expr: Node) -> Result<(Type, String)> {
    let ty = gen_il_operand(expr, p, 0)?.get_type();
    let name = p.next_temporary();
    if ty != Type::Never {
        p.push_il_text(format!("stloc {name}"));
    }
    Ok((ty, name))
}

/// 繰り返す値の式が`return`などで終わる場合の本体。誤りがないかを調べるために、実行しなくても出力する
fn gen_il_unreachable_body(p: &Program, arm: Arm, loop_seq: usize) -> Result<RRType> {
    gen_il_loop_body(p, arm.body, loop_seq, None)?;
    p.push_il_label(&continue_label(loop_seq));
    p.push_il_label(&break_label(loop_seq));
    Ok(RRType::new(Type::Never))
}

/// `item`の値をパターンの変数に入れて、本体を実行する
fn gen_il_body(
    p: &Program,
    token: &[Token],
    arm: Arm,
    item: &str,
    ty: &Type,
    loop_seq: usize,
    enumerator: Option<&str>,
) -> Result<()> {
    check_arms(p, MatchKind::For, token, ty, std::slice::from_ref(&arm));
    // 全ての値に当てはまるパターンだけなので、`fail`には移動しない
    gen_il_pattern(
        p,
        &arm.pattern,
        &Matched::new(item.to_string(), ty.clone()),
        &break_label(loop_seq),
    )?;
    gen_il_loop_body(p, arm.body, loop_seq, enumerator)?;
    Ok(())
}
