//! `for`文
//!
//! 整数と`char`の範囲、`Vec`、配列は、`while`と同じように、番号を1つずつ増やしながら繰り返す。
//! `Iterator`を実装している型は、`next`が`None`を返すまで繰り返す。
//! `HashMap`などの、標準ライブラリの`Collection`を実装している型は、値を移動する場合はイテレータに変換し、
//! 参照の場合は、番号を使って1つずつ参照する。
//! .NETのコレクションは、`IEnumerable<T>`の関数を呼び出して繰り返し、ループを抜ける時に`Dispose`を呼び出す

use crate::analysis::coverage::check_arms;
use crate::analysis::typing::for_loop::{Enumeration, collection_fn, iterator_next, report_iter};
use crate::codegen::call::{gen_il_result, push_il_owned_content, push_il_trait_fn};
use crate::codegen::control::{break_label, continue_label, gen_il_loop_body};
use crate::codegen::debug::push_il_position;
use crate::codegen::drops::{enter_block, enter_statement, leave_scope, scope_count};
use crate::codegen::field::push_il_ldfld;
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::pattern::{Matched, Source, gen_il_pattern, own_pattern, push_il_variant_tag};
use crate::codegen::reference::{push_il_deref, push_il_load_target, push_il_target, target_of};
use crate::codegen::variable::{push_il_element, push_il_len};
use crate::codegen::{drops, gen_il, gen_il_operand};
use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, RefKind, Type};
use crate::syntax::ast::{Access, Node, NodeKind};
use crate::syntax::pattern::{Arm, MatchKind};
use crate::syntax::token::Token;

/// スタックにあるオブジェクトの、引数のない関数を呼び出す
fn push_il_callvirt(p: &Program, callee: &Callee) {
    p.push_il(Inst::Callvirt(IlMethod::instance(
        &callee.to_il_rettype(),
        &callee.owner.as_ref().unwrap().to_il_owner(),
        &callee.name,
        &[],
    )));
}

/// 繰り返す値の後始末は、ループを抜けた後で行う
pub fn gen_il_for(p: &Program, iter: Node, arm: Arm, loop_seq: usize) -> Result<RRType> {
    enter_statement(p);
    let ty = gen_il_loop(p, iter, arm, loop_seq)?;
    leave_scope(p);
    Ok(ty)
}

fn gen_il_loop(p: &Program, iter: Node, arm: Arm, loop_seq: usize) -> Result<RRType> {
    let next_label = format!("IL_next{loop_seq}");
    let break_label = break_label(loop_seq);
    if let NodeKind::Range {
        begin,
        end,
        is_inclusive,
        callee,
    } = iter.kind
    {
        let token = iter.token;
        let (begin_ty, counter) = gen_il_temporary(p, *begin)?;
        let (end_ty, last) = gen_il_temporary(p, *end)?;
        if [&begin_ty, &end_ty].contains(&&Type::Never) {
            return gen_il_unreachable_body(p, arm, loop_seq);
        }
        let Some(ty) = begin_ty.unify(&end_ty) else {
            report_error(
                p.at(token),
                Code::MismatchedTypes,
                &format!(
                    "the types of both ends of the range are different: `{begin_ty}` and `{end_ty}`"
                ),
            );
            return Err(());
        };
        let callee = callee.take();
        if callee.is_none() && !matches!(ty, Type::Numeric(_) | Type::Char) {
            report_error(
                p.at(token),
                Code::NotIterable,
                &format!("cannot iterate over a range of `{ty}`"),
            );
            if let Some(help) = p.suggest_impl(&ty, &StdTrait::Step.ty()) {
                p.at(token).suggest(help);
            }
            return Err(());
        }
        p.push_il(Inst::Ldloc(counter.clone()));
        p.push_il(Inst::Ldloc(last.clone()));
        if let Some(callee) = callee {
            let range = push_il_trait_fn(p.at(token), p, callee)?.get_type();
            return gen_il_iterator(p, token, &range, true, arm, loop_seq);
        }
        let is_unsigned = ty.is_unsigned();
        let bge = if is_unsigned { Inst::BgeUn } else { Inst::Bge };
        p.push_il(match (is_inclusive, is_unsigned) {
            (true, true) => Inst::BgtUn(break_label.clone()),
            (true, false) => Inst::Bgt(break_label.clone()),
            (false, _) => bge(break_label.clone()),
        });
        p.push_il_label(&next_label);
        gen_il_body(
            p,
            token,
            arm,
            Matched::new(counter.clone(), ty.clone()),
            loop_seq,
        )?;
        p.push_il_label(&continue_label(loop_seq));
        push_il_position(p);
        p.push_il(Inst::Ldloc(counter.clone()));
        if is_inclusive {
            // `end`が最大の値の場合でも、あふれる前に終わる
            p.push_il(Inst::Ldloc(last.clone()));
            p.push_il(bge(break_label.clone()));
            p.push_il(Inst::Ldloc(counter.clone()));
        }
        p.push_il(match ty {
            Type::Numeric(ty) if ty.is_long() => Inst::LdcI8(1),
            _ => Inst::LdcI4(1),
        });
        p.push_il(Inst::Add);
        match ty {
            Type::Char => p.push_il(Inst::ConvU2),
            Type::Numeric(ty) if ty.is_small() => p.push_il(ty.conv_inst()),
            _ => (),
        }
        p.push_il(Inst::Stloc(counter.clone()));
        if is_inclusive {
            p.push_il(Inst::Br(next_label.clone()));
        } else {
            p.push_il(Inst::Ldloc(counter.clone()));
            p.push_il(Inst::Ldloc(last.clone()));
            let blt = if is_unsigned { Inst::BltUn } else { Inst::Blt };
            p.push_il(blt(next_label));
        }
        p.push_il_label(&break_label);
        return Ok(RRType::new(Type::Unit));
    }

    let token = iter.token;
    let ty = gen_il(iter, p, Access::Value)?.get_type();
    if ty == Type::Never {
        return gen_il_unreachable_body(p, arm, loop_seq);
    }
    if p.implements(&ty.clone().auto_deref(), StdTrait::Collection)
        && ty.ref_kind() != Some(RefKind::Mut)
    {
        return gen_il_collection(p, token, ty, arm, loop_seq);
    }
    let mut vec_ty = push_il_deref(p, &ty);
    if let Type::Owned(class) = &vec_ty
        && !p.implements(&vec_ty, StdTrait::Iterator)
    {
        // .NETのコレクションは、中のインスタンスを使って繰り返す
        if !matches!(ty, Type::Ptr(..)) {
            drops::guard(p, &vec_ty, false);
        }
        push_il_owned_content(p, &vec_ty);
        vec_ty = class.get_type();
    }
    let Some(item_ty) = vec_ty.element() else {
        if p.implements(&vec_ty, StdTrait::Iterator) {
            let is_owned = !matches!(ty, Type::Ptr(..));
            return gen_il_iterator(p, token, &vec_ty, is_owned, arm, loop_seq);
        }
        let Some(enumeration) = Enumeration::new(p, token, &vec_ty) else {
            // 型検査の後で、`Iterator`の条件を満たさない型に決まった
            report_iter(p, token, &vec_ty, &[]);
            return Err(());
        };
        return gen_il_enumeration(p, token, &vec_ty, enumeration?, arm, loop_seq);
    };
    let [items, index, item] = [p.next_temporary(), p.next_temporary(), p.next_temporary()];
    let ref_kind = ty.ref_kind();
    p.push_il(Inst::Stloc(items.clone()));
    p.push_il(Inst::LdcI4(0));
    p.push_il(Inst::Stloc(index.clone()));
    // 値を移動する場合は、まだ取り出していない値の後始末をする
    let moves_items = ref_kind.is_none() && drops::is_droppable(p, &item_ty.get_type());
    if moves_items {
        drops::own_rest(p, &items, &index, &item_ty.get_type());
    }
    p.push_il_label(&next_label);
    // 本体で長さが変わってもよいように、毎回調べる
    p.push_il(Inst::Ldloc(index.clone()));
    p.push_il(Inst::Ldloc(items.clone()));
    push_il_len(p, &vec_ty);
    p.push_il(Inst::Bge(break_label.clone()));
    p.push_il(Inst::Ldloc(items.clone()));
    p.push_il(Inst::Ldloc(index.clone()));
    push_il_element(p, &vec_ty, ref_kind.is_some());
    p.push_il(Inst::Stloc(item.clone()));
    let push_il_increment = || {
        p.push_il(Inst::Ldloc(index.clone()));
        p.push_il(Inst::LdcI4(1));
        p.push_il(Inst::Add);
        p.push_il(Inst::Stloc(index.clone()));
    };
    if moves_items {
        push_il_increment();
    }
    let ty = match ref_kind {
        Some(kind) => Type::Ptr(kind, item_ty),
        None => item_ty.get_type(),
    };
    let item = match ref_kind {
        Some(RefKind::Shared) => Matched::at_target(item, ty),
        _ => Matched::new(item, ty),
    };
    gen_il_body(p, token, arm, item, loop_seq)?;
    p.push_il_label(&continue_label(loop_seq));
    push_il_position(p);
    if !moves_items {
        push_il_increment();
    }
    p.push_il(Inst::Br(next_label.clone()));
    p.push_il_label(&break_label);
    Ok(RRType::new(Type::Unit))
}

/// スタックにある、標準ライブラリの`Collection`を実装している値か、その参照を繰り返す
fn gen_il_collection(
    p: &Program,
    token: &[Token],
    ty: Type,
    arm: Arm,
    loop_seq: usize,
) -> Result<RRType> {
    let Type::Ptr(mut kind, mut target) = ty else {
        let into_items = collection_fn(p, &ty, "into_items");
        let items_ty = push_il_trait_fn(p.at(token), p, into_items)?.get_type();
        return gen_il_iterator(p, token, &items_ty, true, arm, loop_seq);
    };
    while let Type::Ptr(inner_kind, inner) = target_of(kind, &target) {
        push_il_load_target(p, kind, &target);
        (kind, target) = (inner_kind, inner);
    }
    let target_ty = target.get_type();
    let [items, index, item] = [p.next_temporary(), p.next_temporary(), p.next_temporary()];
    let next_label = format!("IL_next{loop_seq}");
    let break_label = break_label(loop_seq);
    let push_il_call = |name: &str| {
        let callee = collection_fn(p, &target_ty, name);
        p.push_il(Inst::Ldloca(items.clone()));
        push_il_target(p, kind, &target);
        p.push_il(Inst::Ldloc(index.clone()));
        push_il_trait_fn(p.at(token), p, callee)
    };
    p.push_il(Inst::Stloc(items.clone()));
    p.push_il(Inst::LdcI4(0));
    p.push_il(Inst::Stloc(index.clone()));
    p.push_il_label(&next_label);
    push_il_call("next_index")?;
    p.push_il(Inst::Stloc(index.clone()));
    p.push_il(Inst::Ldloc(index.clone()));
    p.push_il(Inst::LdcI4(0));
    p.push_il(Inst::Blt(break_label.clone()));
    let item_ty = push_il_call("at")?.get_type();
    p.push_il(Inst::Stloc(item.clone()));
    gen_il_body(p, token, arm, Matched::new(item, item_ty), loop_seq)?;
    p.push_il_label(&continue_label(loop_seq));
    push_il_position(p);
    p.push_il(Inst::Ldloc(index.clone()));
    p.push_il(Inst::LdcI4(1));
    p.push_il(Inst::Add);
    p.push_il(Inst::Stloc(index.clone()));
    p.push_il(Inst::Br(next_label.clone()));
    p.push_il_label(&break_label);
    Ok(RRType::new(Type::Unit))
}

/// スタックにある、`Iterator`を実装している値を繰り返す
fn gen_il_iterator(
    p: &Program,
    token: &[Token],
    ty: &Type,
    is_owned: bool,
    arm: Arm,
    loop_seq: usize,
) -> Result<RRType> {
    let [iterator, next, item] = [p.next_temporary(), p.next_temporary(), p.next_temporary()];
    let (continue_label, break_label) = (continue_label(loop_seq), break_label(loop_seq));
    p.push_il(Inst::Stloc(iterator.clone()));
    if is_owned {
        drops::own_temporary(p, &iterator, ty, false);
    }
    p.push_il_label(&continue_label);
    p.push_il(Inst::Ldloca(iterator.clone()));
    let next_ty = push_il_trait_fn(p.at(token), p, iterator_next(p, ty))?.get_type();
    p.push_il(Inst::Stloc(next.clone()));
    p.push_il(Inst::Ldloca(next.clone()));
    push_il_variant_tag(p, &next_ty);
    let some = p.variant_index(&next_ty, "Some");
    p.push_il(Inst::LdcI4(some as i32));
    p.push_il(Inst::BneUn(break_label.clone()));
    for field in p.variant_slots(&next_ty, some) {
        p.push_il(Inst::Ldloca(next.clone()));
        push_il_ldfld(p, Access::Value, &next_ty, &field.borrow());
    }
    p.push_il(Inst::Stloc(item.clone()));
    gen_il_body(
        p,
        token,
        arm,
        Matched::new(item, next_ty.type_args()[0].get_type()),
        loop_seq,
    )?;
    p.push_il(Inst::Br(continue_label.clone()));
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
        p.push_il(Inst::Box(ty.to_ilstr()));
    }
    push_il_callvirt(p, &start);
    p.push_il(Inst::Stloc(enumerator.clone()));
    drops::own_foreign(
        p,
        &[Inst::Ldloc(enumerator.clone())],
        &[Inst::Callvirt(IlMethod::instance(
            "void",
            "[System.Runtime]System.IDisposable",
            "Dispose",
            &[],
        ))],
    );
    p.push_il_label(&continue_label);
    p.push_il(Inst::Ldloc(enumerator.clone()));
    p.push_il(Inst::Callvirt(IlMethod::instance(
        "bool",
        "[System.Runtime]System.Collections.IEnumerator",
        "MoveNext",
        &[],
    )));
    p.push_il(Inst::Brfalse(break_label.clone()));
    p.push_il(Inst::Ldloc(enumerator.clone()));
    push_il_callvirt(p, &current);
    let item_ty = gen_il_result(p, &current, false).get_type();
    p.push_il(Inst::Stloc(item.clone()));
    gen_il_body(p, token, arm, Matched::new(item, item_ty), loop_seq)?;
    p.push_il(Inst::Br(continue_label.clone()));
    p.push_il_label(&break_label);
    Ok(RRType::new(Type::Unit))
}

/// 式の値を、一時的な変数に入れる。値の型と、変数の名前を返す
fn gen_il_temporary(p: &Program, expr: Node) -> Result<(Type, String)> {
    let ty = gen_il_operand(expr, p, 0)?.get_type();
    let name = p.next_temporary();
    if ty != Type::Never {
        p.push_il(Inst::Stloc(name.clone()));
    }
    Ok((ty, name))
}

/// 繰り返す値の式が`return`などで終わる場合の本体。誤りがないかを調べるために、実行しなくても出力する
fn gen_il_unreachable_body(p: &Program, arm: Arm, loop_seq: usize) -> Result<RRType> {
    gen_il_loop_body(p, arm.body, loop_seq, scope_count(p))?;
    p.push_il_label(&continue_label(loop_seq));
    p.push_il_label(&break_label(loop_seq));
    Ok(RRType::new(Type::Never))
}

/// `matched`の値をパターンの変数に入れて、本体を実行する
fn gen_il_body(
    p: &Program,
    token: &[Token],
    arm: Arm,
    matched: Matched,
    loop_seq: usize,
) -> Result<()> {
    let Matched { variable, ty, .. } = &matched;
    // 全ての値に当てはまるパターンだけなので、`fail`には移動しない
    check_arms(p, MatchKind::For, token, ty, std::slice::from_ref(&arm));
    let scopes = scope_count(p);
    enter_block(p);
    let source = drops::own_temporary(p, variable, ty, false)
        .map_or(Source::Fixed, |owned| Source::Temporary(owned, vec![]));
    gen_il_pattern(p, &arm.pattern, &matched, &break_label(loop_seq), true)?;
    own_pattern(p, &arm.pattern, &matched, &source)?;
    gen_il_loop_body(p, arm.body, loop_seq, scopes)?;
    leave_scope(p);
    Ok(())
}
