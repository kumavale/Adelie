//! 構造体と`enum`の後始末をする関数
//!
//! `library/std.il`の`droppable`を実装して、値の型が実行時に決まる場合も、同じように後始末できるようにする

use crate::codegen::call::push_il_trait_fn;
use crate::codegen::drops::{drop_all, drop_place};
use crate::codegen::field::field_address;
use crate::codegen::il::{IlFunc, IlFuncKind};
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::pattern::variant_tag;
use crate::error::Result;
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::Class;
use crate::program::drops::NeedsDrop;
use crate::program::object::Object;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use std::cell::RefCell;
use std::rc::Rc;

/// 後始末をどこまで行ったかを入れる変数
const STEP: &str = "step";
/// 後始末の途中で発生した、最初の例外を入れる変数
const FAILURE: &str = "failure";
const EXCEPTION: &str = "class [System.Runtime]System.Exception";

/// `cl`の値の後始末をする関数。必要ない型の場合は空になる
pub fn gen_glue(p: &Program, cl: &Class) -> Vec<IlFunc> {
    let ty = cl.ty();
    if p.needs_drop(&ty) == NeedsDrop::No {
        return vec![];
    }
    let has_drop = p.has_drop(&ty);
    if has_drop {
        p.uses_drop.set(true);
    }
    let Ok((locals, drop)) = gen_drop_content(p, cl, &ty) else {
        return vec![];
    };
    let gen_fn = |name: &str, rettype: &str, locals: Vec<String>, insts: Vec<Inst>| IlFunc {
        name: name.to_string(),
        kind: IlFuncKind::Virtual,
        is_static: false,
        is_entrypoint: false,
        is_sta_thread: false,
        is_inline: false,
        generics: vec![],
        rettype: rettype.to_string(),
        params: vec![],
        locals,
        insts,
        slots: vec![],
    };
    vec![
        gen_fn("<drop>", "void", locals, drop),
        gen_fn(
            "<has drop>",
            "bool",
            vec![],
            vec![Inst::LdcI4(has_drop.into())],
        ),
    ]
}

/// `Drop`を実装している場合は`drop`を呼び出して、その後でフィールドの後始末をする。必要な変数の宣言と、命令を返す
fn gen_drop_content(p: &Program, cl: &Class, ty: &Type) -> Result<(Vec<String>, Vec<Inst>)> {
    let mut own = vec![];
    if p.implements_drop(ty) {
        let tr = p.find_trait(&StdTrait::Drop.ty()).unwrap();
        let drop = &tr.functions[0];
        let callee = Callee::of_trait(tr.ty(), drop, RRType::new(ty.clone()));
        let mut result = Err(());
        own.push(p.capture_il(|| {
            p.push_il(Inst::Ldarg(0));
            result = push_il_trait_fn(p.at(drop.token), p, callee);
        }));
        result?;
    }
    let drop_fields = |fields: Vec<Rc<RefCell<Object>>>| {
        let mut drops = vec![];
        for field in fields {
            let field = field.borrow();
            let place = [&[Inst::Ldarg(0)], &field_address(ty, &field)[..]].concat();
            drop_place(p, &field.ty.get_type(), place, &mut drops);
        }
        drops
    };
    // `enum`の場合は、値の番号ごとのフィールド
    let fields = match &cl.variants {
        None => vec![drop_fields(p.struct_fields(ty).unwrap_or_default())],
        Some(variants) => (0..variants.len())
            .map(|index| drop_fields(p.variant_slots(ty, index)))
            .collect(),
    };
    // 1つだけの場合は、途中で例外が発生しても、残っているものはない
    let is_single = fields.iter().all(|drops| own.len() + drops.len() < 2);
    let mut seq = 0;
    let mut number = |drops: Vec<Vec<Inst>>, start: usize| {
        if is_single {
            return drops.concat();
        }
        let mut insts = vec![];
        for (drop, step) in drops.into_iter().zip(start as i32..) {
            seq += 1;
            let next = format!("IL_step{seq}");
            // 既に行ったものは飛ばす
            insts.extend([
                Inst::Ldloc(STEP.to_string()),
                Inst::LdcI4(step),
                Inst::Bgt(next.clone()),
                Inst::LdcI4(step + 1),
                Inst::Stloc(STEP.to_string()),
            ]);
            insts.extend(drop);
            insts.push(Inst::Label(next));
        }
        insts
    };
    let start = own.len();
    let mut insts = number(own, 0);
    for (index, drops) in fields.into_iter().enumerate() {
        if cl.variants.is_none() {
            insts.extend(number(drops, start));
        } else if !drops.is_empty() {
            let next = format!("IL_variant{index}");
            insts.extend([
                Inst::Ldarg(0),
                Inst::Ldfld(variant_tag(ty)),
                Inst::LdcI4(index as i32),
                Inst::BneUn(next.clone()),
            ]);
            insts.extend(number(drops, start));
            insts.push(Inst::Label(next));
        }
    }
    if is_single {
        return Ok((vec![], insts));
    }
    // 最初の例外を残しておいて、最後にもう一度発生させる
    let runtime_fn = |name, params: &[&str]| {
        Inst::Call(IlMethod::new("void", "[adelie_std]'std'", name, params))
    };
    let failure = || FAILURE.to_string();
    let keep = runtime_fn("keep_first", &[EXCEPTION, &format!("{EXCEPTION}&")]);
    let mut insts = drop_all(insts, &[Inst::Ldloca(failure()), keep]);
    insts.extend([Inst::Ldloc(failure()), runtime_fn("rethrow", &[EXCEPTION])]);
    let locals = vec![
        format!("int32 '{STEP}'"),
        format!("{EXCEPTION} '{FAILURE}'"),
    ];
    Ok((locals, insts))
}
