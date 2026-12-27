//! 構造体と`enum`の後始末をする関数
//!
//! `library/std.il`の`droppable`を実装して、値の型が実行時に決まる場合も、同じように後始末できるようにする

use crate::codegen::call::push_il_trait_fn;
use crate::codegen::drops::push_il_drop_value;
use crate::codegen::field::push_il_ldfld;
use crate::codegen::il::{IlFunc, IlFuncKind};
use crate::codegen::inst::Inst;
use crate::codegen::pattern::push_il_variant_tag;
use crate::error::Result;
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::Class;
use crate::program::drops::NeedsDrop;
use crate::program::object::Object;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::Access;
use std::cell::RefCell;
use std::rc::Rc;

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
    let mut is_generated = Ok(());
    let drop = p.capture_il(|| is_generated = push_il_drop_content(p, cl, &ty));
    if is_generated.is_err() {
        return vec![];
    }
    let gen_fn = |name: &str, rettype: &str, insts: Vec<Inst>| IlFunc {
        name: name.to_string(),
        kind: IlFuncKind::Virtual,
        is_static: false,
        is_entrypoint: false,
        is_sta_thread: false,
        is_inline: false,
        generics: vec![],
        rettype: rettype.to_string(),
        params: vec![],
        locals: vec![],
        insts,
        slots: vec![],
    };
    vec![
        gen_fn("<drop>", "void", drop),
        gen_fn("<has drop>", "bool", vec![Inst::LdcI4(has_drop.into())]),
    ]
}

/// `Drop`を実装している場合は`drop`を呼び出して、その後でフィールドの後始末をする
fn push_il_drop_content(p: &Program, cl: &Class, ty: &Type) -> Result<()> {
    if p.implements_drop(ty) {
        let tr = p.find_trait(&StdTrait::Drop.ty()).unwrap();
        let drop = &tr.functions[0];
        p.push_il(Inst::Ldarg(0));
        let callee = Callee::of_trait(tr.ty(), drop, RRType::new(ty.clone()));
        push_il_trait_fn(p.at(drop.token), p, callee)?;
    }
    let push_il_drop_fields = |fields: &[Rc<RefCell<Object>>]| {
        for field in fields {
            let field = field.borrow();
            let field_ty = field.ty.get_type();
            if p.needs_drop(&field_ty) != NeedsDrop::No {
                p.push_il(Inst::Ldarg(0));
                push_il_ldfld(p, Access::Value, ty, &field);
                push_il_drop_value(p, &field_ty);
            }
        }
    };
    let Some(variants) = &cl.variants else {
        push_il_drop_fields(&p.struct_fields(ty).unwrap_or_default());
        return Ok(());
    };
    for index in 0..variants.len() {
        let next = format!("IL_variant{index}");
        p.push_il(Inst::Ldarg(0));
        push_il_variant_tag(p, ty);
        p.push_il(Inst::LdcI4(index as i32));
        p.push_il(Inst::BneUn(next.clone()));
        push_il_drop_fields(&p.variant_slots(ty, index));
        p.push_il(Inst::Ret);
        p.push_il_label(&next);
    }
    Ok(())
}
