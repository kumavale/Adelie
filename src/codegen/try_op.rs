//! 演算子`?`のコード生成

use crate::analysis::typing::try_op::{Fallible, question};
use crate::codegen::call::push_il_constructor;
use crate::codegen::control::{push_il_dispose_loops, push_il_unwind};
use crate::codegen::field::push_il_ldfld;
use crate::codegen::gen_il;
use crate::codegen::pattern::push_il_variant_tag;
use crate::codegen::unit::push_il_drop_unit;
use crate::error::{Result, e0000};
use crate::program::Program;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Node};
use crate::syntax::token::Token;

pub fn gen_il_try(token: &[Token], p: &Program, expr: Node, func_retty: &RRType) -> Result<RRType> {
    let ty = gen_il(expr, p, Access::Value)?.get_type();
    let variable = p.next_temporary();
    p.push_il_text(format!("stloc {variable}"));
    if ty == Type::Never {
        return Ok(RRType::new(ty));
    }
    let kind = Fallible::from_type(&ty).unwrap();
    let (success, failure) = kind.variants();
    let rettype = func_retty.get_type();
    if kind == Fallible::Result {
        let (expect, actual) = (
            rettype.type_args()[1].get_type(),
            ty.type_args()[1].get_type(),
        );
        if !expect.accepts(&actual) {
            let at = p.at(question(token));
            e0000(
                at,
                &format!(
                    "`?` returns the error `{actual}`, but the error of the function is `{expect}`"
                ),
            );
            p.at(question(token))
                .help("convert the error with `.map_err(|error| ..)?`");
            return Err(());
        }
    }
    // `name`の値のフィールドを積む
    let push_il_fields = |name: &str| {
        for field in p.variant_slots(&ty, p.variant_index(&ty, name)) {
            p.push_il_text(format!("ldloca {variable}"));
            push_il_ldfld(p, Access::Value, &ty, &field.borrow());
        }
    };
    let label = format!("IL_try{}", crate::seq!());
    p.push_il_text(format!("ldloca {variable}"));
    push_il_variant_tag(p, &ty);
    p.push_il_text(format!("ldc.i4 {}", p.variant_index(&ty, success)));
    p.push_il_text(format!("beq {label}"));
    push_il_unwind(p, 0);
    push_il_fields(failure);
    push_il_constructor(p.at(token), p, &rettype, failure)?;
    push_il_dispose_loops(p, 0);
    p.push_il_text("ret");
    p.push_il_label(&label);
    push_il_fields(success);
    let ty = ty.type_args()[0].clone();
    push_il_drop_unit(p, &ty);
    Ok(ty)
}
