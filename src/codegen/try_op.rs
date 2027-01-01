//! 演算子`?`のコード生成

use crate::analysis::typing::try_op::{Fallible, question};
use crate::codegen::call::{push_il_constructor, push_il_trait_fn};
use crate::codegen::check::push_il_checked;
use crate::codegen::control::push_il_unwind;
use crate::codegen::field::push_il_ldfld;
use crate::codegen::gen_il;
use crate::codegen::inst::Inst;
use crate::codegen::pattern::push_il_variant_tag;
use crate::codegen::unit::push_il_drop_unit;
use crate::error::{Code, Help, Result, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Node};
use crate::syntax::token::Token;

/// `conversion`は、エラーを関数のエラーの型に変換する関数
pub fn gen_il_try(
    token: &[Token],
    p: &Program,
    expr: Node,
    func_retty: &RRType,
    conversion: Option<Callee>,
) -> Result<RRType> {
    let ty = gen_il(expr, p, Access::Value)?.get_type();
    let variable = p.next_temporary();
    p.push_il(Inst::Stloc(variable.clone()));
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
        if conversion.is_none() && !expect.accepts_erased(&actual) {
            let at = p.at(question(token));
            report_error(
                at,
                Code::InvalidQuestionMark,
                &format!(
                    "`?` returns the error `{actual}`, but the error of the function is `{expect}`"
                ),
            );
            p.at(question(token))
                .suggest(suggest_conversion(p, &expect, &actual));
            return Err(());
        }
    }
    // `name`の値のフィールドを積む
    let push_il_fields = |name: &str| {
        for field in p.variant_slots(&ty, p.variant_index(&ty, name)) {
            p.push_il(Inst::Ldloca(variable.clone()));
            push_il_ldfld(p, Access::Value, &ty, &field.borrow());
        }
    };
    let label = format!("IL_try{}", crate::seq!());
    p.push_il(Inst::Ldloca(variable.clone()));
    push_il_variant_tag(p, &ty);
    p.push_il(Inst::LdcI4(p.variant_index(&ty, success) as i32));
    p.push_il(Inst::Beq(label.clone()));
    push_il_unwind(p, 0);
    push_il_fields(failure);
    if let Some(callee) = conversion {
        push_il_trait_fn(p.at(question(token)), p, callee)?;
    } else if kind == Fallible::Result {
        let [expect, actual] = [&rettype, &ty].map(|ty| ty.type_args()[1].get_type());
        if actual.erased_as(&expect).is_some() {
            push_il_checked(p, question(token), &expect, &actual);
        }
    }
    push_il_constructor(p.at(token), p, &rettype, failure)?;
    p.push_il(Inst::Ret);
    p.push_il_label(&label);
    push_il_fields(success);
    let ty = ty.type_args()[0].clone();
    push_il_drop_unit(p, &ty);
    Ok(ty)
}

/// `actual`型のエラーを、`expect`型にする方法
fn suggest_conversion(p: &Program, expect: &Type, actual: &Type) -> Help {
    let map_err = "convert the error with `.map_err(|error| ..)?`";
    let of_trait = StdTrait::From.with_args(vec![RRType::new(actual.clone())]);
    match p.check_implemented(expect, &of_trait) {
        Err(causes) if let Some(help) = p.suggest_cause(&causes) => {
            help.map(|help| format!("{help}, or {map_err}"))
        }
        _ => map_err.into(),
    }
}
