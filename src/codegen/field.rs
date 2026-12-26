//! 構造体と`enum`の値と、そのフィールド

use crate::codegen::call::{gen_il_arg, gen_il_call, gen_il_result, push_il_static};
use crate::codegen::check::{check_callee, check_instance, check_type};
use crate::codegen::unit::push_il_drop_unit;
use crate::codegen::{gen_il_operand, gen_il_receiver};
use crate::error::Result;
use crate::program::Program;
use crate::program::callee::VariantCall;
use crate::program::object::Object;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, FieldName, Node};
use crate::syntax::token::Token;

/// スタックにある`parent_ty`型のフィールドに、`value`の値を入れる。`value`の型を返す
pub(super) fn gen_il_store_field(
    token: &[Token],
    p: &Program,
    parent_ty: &Type,
    ident: &str,
    value: Node,
) -> Result<Type> {
    let (owner, field) = p.find_field(parent_ty, ident).unwrap();
    let field_ty = &field.borrow().ty;
    let ty = gen_il_operand(value, p, 1)?;
    check_type(p.at(token), &field_ty.get_type(), &ty.get_type());
    p.push_il_text(format!(
        "stfld {} {}::'{ident}'",
        field.borrow().to_il_field(),
        owner.to_il_owner()
    ));
    Ok(ty.get_type())
}

/// `E::A { x: 1 }`
pub(super) fn gen_il_variant(
    token: &[Token],
    p: &Program,
    constructor: VariantCall,
    values: Vec<Node>,
) -> Result<RRType> {
    let VariantCall {
        mut callee,
        mut temporaries,
    } = constructor;
    if temporaries.is_empty() {
        return gen_il_call(token, p, callee, values);
    }
    check_callee(p.at(token), p, &mut callee)?;
    for (value, (index, name)) in values.into_iter().zip(&temporaries) {
        gen_il_arg(p, value, &callee.params[*index].get_type(), 0)?;
        p.push_il_text(format!("stloc {name}"));
    }
    temporaries.sort_unstable();
    for (_, name) in temporaries {
        p.push_il_text(format!("ldloc {name}"));
    }
    push_il_static(p, "call", &callee);
    Ok(gen_il_result(p, &callee, callee.returns_value()))
}

pub(super) fn gen_il_struct(
    token: &[Token],
    p: &Program,
    obj: &Object,
    names: &[FieldName],
    values: Vec<Node>,
) -> Result<RRType> {
    let ty = obj.ty.get_type();
    check_instance(p.at(token), p, &ty)?;
    p.push_il_text(format!("ldloca {}", obj.offset));
    p.push_il_text(format!("initobj {}", ty.to_ilstr()));
    for (FieldName { name, .. }, value) in names.iter().zip(values) {
        p.push_il_text(format!("ldloca {}", obj.offset));
        gen_il_store_field(value.token, p, &ty, name, value)?;
    }
    p.push_il_text(format!("ldloc {}", obj.offset));
    Ok(obj.ty.clone())
}

pub(super) fn gen_il_field(p: &Program, access: Access, expr: Node, ident: &str) -> Result<RRType> {
    let parent_ty = gen_il_receiver(expr, p)?;
    let (owner, field) = p.find_field(&parent_ty, ident).unwrap();
    let field = field.borrow();
    push_il_ldfld(p, access, &owner, &field);
    if access == Access::Value {
        push_il_drop_unit(p, &field.ty);
    }
    Ok(field.ty.clone())
}

/// フィールドの値かアドレスを積む
pub fn push_il_ldfld(p: &Program, access: Access, owner: &Type, field: &Object) {
    let inst = if access.needs_address(&field.ty.get_type()) {
        "ldflda"
    } else {
        "ldfld"
    };
    p.push_il_text(format!(
        "{inst} {} {}::'{}'",
        field.to_il_field(),
        owner.to_il_owner(),
        field.name
    ));
}
