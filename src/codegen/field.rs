//! 構造体と`enum`の値と、そのフィールド

use crate::codegen::check::{check_instance, check_type};
use crate::codegen::drops::Operands;
use crate::codegen::inst::{IlField, Inst};
use crate::codegen::unit::push_il_drop_unit;
use crate::codegen::variable::Target;
use crate::codegen::{drops, gen_il_operand, gen_il_receiver};
use crate::error::Result;
use crate::program::Program;
use crate::program::object::Object;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Node};
use crate::syntax::token::Token;

/// スタックにある`parent_ty`型のフィールドに、`value`の値を代入する
pub(super) fn gen_il_assign_field(
    token: &[Token],
    p: &Program,
    parent_ty: &Type,
    ident: &str,
    value: Node,
    target: &Target,
) -> Result<()> {
    let (owner, field) = p.find_field(parent_ty, ident).unwrap();
    let field_ty = field.borrow().ty.get_type();
    let il_field = il_field(&owner, &field.borrow());
    let replaces = drops::is_droppable(p, &field_ty);
    if replaces {
        p.push_il(Inst::Ldflda(il_field.clone()));
    }
    let ty = gen_il_operand(value, p, 1)?;
    check_type(p.at(token), &field_ty, &ty.get_type());
    if replaces {
        target.push_il_store(p, &field_ty);
    } else {
        p.push_il(Inst::Stfld(il_field));
    }
    Ok(())
}

pub(super) fn gen_il_struct(
    token: &[Token],
    p: &Program,
    obj: &Object,
    names: &[String],
    values: Vec<Node>,
) -> Result<RRType> {
    let ty = obj.ty.get_type();
    check_instance(p.at(token), p, &ty)?;
    p.push_il(Inst::Ldloca(obj.offset.to_string()));
    p.push_il(Inst::Initobj(ty.to_ilstr()));
    let mut operands = Operands::new(&values, 0);
    for (name, value) in names.iter().zip(values) {
        p.push_il(Inst::Ldloca(obj.offset.to_string()));
        let (owner, field) = p.find_field(&ty, name).unwrap();
        let token = value.token;
        let value_ty = gen_il_operand(value, p, 1)?.get_type();
        check_type(p.at(token), &field.borrow().ty.get_type(), &value_ty);
        operands.push(p, &value_ty);
        p.push_il(Inst::Stfld(il_field(&owner, &field.borrow())));
    }
    operands.finish(p);
    p.push_il(Inst::Ldloc(obj.offset.to_string()));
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
    let is_address = access.needs_address(&field.ty.get_type());
    let field = il_field(owner, field);
    p.push_il(if is_address {
        Inst::Ldflda(field)
    } else {
        Inst::Ldfld(field)
    });
}

/// `owner`型の`field`フィールド
pub fn il_field(owner: &Type, field: &Object) -> IlField {
    IlField {
        ty: field.to_il_field(),
        owner: owner.to_il_owner(),
        name: owner.il_field_name(&field.name),
    }
}
