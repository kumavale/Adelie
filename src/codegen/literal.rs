//! リテラル、`Box`、`Vec`

use crate::codegen::check::check_storable;
use crate::codegen::gen_il_operand;
use crate::error::{Result, e0000};
use crate::program::Program;
use crate::program::types::{Float, FloatLit, Numeric, RRType, Type};
use crate::syntax::ast::Node;
use crate::syntax::token::Token;

pub(super) fn gen_il_integer(
    token: &[Token],
    p: &Program,
    ty: RRType,
    num: i128,
) -> Result<RRType> {
    let out_of_range = |ty: &str| e0000(p.at(token), &format!("literal out of range for `{ty}`"));
    match ty.get_type() {
        Type::Char | Type::Bool | Type::Numeric(Numeric::I32) | Type::Numeric(Numeric::Integer) => {
            let num = i32::try_from(num).unwrap_or_else(|_| {
                out_of_range("i32");
                0
            });
            p.push_il_text(format!("ldc.i4 {num}"));
        }
        Type::Numeric(Numeric::I64) => {
            let num = i64::try_from(num).unwrap_or_else(|_| {
                out_of_range("i64");
                0
            });
            p.push_il_text(format!("ldc.i8 {num}"));
        }
        _ => unreachable!(),
    }
    Ok(ty)
}

pub(super) fn gen_il_float(
    token: &[Token],
    p: &Program,
    ty: RRType,
    num: FloatLit,
) -> Result<RRType> {
    let inst = match ty.get_type() {
        Type::Float(Float::F | Float::F64) => num.parse::<f64>().map(|num| format!("ldc.r8 {num}")),
        Type::Float(Float::F32) => num.parse::<f32>().map(|num| format!("ldc.r4 {num}")),
        _ => unreachable!(),
    };
    let Ok(inst) = inst else {
        e0000(p.at(token), "invalid float literal");
        return Err(());
    };
    p.push_il_text(inst);
    Ok(ty)
}

pub(super) fn gen_il_string(p: &Program, ty: RRType, str: &str) -> Result<RRType> {
    push_il_ldstr(p, str);
    Ok(ty)
}

/// 文字列をスタックに積む
pub fn push_il_ldstr(p: &Program, s: &str) {
    if s.chars()
        .any(|c| c.is_control() && !matches!(c, '\n' | '\r' | '\t'))
    {
        // ilasmの文字列リテラルでは表せないので、UTF-16のバイト列で書く
        let bytes = s
            .encode_utf16()
            .flat_map(u16::to_le_bytes)
            .map(|byte| format!("{byte:02X}"))
            .collect::<Vec<_>>()
            .join(" ");
        p.push_il_raw(format!("ldstr bytearray({bytes})"));
        return;
    }
    let mut escaped = String::new();
    for c in s.chars() {
        match c {
            '\n' => escaped.push_str("\\n"),
            '\r' => escaped.push_str("\\r"),
            '\t' => escaped.push_str("\\t"),
            '"' | '\\' => escaped.extend(['\\', c]),
            _ => escaped.push(c),
        }
    }
    p.push_il_raw(format!("ldstr \"{escaped}\""));
}

/// `Box::new(..)`
pub(super) fn gen_il_box(p: &Program, arg: Node) -> Result<RRType> {
    let token = arg.token;
    let boxed_ty = gen_il_operand(arg, p, 0)?;
    check_storable(p.at(token), &boxed_ty.get_type(), "Box");
    p.push_il_text(format!("box {}", boxed_ty.to_ilstr()));
    Ok(RRType::new(Type::Box(boxed_ty)))
}

/// `Vec::new()`
pub(super) fn gen_il_vec(token: &[Token], p: &Program, ty: RRType) -> Result<RRType> {
    if ty.get_type().has_unknown() {
        e0000(p.at(token), "type annotations needed for `Vec`");
        return Err(());
    }
    if let Type::Vec(elem_ty) = ty.get_type() {
        check_storable(p.at(token), &elem_ty.get_type(), "Vec");
    }
    p.push_il_text(format!("newobj instance void {}::.ctor()", ty.to_ilstr()));
    Ok(ty)
}
