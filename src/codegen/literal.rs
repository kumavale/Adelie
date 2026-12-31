//! リテラル、`Box`、`Vec`、配列

use crate::codegen::check::{check_storable, push_il_checked};
use crate::codegen::drops::Operands;
use crate::codegen::gen_il_operand;
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::operator::new_box;
use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::il_types::il_type_args;
use crate::program::types::{ArrayLen, Float, FloatLit, Numeric, RRType, Type};
use crate::syntax::ast::Node;
use crate::syntax::token::Token;

pub(super) fn gen_il_integer(
    token: &[Token],
    p: &Program,
    ty: RRType,
    num: i128,
) -> Result<RRType> {
    let numeric = match ty.get_type() {
        // 決まらなかった場合は`i32`になる
        Type::Char | Type::Bool | Type::Numeric(Numeric::Integer) => Numeric::I32,
        Type::Numeric(ty) => ty,
        _ => unreachable!(),
    };
    let (min, max) = numeric.range();
    if !(min..=max).contains(&num) {
        let (at, name) = (p.at(token), numeric.name());
        report_error(
            at,
            Code::OutOfRange,
            &format!("literal out of range for `{name}`"),
        );
        at.help(&format!("the range of `{name}` is `{min}..<={max}`"));
    }
    // `u32`と`u64`の大きな値は、同じビットの負の数で書く
    p.push_il(if numeric.is_long() {
        Inst::LdcI8(num as i64)
    } else {
        Inst::LdcI4(num as i32)
    });
    Ok(ty)
}

pub(super) fn gen_il_float(
    token: &[Token],
    p: &Program,
    ty: RRType,
    num: FloatLit,
) -> Result<RRType> {
    let Type::Float(float) = ty.get_type() else {
        unreachable!();
    };
    let is_single = float == Float::F32;
    let value = if is_single {
        num.parse::<f32>().map(f64::from)
    } else {
        num.parse::<f64>()
    };
    let Ok(value) = value else {
        report_error(p.at(token), Code::InvalidLiteral, "invalid float literal");
        return Err(());
    };
    if value.is_infinite() {
        let name = if is_single { "f32" } else { "f64" };
        report_error(
            p.at(token),
            Code::OutOfRange,
            &format!("literal out of range for `{name}`"),
        );
        return Err(());
    }
    p.push_il(if is_single {
        Inst::LdcR4(value as f32)
    } else {
        Inst::LdcR8(value)
    });
    Ok(ty)
}

pub(super) fn gen_il_string(p: &Program, ty: RRType, str: &str) -> Result<RRType> {
    p.push_il(Inst::Ldstr(str.to_string()));
    Ok(ty)
}

/// `Box::new(..)`
pub(super) fn gen_il_box(p: &Program, arg: Node) -> Result<RRType> {
    let token = arg.token;
    let boxed_ty = gen_il_operand(arg, p, 0)?;
    check_storable(p.at(token), &boxed_ty.get_type(), "`Box`");
    let ty = Type::Box(boxed_ty);
    p.push_il(new_box(&ty));
    Ok(RRType::new(ty))
}

/// 要素の型が`ty`で、長さが`len`の配列を作る
fn push_il_new_array(token: &[Token], p: &Program, ty: &RRType, len: usize) -> Result<()> {
    if ty.get_type().has_unknown() {
        p.report_unknown(p.at(token), ty, "type annotations needed for this array");
        return Err(());
    }
    check_storable(p.at(token), &ty.get_type(), "an array");
    p.push_il(Inst::LdcI4(len as i32));
    p.push_il(Inst::Newarr(ty.to_ilstr()));
    Ok(())
}

/// `[a, b, c]`。`ty`は、要素の型
pub(super) fn gen_il_array(
    token: &[Token],
    p: &Program,
    ty: RRType,
    items: Vec<Node>,
) -> Result<RRType> {
    let len = items.len();
    push_il_new_array(token, p, &ty, len)?;
    let mut operands = Operands::new(&items, 0);
    for (i, item) in items.into_iter().enumerate() {
        let token = item.token;
        p.push_il(Inst::Dup);
        p.push_il(Inst::LdcI4(i as i32));
        // 配列、`dup`した配列、添字
        let item_ty = gen_il_operand(item, p, 3)?;
        let item_ty = push_il_checked(p, token, &ty.get_type(), &item_ty.get_type());
        operands.push(p, &item_ty);
        p.push_il(Inst::Stelem(ty.to_ilstr()));
    }
    operands.finish(p);
    Ok(RRType::new(Type::Array(ty, Some(ArrayLen::new(len)))))
}

/// `(a, b)`
pub(super) fn gen_il_tuple(p: &Program, items: Vec<Node>) -> Result<RRType> {
    let mut types = vec![];
    let mut operands = Operands::new(&items, 0);
    for (i, item) in items.into_iter().enumerate() {
        let token = item.token;
        let ty = gen_il_operand(item, p, i)?;
        check_storable(p.at(token), &ty.get_type(), "a tuple");
        operands.push(p, &ty.get_type());
        types.push(ty);
    }
    operands.finish(p);
    if let Some(never) = types.iter().find(|ty| ty.is_type(&Type::Never)) {
        return Ok(never.clone());
    }
    let params = (0..types.len()).map(|i| format!("!{i}")).collect();
    let ty = Type::Tuple(types);
    p.push_il(Inst::Newobj(IlMethod {
        params,
        ..IlMethod::constructor(&ty.to_ilstr(), &[])
    }));
    Ok(RRType::new(ty))
}

/// `[value; len]`。`ty`は、要素の型
pub(super) fn gen_il_repeat(
    token: &[Token],
    p: &Program,
    ty: RRType,
    value: Node,
    len: ArrayLen,
) -> Result<RRType> {
    push_il_new_array(token, p, &ty, len.get())?;
    let value_token = value.token;
    p.push_il(Inst::Dup);
    let value_ty = gen_il_operand(value, p, 2)?.get_type();
    let item_ty = ty.get_type();
    push_il_checked(p, value_token, &item_ty, &value_ty);
    if !p.is_copy(&item_ty) {
        report_error(
            p.at(value_token),
            Code::TraitNotImplemented,
            &format!(
                "cannot repeat a value of type `{item_ty}`, because it does not implement `Copy`"
            ),
        );
    }
    p.push_il(Inst::Call(IlMethod {
        type_args: il_type_args(std::slice::from_ref(&ty)),
        ..IlMethod::new(
            "void",
            "[System.Runtime]System.Array",
            "Fill",
            &["!!0[]", "!!0"],
        )
    }));
    Ok(RRType::new(Type::Array(ty, Some(len))))
}

/// `Vec::new()`
pub(super) fn gen_il_vec(token: &[Token], p: &Program, ty: RRType) -> Result<RRType> {
    if ty.get_type().has_unknown() {
        p.report_unknown(p.at(token), &ty, "type annotations needed for `Vec`");
        return Err(());
    }
    if let Type::Vec(elem_ty) = ty.get_type() {
        check_storable(p.at(token), &elem_ty.get_type(), "`Vec`");
    }
    p.push_il(Inst::Newobj(IlMethod::constructor(&ty.to_ilstr(), &[])));
    Ok(ty)
}
