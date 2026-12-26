//! 演算子、代入、`as`

use crate::codegen::call::{push_il_call_runtime, push_il_trait_fn};
use crate::codegen::check::check_type;
use crate::codegen::control::gen_il_condition;
use crate::codegen::field::gen_il_store_field;
use crate::codegen::unit::push_il_drop_unit;
use crate::codegen::variable::{
    gen_il_store, gen_il_store_element, push_il_deref, push_il_load_indirect,
    push_il_store_indirect,
};
use crate::codegen::{gen_il, gen_il_operand, gen_il_receiver, label_seq};
use crate::error::{Location, Result, e0000, e0012, e0020, e0021, e0022, e0023, e0024};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::ClassKind;
use crate::program::traits::StdTrait;
use crate::program::types::{Float, Numeric, RRType, Type};
use crate::syntax::ast::{Access, BinaryOpKind, Node, NodeKind, ShortCircuitOpKind, UnaryOpKind};
use crate::syntax::token::Token;

pub(super) fn gen_il_assign(token: &[Token], p: &Program, lhs: Node, rhs: Node) -> Result<RRType> {
    match lhs.kind {
        NodeKind::Variable { obj } => {
            gen_il_store(token, p, &obj.borrow(), rhs)?;
        }
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => {
            let parent_ty = gen_il_receiver(expr.into_dereferenced(&derefs), p)?;
            gen_il_store_field(token, p, &parent_ty, &ident, rhs)?;
        }
        NodeKind::ArrayRef { expr, idx } => gen_il_store_element(token, p, *expr, *idx, rhs)?,
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => {
            let ptr_ty = gen_il(*expr, p, Access::Receiver)?.get_type();
            let (Type::Ptr(lty) | Type::Box(lty)) = &ptr_ty else {
                unreachable!()
            };
            let lty = lty.get_type();
            if matches!(ptr_ty, Type::Box(_)) {
                if !lty.is_valuetype() {
                    e0000(
                        p.at(token),
                        &format!(
                            "[compiler unimplemented!()] assign to the contents of `{ptr_ty}`"
                        ),
                    );
                    return Err(());
                }
                p.push_il_text(format!("unbox {}", lty.to_ilstr()));
            }
            let rty = gen_il_operand(rhs, p, 1)?;
            check_type(p.at(token), &lty, &rty.get_type());
            push_il_store_indirect(p, &lty);
        }
        _ => unreachable!(),
    }
    Ok(RRType::new(Type::Unit))
}

pub(super) fn gen_il_cast(
    token: &[Token],
    p: &Program,
    new_type: RRType,
    expr: Node,
) -> Result<RRType> {
    let old_type = gen_il_operand(expr, p, 0)?.get_type();
    if old_type == Type::Never {
        return Ok(new_type);
    }
    if new_type.get_type().has_unknown() {
        e0000(p.at(token), "type annotations needed for this cast");
        return Err(());
    }
    if let Some(inst) = foreign_cast_inst(p, &old_type, &new_type.get_type()) {
        p.push_il_text(inst);
        push_il_drop_unit(p, &new_type);
        return Ok(new_type);
    }
    if matches!(old_type, Type::Fn(..)) && old_type == new_type.get_type() {
        return Ok(new_type);
    }
    let (castable, insts): (bool, &[&str]) = match new_type.get_type() {
        Type::Numeric(Numeric::I32) => (
            matches!(
                old_type,
                Type::Numeric(_) | Type::Float(_) | Type::Enum(..) | Type::Bool | Type::Char
            ),
            &["conv.i4"],
        ),
        Type::Numeric(Numeric::I64) => (
            matches!(
                old_type,
                Type::Numeric(_) | Type::Float(_) | Type::Enum(..) | Type::Bool | Type::Char
            ),
            // `bool`と`char`は、符号のない値として拡張する
            if matches!(old_type, Type::Bool | Type::Char) {
                &["conv.u8"]
            } else {
                &["conv.i8"]
            },
        ),
        Type::Float(Float::F32) => (
            matches!(old_type, Type::Numeric(_) | Type::Float(_)),
            &["conv.r4"],
        ),
        Type::Float(Float::F64) => (
            matches!(old_type, Type::Numeric(_) | Type::Float(_)),
            &["conv.r8"],
        ),
        Type::Bool => (old_type == Type::Bool, &["ldc.i4.0", "cgt"]),
        Type::Char => (
            matches!(old_type, Type::Char | Type::Numeric(_)),
            &["conv.u2"],
        ),
        _ => (false, &[]),
    };
    if !castable {
        e0020(p.at(token), &new_type.get_type());
        if matches!(new_type.get_type(), Type::Numeric(_)) && !p.variant_names(&old_type).is_empty()
        {
            p.at(token)
                .help("only an enum whose values have no fields can be converted into a number");
        }
    }
    p.push_il_insts(insts);
    Ok(new_type)
}

/// .NETの型から、または.NETの型に変換する命令。変換できない場合は`None`
fn foreign_cast_inst(p: &Program, from: &Type, to: &Type) -> Option<String> {
    let is_number = |ty: &Type| matches!(ty, Type::Numeric(_) | Type::Float(_));
    let integer = |ty: &Type| ty.il_keyword().filter(|_| !ty.is_object());
    let is_unsigned = |keyword: &str| keyword.contains('u');
    match (integer(from), integer(to)) {
        (Some(_), None) if !is_number(to) => return None,
        (None, Some(_)) if !is_number(from) => return None,
        (_, Some(to)) => {
            return Some(
                match to {
                    "int8" => "conv.i1",
                    "uint8" => "conv.u1",
                    "int16" => "conv.i2",
                    "uint16" => "conv.u2",
                    "uint32" => "conv.u4",
                    "uint64" => "conv.u8",
                    "native int" => "conv.i",
                    "native uint" => "conv.u",
                    _ => return None,
                }
                .to_string(),
            );
        }
        (Some(from), None) => {
            return Some(match to {
                Type::Numeric(Numeric::I64) => if is_unsigned(from) {
                    "conv.u8"
                } else {
                    "conv.i8"
                }
                .to_string(),
                Type::Float(Float::F32) => if is_unsigned(from) {
                    "conv.r.un\n\tconv.r4"
                } else {
                    "conv.r4"
                }
                .to_string(),
                Type::Float(_) => if is_unsigned(from) {
                    "conv.r.un\n\tconv.r8"
                } else {
                    "conv.r8"
                }
                .to_string(),
                _ => "conv.i4".to_string(),
            });
        }
        (None, None) => (),
    }
    if matches!(to, Type::Enum(Some(_), ..)) && matches!(from, Type::Numeric(_)) {
        let is_long = p.library().is_ok_and(|library| library.is_long_enum(to));
        return Some(if is_long { "conv.i8" } else { "conv.i4" }.to_string());
    }
    let is_reference =
        |ty: &Type| matches!(ty, Type::Class(kind, Some(_), ..) if *kind != ClassKind::Struct);
    if is_reference(to) && p.conversion(from, to).is_some() {
        return Some(if from.may_be_valuetype() {
            format!("box {}", from.to_ilstr())
        } else {
            "nop".to_string()
        });
    }
    if is_reference(from) && p.conversion(to, from).is_some() {
        // 実行時に、`to`型の値かどうかを検査する
        return Some(format!("unbox.any {}", to.to_ilstr()));
    }
    None
}

pub(super) fn gen_il_unaryop(
    token: &[Token],
    p: &Program,
    kind: UnaryOpKind,
    expr: Node,
) -> Result<RRType> {
    match kind {
        UnaryOpKind::Not => {
            let ty = gen_il(expr, p, Access::Value)?;
            match ty.get_type() {
                Type::Bool => p.push_il_insts(&["ldc.i4.0", "ceq"]),
                Type::Numeric(_) => p.push_il_text("not"),
                Type::Never => (),
                ty => e0000(
                    p.at(token),
                    &format!("cannot apply unary operator `!` to type `{ty}`"),
                ),
            }
            Ok(ty)
        }
        UnaryOpKind::Neg => {
            let ty = gen_il_operand(expr, p, 0)?;
            match ty.get_type() {
                Type::Numeric(_) | Type::Float(_) => p.push_il_text("neg"),
                Type::Never => (),
                ty if p.implements(&ty, StdTrait::Neg) => {
                    push_il_operator(p.at(token), p, StdTrait::Neg, &ty)?
                }
                ty => {
                    e0021(p.at(token), &ty);
                    if let Some(help) = suggest_operand(p, StdTrait::Neg, &ty, &ty) {
                        p.at(token).help(&help);
                    }
                }
            }
            Ok(ty)
        }
        UnaryOpKind::Ref => {
            let ty = gen_il(expr, p, Access::Address)?;
            Ok(if ty.get_type() == Type::Never {
                ty
            } else {
                RRType::new(Type::Ptr(ty))
            })
        }
        UnaryOpKind::Deref => unreachable!(),
    }
}

/// 型と、値の代わりにアドレスを積んだかどうかを返す
pub(super) fn gen_il_deref(
    token: &[Token],
    p: &Program,
    access: Access,
    expr: Node,
) -> Result<(RRType, bool)> {
    match gen_il(expr, p, Access::Receiver)?.get_type() {
        Type::Ptr(ty) => {
            let is_address = access.needs_address(&ty.get_type());
            if !is_address {
                push_il_load_indirect(p, &ty.get_type());
                push_il_drop_unit(p, &ty);
            }
            Ok((ty, is_address))
        }
        Type::Box(ty) => {
            let is_address = access != Access::Value && ty.get_type().is_valuetype();
            p.push_il_text(format!(
                "{} {}",
                if is_address { "unbox" } else { "unbox.any" },
                ty.to_ilstr()
            ));
            if !is_address {
                push_il_drop_unit(p, &ty);
            }
            Ok((ty, is_address))
        }
        ty => {
            e0022(p.at(token), &ty);
            Err(())
        }
    }
}

/// スタックにある2つの値を比較する命令。比較演算子でない場合は`None`
fn compare_insts(kind: BinaryOpKind, is_float: bool) -> Option<&'static [&'static str]> {
    Some(match kind {
        // `<=`は「`>`ではない」で表すので、`NaN`の場合に`>`が成り立つことにする
        BinaryOpKind::Le if is_float => &["cgt.un", "ldc.i4.0", "ceq"],
        BinaryOpKind::Ge if is_float => &["clt.un", "ldc.i4.0", "ceq"],
        BinaryOpKind::Eq => &["ceq"],
        BinaryOpKind::Lt => &["clt"],
        BinaryOpKind::Gt => &["cgt"],
        BinaryOpKind::Ne => &["ceq", "ldc.i4.0", "ceq"],
        BinaryOpKind::Le => &["cgt", "ldc.i4.0", "ceq"],
        BinaryOpKind::Ge => &["clt", "ldc.i4.0", "ceq"],
        _ => return None,
    })
}

/// 2つの値の型が違うことを報告する
pub fn report_mismatched_operands(at: Location, lhs: &Type, rhs: &Type) {
    e0012(at, lhs, rhs);
    if let (Type::Ptr(ty), other) | (other, Type::Ptr(ty)) = (lhs, rhs)
        && ty.get_type().unify(other).is_some()
    {
        at.help("add `*` to use the value that the reference points to");
    }
}

/// スタックにある2つの値を、`Eq`か`Ord`を使って比較する。値の型`ltype`と`rtype`は、参照ではない
fn gen_il_trait_comparison(
    token: &[Token],
    p: &Program,
    kind: BinaryOpKind,
    ltype: &Type,
    rtype: &Type,
) -> Result<()> {
    let (of_trait, name) = match kind {
        BinaryOpKind::Eq | BinaryOpKind::Ne => (StdTrait::Eq, "eq"),
        _ => (StdTrait::Ord, "compare"),
    };
    if let Err(causes) = p.check_implemented(ltype, &of_trait.ty()) {
        e0024(p.at(token), kind, ltype, rtype);
        if let Some(help) = p.suggest_cause(&causes) {
            let is_comparable = of_trait == StdTrait::Eq
                && causes.len() == 1
                && matches!(ltype, Type::Class(_, Some(_), ..));
            p.at(token).help(&if is_comparable {
                format!("use `.Equals(..)`, or {help}")
            } else {
                help
            });
        }
        return Err(());
    }
    push_il_call_runtime(p.at(token), p, name, &[ltype])?;
    match kind {
        BinaryOpKind::Eq => (),
        BinaryOpKind::Ne => p.push_il_insts(&["ldc.i4.0", "ceq"]),
        _ => {
            p.push_il_text("ldc.i4.0");
            p.push_il_insts(compare_insts(kind, false).unwrap());
        }
    }
    Ok(())
}

/// スタックにある`ty`型の値を、演算子のトレイトの関数で計算する。結果も`ty`型になる
fn push_il_operator(at: Location, p: &Program, of_trait: StdTrait, ty: &Type) -> Result<()> {
    let tr = p.find_trait(&of_trait.ty()).unwrap();
    let rettype = push_il_trait_fn(
        at,
        p,
        Callee::of_trait(tr.ty(), &tr.functions[0], RRType::new(ty.clone())),
    )?;
    push_il_drop_unit(p, &rettype);
    Ok(())
}

/// `ltype`型と`rtype`型の値を、`of_trait`の演算子で計算できない場合に、計算できるようにする方法
fn suggest_operand(p: &Program, of_trait: StdTrait, ltype: &Type, rtype: &Type) -> Option<String> {
    let (lvalue, rvalue) = (ltype.clone().auto_deref(), rtype.clone().auto_deref());
    let is_implemented = p.implements(&lvalue, of_trait);
    if lvalue.unify(&rvalue).is_none() {
        return is_implemented.then(|| {
            format!(
                "both operands of `{}` must have the same type",
                of_trait.operator()
            )
        });
    }
    if is_implemented {
        return Some("add `*` to use the value that the reference points to".to_string());
    }
    if let Type::Box(ty) = &lvalue
        && p.implements(&ty.get_type(), of_trait)
    {
        return Some("add `*` to use the value in the `Box`".to_string());
    }
    let causes = p.check_implemented(&lvalue, &of_trait.ty()).err()?;
    p.suggest_cause(&causes)
}

/// 二項演算子で計算できない型の値を使ったことを報告する
fn report_operands(at: Location, p: &Program, kind: BinaryOpKind, ltype: &Type, rtype: &Type) {
    if matches!(ltype, Type::Char | Type::Bool | Type::String) && kind.is_arithmetic() {
        e0023(at, kind, ltype, rtype);
    } else {
        e0024(at, kind, ltype, rtype);
    }
    if let Some(help) = StdTrait::from_operator(kind)
        .and_then(|of_trait| suggest_operand(p, of_trait, ltype, rtype))
    {
        at.help(&help);
    }
}

pub(super) fn gen_il_binaryop(
    token: &[Token],
    p: &Program,
    kind: BinaryOpKind,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    // 参照を比較する場合は、参照先の値を比較する
    let load = |ty: &Type| {
        if kind.is_comparison() {
            push_il_deref(p, ty)
        } else {
            ty.clone()
        }
    };
    let lhs_ty = gen_il_operand(lhs, p, 0)?.get_type();
    let ltype = load(&lhs_ty);
    let rhs_ty = gen_il_operand(rhs, p, 1)?.get_type();
    let rtype = load(&rhs_ty);
    if ltype == Type::Never {
        return Ok(RRType::new(ltype));
    }
    if kind.is_shift() {
        if !matches!(
            (&ltype, &rtype),
            (Type::Numeric(_), Type::Numeric(_) | Type::Never)
        ) {
            e0024(p.at(token), kind, &ltype, &rtype);
            return Err(());
        }
        if rtype == Type::Numeric(Numeric::I64) {
            p.push_il_text("conv.i4");
        }
        p.push_il_text(if kind == BinaryOpKind::Shl {
            "shl"
        } else {
            "shr"
        });
        return Ok(RRType::new(ltype));
    }
    match (
        &ltype,
        kind,
        compare_insts(kind, matches!(ltype, Type::Float(_))),
    ) {
        (Type::Numeric(_) | Type::Float(_) | Type::Char | Type::Bool, _, Some(insts)) => {
            p.push_il_insts(insts)
        }
        // .NETの`enum`は、値を比較したり、組み合わせたりして使う
        (Type::Enum(Some(_), ..), BinaryOpKind::Eq | BinaryOpKind::Ne, Some(insts)) => {
            p.push_il_insts(insts)
        }
        (Type::Enum(Some(_), ..), BinaryOpKind::BitXor, _) => p.push_il_text("xor"),
        (Type::Enum(Some(_), ..), BinaryOpKind::BitAnd, _) => p.push_il_text("and"),
        (Type::Enum(Some(_), ..), BinaryOpKind::BitOr, _) => p.push_il_text("or"),
        (Type::Numeric(_) | Type::Float(_), BinaryOpKind::Add, _) => p.push_il_text("add"),
        (Type::Numeric(_) | Type::Float(_), BinaryOpKind::Sub, _) => p.push_il_text("sub"),
        (Type::Numeric(_) | Type::Float(_), BinaryOpKind::Mul, _) => p.push_il_text("mul"),
        (Type::Numeric(_) | Type::Float(_), BinaryOpKind::Div, _) => p.push_il_text("div"),
        (Type::Numeric(_) | Type::Float(_), BinaryOpKind::Rem, _) => p.push_il_text("rem"),
        (Type::Numeric(_), BinaryOpKind::BitXor, _) => p.push_il_text("xor"),
        (Type::Numeric(_), BinaryOpKind::BitAnd, _) => p.push_il_text("and"),
        (Type::Numeric(_), BinaryOpKind::BitOr, _) => p.push_il_text("or"),

        (Type::String, BinaryOpKind::Add, _) => {
            p.push_il_text("call string System.String::Concat(string, string)")
        }
        (Type::String, BinaryOpKind::Eq, _) => {
            p.push_il_text("call bool System.String::op_Equality(string, string)")
        }
        (Type::String, BinaryOpKind::Ne, _) => {
            p.push_il_text("call bool System.String::op_Inequality(string, string)")
        }
        (Type::String, _, Some(insts)) => {
            p.push_il_insts(&[
                "callvirt instance int32 System.String::CompareTo(string)",
                "ldc.i4.0",
            ]);
            p.push_il_insts(insts);
        }
        (_, _, Some(_)) if ltype.unify(&rtype).is_some() => {
            gen_il_trait_comparison(token, p, kind, &ltype, &rtype)?
        }

        _ => {
            let operator = StdTrait::from_operator(kind).filter(|of_trait| {
                ltype.unify(&rtype).is_some() && p.implements(&ltype, *of_trait)
            });
            let Some(of_trait) = operator else {
                report_operands(p.at(token), p, kind, &ltype, &rtype);
                return Err(());
            };
            push_il_operator(p.at(token), p, of_trait, &ltype)?;
        }
    }
    let Some(ty) = lhs_ty.unify(&rhs_ty) else {
        report_mismatched_operands(p.at(token), &lhs_ty, &rhs_ty);
        return Err(());
    };
    Ok(RRType::new(if kind.is_comparison() {
        Type::Bool
    } else {
        ty
    }))
}

pub(super) fn gen_il_shortcircuitop(
    p: &Program,
    kind: ShortCircuitOpKind,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    let end_label = format!("IL_end{}", label_seq());
    // 左辺だけで決まる場合の値と、その場合に右辺を飛ばす命令
    let (value, branch) = match kind {
        ShortCircuitOpKind::And => ("ldc.i4.0", "brfalse"),
        ShortCircuitOpKind::Or => ("ldc.i4.1", "brtrue"),
    };
    p.push_il_text(value);
    let stacked = p.stacked.replace(p.stacked.get() + 1);
    let lty = gen_il_condition(p, lhs);
    p.stacked.set(stacked);
    lty?;
    p.push_il_text(format!("{branch} {end_label}"));
    p.push_il_text("pop");
    gen_il_condition(p, rhs)?;
    p.push_il_label(&end_label);
    Ok(RRType::new(Type::Bool))
}
