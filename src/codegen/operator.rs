//! 演算子、代入、`as`

use crate::analysis::typing::try_op::Fallible;
use crate::codegen::builtin::push_il_location;
use crate::codegen::call::{
    check_foreign, push_il_call_runtime, push_il_new_owned, push_il_owned_content, push_il_trait_fn,
};
use crate::codegen::check::push_il_checked;
use crate::codegen::concat::{join_literals, push_il_concat, split_concat};
use crate::codegen::control::gen_il_condition;
use crate::codegen::downcast::check_downcast;
use crate::codegen::drops::Operands;
use crate::codegen::field::gen_il_assign_field;
use crate::codegen::inst::{IlField, IlMethod, Inst};
use crate::codegen::reference::{
    common_slice, push_il_compared, push_il_new_ref, push_il_share, push_il_shared, target_of,
};
use crate::codegen::unit::push_il_drop_unit;
use crate::codegen::variable::{Target, gen_il_store, gen_il_store_element, push_il_load_indirect};
use crate::codegen::{gen_il, gen_il_operand, gen_il_read, gen_il_receiver, label_seq};
use crate::error::{
    Code, DEREF_HELP, Help, Location, Result, cannot_calculate, cannot_cast, cannot_dereference,
    cannot_negate, list, mismatched_without_conversion, no_operator, report_error,
    suggest_common_type,
};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::ClassKind;
use crate::program::traits::StdTrait;
use crate::program::types::{Float, Numeric, RRType, RefKind, Type};
use crate::syntax::ast::{Access, BinaryOpKind, Node, NodeKind, ShortCircuitOpKind, UnaryOpKind};
use crate::syntax::token::Token;

pub(super) fn gen_il_assign(token: &[Token], p: &Program, lhs: Node, rhs: Node) -> Result<RRType> {
    let lhs = lhs.index_call().unwrap_or(lhs);
    let target = Target::new(p, &lhs, &rhs);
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
            gen_il_assign_field(token, p, &parent_ty, &ident, rhs, &target)?;
        }
        NodeKind::ArrayRef { expr, idx, .. } => {
            gen_il_store_element(token, p, *expr, *idx, rhs, &target)?
        }
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => {
            let ptr_ty = gen_il(*expr, p, Access::Receiver)?.get_type();
            let (Type::Ptr(RefKind::Mut, lty) | Type::Box(lty)) = &ptr_ty else {
                unreachable!()
            };
            let lty = lty.get_type();
            if matches!(ptr_ty, Type::Box(_)) {
                p.push_il(Inst::Ldflda(box_content(&ptr_ty)));
            }
            let rty = gen_il_operand(rhs, p, 1)?;
            push_il_checked(p, token, &lty, &rty.get_type());
            target.push_il_store(p, &lty);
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
    let owned_type = new_type.get_type();
    if owned_type.as_dyn().is_some() {
        let old_type = gen_il_operand(expr, p, 0)?.get_type();
        if old_type == Type::Never {
            return Ok(new_type);
        }
        return Ok(RRType::new(push_il_checked(
            p,
            token,
            &owned_type,
            &old_type,
        )));
    }
    if let Type::Owned(class) = &owned_type {
        // 所有している値を、他のクラスの値として移動する
        let old_type = gen_il_operand(expr, p, 0)?.get_type();
        let Type::Owned(old_class) = &old_type else {
            return Ok(new_type);
        };
        let (from, to) = (old_class.get_type(), class.get_type());
        if is_narrowing(p, &from, &to) {
            return report_narrowing(p, token, &old_type, &owned_type);
        }
        push_il_owned_content(p, &old_type);
        let Some(inst) = foreign_cast_inst(p, &from, &to) else {
            cannot_cast(p.at(token), &owned_type);
            return Err(());
        };
        p.push_il(inst);
        push_il_new_owned(p, &owned_type);
        return Ok(new_type);
    }
    let mut old_type = gen_il_read(expr, p, 0)?.get_type();
    if old_type == Type::Never {
        return Ok(new_type);
    }
    let given_type = old_type.clone();
    if let Type::Owned(class) = &given_type {
        push_il_owned_content(p, &given_type);
        old_type = class.get_type();
    }
    if new_type.get_type().has_unknown() {
        report_error(
            p.at(token),
            Code::UnknownType,
            "type annotations needed for this cast",
        );
        return Err(());
    }
    if let Some(inst) = foreign_cast_inst(p, &old_type, &new_type.get_type()) {
        check_foreign(p, token, &old_type, &new_type.get_type());
        p.push_il(inst);
        return Ok(new_type);
    }
    if is_narrowing(p, &old_type, &new_type.get_type()) {
        return report_narrowing(p, token, &given_type, &new_type.get_type());
    }
    if matches!(old_type, Type::Fn(..)) && new_type.get_type().accepts(&old_type) {
        return Ok(new_type);
    }
    let is_number = matches!(old_type, Type::Numeric(_) | Type::Float(_)) || is_native(&old_type);
    // 符号のない値は、上の桁を0で埋めて拡張する
    let is_unsigned = old_type.is_unsigned()
        || matches!(old_type, Type::Enum(..)) && p.enum_repr(&old_type).is_unsigned()
        || matches!(old_type, Type::Bool | Type::Char)
        || old_type.il_keyword() == Some("native uint");
    let (castable, insts): (bool, &[Inst]) = match new_type.get_type() {
        Type::Numeric(ty) => (
            is_number || matches!(old_type, Type::Enum(..) | Type::Bool | Type::Char),
            match ty {
                Numeric::I64 | Numeric::U64 if is_unsigned => &[Inst::ConvU8],
                _ => &[ty.conv_inst()],
            },
        ),
        Type::Float(ty) => (
            is_number,
            match ty {
                Float::F32 if is_unsigned => &[Inst::ConvRUn, Inst::ConvR4],
                Float::F32 => &[Inst::ConvR4],
                _ if is_unsigned => &[Inst::ConvRUn, Inst::ConvR8],
                _ => &[Inst::ConvR8],
            },
        ),
        ty if is_native(&ty) => (
            is_number,
            if is_unsigned {
                &[Inst::ConvU]
            } else {
                &[Inst::ConvI]
            },
        ),
        Type::Bool => (old_type == Type::Bool, &[Inst::LdcI4(0), Inst::Cgt]),
        Type::Char => (
            matches!(old_type, Type::Char | Type::Numeric(_)),
            &[Inst::ConvU2],
        ),
        _ => (false, &[]),
    };
    if !castable {
        cannot_cast(p.at(token), &new_type.get_type());
        if matches!(new_type.get_type(), Type::Numeric(_)) && !p.variant_names(&old_type).is_empty()
        {
            p.at(token)
                .help("only an enum whose values have no fields can be converted into a number");
        }
    }
    if let (Type::Float(_), Type::Numeric(ty)) = (&old_type, new_type.get_type()) {
        push_il_float_to_int(p, ty);
    } else {
        p.push_il_insts(insts);
    }
    Ok(new_type)
}

/// スタックにある小数を、`ty`型の、最も近い値に変換する
fn push_il_float_to_int(p: &Program, ty: Numeric) {
    p.push_il(Inst::ConvR8);
    if ty == Numeric::U64 {
        let params = &["float64"];
        let method = IlMethod::new("unsigned int64", "[adelie_std]'std'", "to_u64", params);
        return p.push_il(Inst::Call(method));
    }
    let (min, max) = ty.range();
    let params = &["float64", "int64", "int64"];
    p.push_il_insts(&[
        Inst::LdcI8(min as i64),
        Inst::LdcI8(max as i64),
        Inst::Call(IlMethod::new(
            "int64",
            "[adelie_std]'std'",
            "to_int",
            params,
        )),
        ty.conv_inst(),
    ]);
}

/// `System.IntPtr`か`System.UIntPtr`か
fn is_native(ty: &Type) -> bool {
    matches!(ty.il_keyword(), Some("native int" | "native uint"))
}

/// `from`型の値が、実行するまで分からない型なので、`to`型に変換できないことを報告する
fn report_narrowing(p: &Program, token: &[Token], from: &Type, to: &Type) -> Result<RRType> {
    let target = match to {
        Type::Owned(class) => &class.get_type(),
        _ => to,
    };
    // 所有している値は、`Object`を受け取る関数にそのまま渡せない
    let value = match from {
        Type::Owned(_) => "x as System::Object",
        _ => "x",
    };
    check_downcast(p.at(token), p, target)?;
    cannot_cast(p.at(token), to);
    p.at(token).help(&format!(
        "the value of type `{from}` may be of another type. Use `std::any::downcast::<{target}>({value})`, which returns `None` in that case"
    ));
    Err(())
}

/// .NETの型から、または.NETの型に変換する命令。変換できない場合は`None`
fn foreign_cast_inst(p: &Program, from: &Type, to: &Type) -> Option<Inst> {
    if matches!(from, Type::Ptr(..)) {
        return None;
    }
    if matches!(to, Type::Enum(Some(_), ..)) && matches!(from, Type::Numeric(_)) {
        let repr = p.enum_repr(to);
        return Some(if repr.is_long() && from.is_unsigned() {
            Inst::ConvU8
        } else {
            repr.conv_inst()
        });
    }
    if is_foreign_reference(to) && p.conversion(from, to).is_some() {
        return Some(if from.may_be_valuetype() {
            Inst::Box(from.to_ilstr())
        } else {
            Inst::Nop
        });
    }
    None
}

/// .NETのクラスかインターフェイスか
fn is_foreign_reference(ty: &Type) -> bool {
    matches!(ty, Type::Class(kind, Some(_), ..) if *kind != ClassKind::Struct)
}

/// `foreign_cast_inst`で変換できない`from`型の値が、実行時には`to`型の値になっている場合があるか
fn is_narrowing(p: &Program, from: &Type, to: &Type) -> bool {
    is_foreign_reference(from)
        && p.conversion(to, from).is_some()
        && p.conversion(from, to).is_none()
}

pub(super) fn gen_il_unaryop(
    token: &[Token],
    p: &Program,
    kind: UnaryOpKind,
    expr: Node,
) -> Result<RRType> {
    match kind {
        UnaryOpKind::Not => {
            let ty = gen_il_operand(expr, p, 0)?;
            match ty.get_type() {
                Type::Bool => p.push_il_insts(&[Inst::LdcI4(0), Inst::Ceq]),
                Type::Numeric(_) => {
                    p.push_il(Inst::Not);
                    push_il_wrap(p, &ty.get_type());
                }
                Type::Never => (),
                ty if p.implements(&ty, StdTrait::Not) => {
                    push_il_operator(p.at(token), p, StdTrait::Not, &ty)?
                }
                ty => {
                    report_error(
                        p.at(token),
                        Code::InvalidOperand,
                        &format!("cannot apply unary operator `!` to type `{ty}`"),
                    );
                    if let Some(help) = suggest_operand(p, StdTrait::Not, &ty, None) {
                        p.at(token).suggest(help);
                    }
                    return Err(());
                }
            }
            Ok(ty)
        }
        UnaryOpKind::Neg => {
            let ty = gen_il_operand(expr, p, 0)?;
            match ty.get_type() {
                ty if ty.is_unsigned() => {
                    cannot_negate(p.at(token), &ty);
                    p.at(token).help("unsigned values cannot be negated");
                    return Err(());
                }
                Type::Numeric(_) | Type::Float(_) => {
                    p.push_il(Inst::Neg);
                    push_il_wrap(p, &ty.get_type());
                }
                Type::Never => (),
                ty if p.implements(&ty, StdTrait::Neg) => {
                    push_il_operator(p.at(token), p, StdTrait::Neg, &ty)?
                }
                ty => {
                    cannot_negate(p.at(token), &ty);
                    if let Some(help) = suggest_operand(p, StdTrait::Neg, &ty, None) {
                        p.at(token).suggest(help);
                    }
                    return Err(());
                }
            }
            Ok(ty)
        }
        UnaryOpKind::Ref(kind) => {
            let is_place = kind == RefKind::Shared && expr.is_place();
            let ty = if is_place {
                gen_il_read(expr, p, 0)?
            } else {
                gen_il(expr, p, Access::Address)?
            };
            let target = ty.get_type();
            if target == Type::Never {
                return Ok(ty);
            }
            if is_place {
                let target = push_il_shared(p, &target);
                push_il_new_ref(p, &target);
            } else if kind == RefKind::Shared {
                push_il_share(p, &target);
            }
            Ok(RRType::new(Type::Ptr(kind, ty)))
        }
        UnaryOpKind::Deref => unreachable!(),
    }
}

/// スタックにある値を、`Box<T>`の`ty`型の値に入れる命令
pub(super) fn new_box(ty: &Type) -> Inst {
    Inst::Newobj(IlMethod::constructor(&ty.to_ilstr(), &["!0"]))
}

/// `Box<T>`か`Type::Owned`の`ty`型の、中身の値を入れるフィールド
pub(super) fn box_content(ty: &Type) -> IlField {
    IlField {
        ty: "!0".to_string(),
        owner: ty.to_ilstr(),
        name: "value".to_string(),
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
        Type::Ptr(kind, ty) => {
            let ty = match target_of(kind, &ty) {
                target @ Type::Ptr(..) => RRType::new(target),
                _ => ty,
            };
            let is_address = access.needs_address(&ty.get_type());
            if !is_address {
                push_il_load_indirect(p, &ty.get_type());
                push_il_drop_unit(p, &ty);
            }
            Ok((ty, is_address))
        }
        own_ty @ (Type::Box(_) | Type::Owned(_)) => {
            let ty = own_ty.contents()[0].clone();
            let is_address = access.needs_address(&ty.get_type());
            let content = box_content(&own_ty);
            p.push_il(if is_address {
                Inst::Ldflda(content)
            } else {
                Inst::Ldfld(content)
            });
            if !is_address {
                push_il_drop_unit(p, &ty);
            }
            Ok((ty, is_address))
        }
        ty => {
            cannot_dereference(p.at(token), &ty);
            Err(())
        }
    }
}

/// スタックにある2つの`ty`型の値を比較する命令。比較演算子でない場合は`None`
fn compare_insts(kind: BinaryOpKind, ty: &Type) -> Option<&'static [Inst]> {
    let is_unsigned = ty.is_unsigned();
    // `<=`は「`>`ではない」で表すので、`NaN`の場合に`>`が成り立つことにする
    let is_unordered = is_unsigned || matches!(ty, Type::Float(_));
    Some(match kind {
        BinaryOpKind::Lt if is_unsigned => &[Inst::CltUn],
        BinaryOpKind::Gt if is_unsigned => &[Inst::CgtUn],
        BinaryOpKind::Le if is_unordered => &[Inst::CgtUn, Inst::LdcI4(0), Inst::Ceq],
        BinaryOpKind::Ge if is_unordered => &[Inst::CltUn, Inst::LdcI4(0), Inst::Ceq],
        BinaryOpKind::Eq => &[Inst::Ceq],
        BinaryOpKind::Lt => &[Inst::Clt],
        BinaryOpKind::Gt => &[Inst::Cgt],
        BinaryOpKind::Ne => &[Inst::Ceq, Inst::LdcI4(0), Inst::Ceq],
        BinaryOpKind::Le => &[Inst::Cgt, Inst::LdcI4(0), Inst::Ceq],
        BinaryOpKind::Ge => &[Inst::Clt, Inst::LdcI4(0), Inst::Ceq],
        _ => return None,
    })
}

/// スタックにある2つの、整数か浮動小数点数の`ty`型の値を計算する命令。計算できない場合は`None`
fn calculate_inst(kind: BinaryOpKind, ty: &Type) -> Option<Inst> {
    let is_unsigned = ty.is_unsigned();
    Some(match kind {
        BinaryOpKind::Add => Inst::Add,
        BinaryOpKind::Sub => Inst::Sub,
        BinaryOpKind::Mul => Inst::Mul,
        BinaryOpKind::Div if is_unsigned => Inst::DivUn,
        BinaryOpKind::Div => Inst::Div,
        BinaryOpKind::Rem if is_unsigned => Inst::RemUn,
        BinaryOpKind::Rem => Inst::Rem,
        _ if matches!(ty, Type::Float(_)) => return None,
        BinaryOpKind::BitXor => Inst::Xor,
        BinaryOpKind::BitAnd => Inst::And,
        BinaryOpKind::BitOr => Inst::Or,
        _ => return None,
    })
}

/// スタックにある2つの`ty`型の値を割り算する、標準ライブラリの関数。
/// ILの`div`と`rem`は、最小値を`-1`で割ると、範囲を超えた部分を捨てずに例外になる。
/// 小さい整数型は`int32`で計算するので、この関数を使わなくてよい
fn division_fn(kind: BinaryOpKind, ty: &Type) -> Option<Inst> {
    let name = match kind {
        BinaryOpKind::Div => "div",
        BinaryOpKind::Rem => "rem",
        _ => return None,
    };
    let ty = match ty {
        Type::Numeric(Numeric::I32 | Numeric::Integer) => "int32",
        Type::Numeric(Numeric::I64) => "int64",
        _ => return None,
    };
    Some(Inst::Call(IlMethod::new(
        ty,
        "[adelie_std]'std'",
        name,
        &[ty, ty],
    )))
}

/// スタックにある、`ty`型の値を割る数が、`0`ではないことを確かめる
fn push_il_divisor(p: &Program, token: &[Token], ty: Numeric) {
    let ty = if ty.is_long() { "int64" } else { "int32" };
    push_il_location(p, token);
    p.push_il(Inst::Call(IlMethod::new(
        ty,
        "[adelie_std]'std'",
        "divisor",
        &[ty, "string"],
    )));
}

/// 2つの文字列を受け取る、`System.String`の関数
pub(super) fn string_fn(rettype: &str, name: &str) -> IlMethod {
    IlMethod::new(rettype, "System.String", name, &["string", "string"])
}

/// スタックにある計算の結果のうち、`ty`型の範囲に入らない部分を捨てる
fn push_il_wrap(p: &Program, ty: &Type) {
    if let Type::Numeric(ty) = ty
        && ty.is_small()
    {
        p.push_il(ty.conv_inst());
    }
}

/// 2つの値の型が違うことを報告する
pub fn report_mismatched_operands(at: Location, lhs: &Type, rhs: &Type, is_comparison: bool) {
    mismatched_without_conversion(at, lhs, rhs);
    if let Some(help) = suggest_common_type(lhs, rhs, is_comparison) {
        at.suggest(help);
    }
    if let (Type::Ptr(_, ty), other) | (other, Type::Ptr(_, ty)) = (lhs, rhs)
        && ty.get_type().unify(other).is_some()
    {
        at.help(DEREF_HELP);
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
        no_operator(p.at(token), kind, ltype, rtype);
        if let Some(help) = p.suggest_cause(&causes) {
            let is_comparable = of_trait == StdTrait::Eq
                && causes.len() == 1
                && matches!(ltype, Type::Class(_, Some(_), ..) | Type::Owned(_));
            p.at(token).suggest(match is_comparable {
                true => help.map(|help| format!("use `.Equals(..)`, or {help}")),
                false => help,
            });
        }
        return Err(());
    }
    push_il_call_runtime(p.at(token), p, name, &[ltype])?;
    match kind {
        BinaryOpKind::Eq => (),
        BinaryOpKind::Ne => p.push_il_insts(&[Inst::LdcI4(0), Inst::Ceq]),
        _ => {
            p.push_il(Inst::LdcI4(0));
            p.push_il_insts(compare_insts(kind, &Type::Numeric(Numeric::I32)).unwrap());
        }
    }
    Ok(())
}

/// スタックにある`ty`型の値を、`Neg`か`Not`の関数で計算する。結果も`ty`型になる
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
fn suggest_operand(
    p: &Program,
    of_trait: StdTrait,
    ltype: &Type,
    rtype: Option<&Type>,
) -> Option<Help> {
    let lvalue = ltype.clone().auto_deref();
    let rvalue = rtype.map(|ty| ty.clone().auto_deref());
    let operator = of_trait.operator();
    if (&lvalue, rvalue.as_ref()) == (&Type::Bool, Some(&Type::Bool)) {
        // 短絡評価をしない演算子は、`bool`では使えない
        let operator = match of_trait {
            StdTrait::BitAnd => "&&",
            StdTrait::BitOr => "||",
            StdTrait::BitXor => "!=",
            _ => return None,
        };
        return Some(format!("use `{operator}` instead").into());
    }
    if matches!(of_trait, StdTrait::Shl | StdTrait::Shr)
        && matches!(lvalue, Type::Numeric(_))
        && let Some(rvalue) = &rvalue
    {
        // ずらす幅には、どの整数型も使える
        return Some(if matches!(rvalue, Type::Numeric(_)) {
            DEREF_HELP.into()
        } else {
            format!("the right operand of `{operator}` must be an integer").into()
        });
    }
    if let Some(rvalue) = &rvalue
        && [&lvalue, rvalue].map(Fallible::from_type) != [None, None]
        && let Some(help) = suggest_common_type(&lvalue, rvalue, false)
    {
        return Some(help.into());
    }
    let of_operands = match &rvalue {
        Some(rvalue) => of_trait.with_args(vec![RRType::new(rvalue.clone())]),
        None => of_trait.ty(),
    };
    let Err(causes) = p.check_implemented(&lvalue, &of_operands) else {
        return Some(DEREF_HELP.into());
    };
    if let Some(rvalue) = &rvalue {
        let mut types = p.operand_types(&lvalue, of_trait);
        types.retain(|ty| ty.unify(rvalue).is_none());
        if let [ty] = &types[..]
            && *ty == lvalue
        {
            return Some(format!("both operands of `{operator}` must have the same type").into());
        }
        if !types.is_empty() {
            let types = list(&types, "or");
            return Some(format!("the right operand of `{operator}` must be {types}").into());
        }
        if lvalue.unify(rvalue).is_none() {
            // 演算子と同じ名前のメソッドがある場合
            let name = &p.find_trait(&of_trait.ty())?.functions[0].name;
            let methods = p.find_methods(&RRType::new(lvalue.clone()), name, &[]);
            let is_method = methods.is_ok_and(|methods| {
                methods
                    .iter()
                    .any(|method| (method.params.iter()).any(|ty| ty.get_type().may_equal(rvalue)))
            });
            if is_method {
                return Some(format!("call the method instead: `x.{name}(y)`").into());
            }
        }
    }
    if let Type::Box(ty) = &lvalue
        && p.implements(&ty.get_type(), of_trait)
    {
        return Some("add `*` to use the value in the `Box`".into());
    }
    p.suggest_cause(&causes)
}

/// 二項演算子で計算できない型の値を使ったことを報告する
fn report_operands(at: Location, p: &Program, kind: BinaryOpKind, ltype: &Type, rtype: &Type) {
    if matches!(ltype, Type::Char | Type::Bool | Type::String) && kind.is_arithmetic() {
        cannot_calculate(at, kind, ltype, rtype);
    } else {
        no_operator(at, kind, ltype, rtype);
    }
    let help = match (ltype, kind) {
        (Type::Char, _) if kind.is_arithmetic() => {
            Some("convert the character to a number with `x as i32`".into())
        }
        (Type::String, BinaryOpKind::Mul) if matches!(rtype, Type::Numeric(_)) => {
            Some("write `x.repeat(n)` to repeat the string".into())
        }
        _ if kind.is_comparison() => suggest_common_type(ltype, rtype, true).map(Help::from),
        _ => StdTrait::from_operator(kind)
            .and_then(|of_trait| suggest_operand(p, of_trait, ltype, Some(rtype))),
    };
    if let Some(help) = help {
        at.suggest(help);
    }
}

pub(super) fn gen_il_binaryop(
    token: &[Token],
    p: &Program,
    kind: BinaryOpKind,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    let slice = common_slice(p, &lhs, &rhs).filter(|_| kind.is_comparison());
    // 参照を比較する場合は、参照先の値を比較する
    let load = |ty: &Type| {
        if kind.is_comparison() {
            push_il_compared(p, ty, slice.as_ref())
        } else {
            ty.clone()
        }
    };
    let gen_il_side = if kind.is_comparison() {
        gen_il_read
    } else {
        gen_il_operand
    };
    let literal = match rhs.kind {
        NodeKind::Integer { num, .. } => Some(num),
        _ => None,
    };
    let mut operands = Operands::new(std::slice::from_ref(&rhs), 1);
    let lhs_ty = gen_il_side(lhs, p, 0)?.get_type();
    if !kind.is_comparison() {
        operands.push(p, &lhs_ty);
    }
    let ltype = load(&lhs_ty);
    let is_concat = kind == BinaryOpKind::Add && ltype == Type::String;
    // `a + b + c`は、途中の文字列を作らずに、1回で連結する
    let strings = if is_concat { split_concat(p, 1) } else { 1 };
    let rhs_ty = gen_il_side(rhs, p, strings)?.get_type();
    let rtype = load(&rhs_ty);
    operands.finish(p);
    if ltype == Type::Never {
        return Ok(RRType::new(ltype));
    }
    if let Some(of_trait) = StdTrait::from_operator(kind) {
        let rtype = RRType::new(rtype.clone());
        let is_implemented =
            |ty: &Type| (p.check_implemented(ty, &of_trait.with_args(vec![rtype.clone()]))).is_ok();
        let ltype = RRType::new(ltype.clone());
        if let Some(callee) = p
            .operator_fn(of_trait, &ltype, &rtype)
            .filter(|_| is_implemented(&ltype.get_type()))
        {
            let result = push_il_trait_fn(p.at(token), p, callee)?;
            push_il_drop_unit(p, &result);
            return Ok(ltype);
        }
    }
    if kind.is_shift() {
        if !matches!(
            (&ltype, &rtype),
            (Type::Numeric(_), Type::Numeric(_) | Type::Never)
        ) {
            report_operands(p.at(token), p, kind, &ltype, &rtype);
            return Err(());
        }
        if matches!(rtype, Type::Numeric(ty) if ty.is_long()) {
            p.push_il(Inst::ConvI4);
        }
        // ビット数以上ずらした時の.NETの結果は、CPUによって違うので、ビット数で割った余りだけずらす
        if let Type::Numeric(ty) = &ltype
            && !literal.is_some_and(|shift| (0..ty.bits().into()).contains(&shift))
        {
            p.push_il_insts(&[Inst::LdcI4(ty.bits() - 1), Inst::And]);
        }
        p.push_il(match kind {
            BinaryOpKind::Shl => Inst::Shl,
            _ if ltype.is_unsigned() => Inst::ShrUn,
            _ => Inst::Shr,
        });
        push_il_wrap(p, &ltype);
        return Ok(RRType::new(ltype));
    }
    match (&ltype, kind, compare_insts(kind, &ltype)) {
        (Type::Numeric(_) | Type::Float(_) | Type::Char | Type::Bool, _, Some(insts)) => {
            p.push_il_insts(insts)
        }
        // .NETの`enum`は、値を比較したり、組み合わせたりして使う
        (Type::Enum(Some(_), ..), BinaryOpKind::Eq | BinaryOpKind::Ne, Some(insts)) => {
            p.push_il_insts(insts)
        }
        (Type::Enum(Some(_), ..), BinaryOpKind::BitXor, _) => p.push_il(Inst::Xor),
        (Type::Enum(Some(_), ..), BinaryOpKind::BitAnd, _) => p.push_il(Inst::And),
        (Type::Enum(Some(_), ..), BinaryOpKind::BitOr, _) => p.push_il(Inst::Or),
        (Type::Numeric(_) | Type::Float(_), _, None) => {
            let Some(inst) = calculate_inst(kind, &ltype) else {
                report_operands(p.at(token), p, kind, &ltype, &rtype);
                return Err(());
            };
            if matches!(kind, BinaryOpKind::Div | BinaryOpKind::Rem)
                && let Type::Numeric(ty) = ltype
            {
                match literal {
                    Some(0) => {
                        report_error(
                            p.at(token),
                            Code::OutOfRange,
                            "this calculation divides a number by zero",
                        );
                        return Err(());
                    }
                    Some(_) => (),
                    None => push_il_divisor(p, token, ty),
                }
            }
            // `-1`以外の数で割る場合は、範囲を超えない
            let is_safe_divisor = literal.is_some_and(|num| num != -1);
            let division = division_fn(kind, &ltype).filter(|_| !is_safe_divisor);
            p.push_il(division.unwrap_or(inst));
            push_il_wrap(p, &ltype);
        }

        (Type::String, BinaryOpKind::Add, _) => {
            let strings = strings + split_concat(p, strings);
            let strings = strings - join_literals(p) as usize;
            if strings > 1 {
                push_il_concat(p, strings);
            }
        }
        (Type::String, BinaryOpKind::Eq, _) => {
            p.push_il(Inst::Call(string_fn("bool", "op_Equality")))
        }
        (Type::String, BinaryOpKind::Ne, _) => {
            p.push_il(Inst::Call(string_fn("bool", "op_Inequality")))
        }
        (Type::String, _, Some(insts)) => {
            p.push_il(Inst::Call(string_fn("int32", "CompareOrdinal")));
            p.push_il(Inst::LdcI4(0));
            p.push_il_insts(insts);
        }
        (_, _, Some(_)) if ltype.unify(&rtype).is_some() => {
            gen_il_trait_comparison(token, p, kind, &ltype, &rtype)?
        }

        _ => {
            report_operands(p.at(token), p, kind, &ltype, &rtype);
            return Err(());
        }
    }
    let Some(ty) = lhs_ty.unify(&rhs_ty) else {
        report_mismatched_operands(p.at(token), &lhs_ty, &rhs_ty, kind.is_comparison());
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
        ShortCircuitOpKind::And => (0, Inst::Brfalse(end_label.clone())),
        ShortCircuitOpKind::Or => (1, Inst::Brtrue(end_label.clone())),
    };
    p.push_il(Inst::LdcI4(value));
    let stacked = p.stacked.replace(p.stacked.get() + 1);
    let lty = gen_il_condition(p, lhs);
    p.stacked.set(stacked);
    lty?;
    p.push_il(branch);
    p.push_il(Inst::Pop);
    gen_il_condition(p, rhs)?;
    p.push_il_label(&end_label);
    Ok(RRType::new(Type::Bool))
}
