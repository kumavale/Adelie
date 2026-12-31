//! 定数の値の計算
//!
//! 定数には、コンパイルする時に値が決まる、リテラル、演算子、他の定数と、それらを入れた配列や構造体などを書ける。
//! 計算の結果が型の範囲に入らない場合は、値が変わってしまう前に、エラーにする

use crate::analysis::object::created_with;
use crate::error::{Code, Location, not_mutable, report_error};
use crate::program::Program;
use crate::program::argument::is_default_name;
use crate::program::constant::ConstantValue;
use crate::program::function::Function;
use crate::program::library::member::Constant as LibraryConstant;
use crate::program::resolve::{Def, NameKind};
use crate::program::types::{Float, Numeric, Type};
use crate::syntax::ast::{
    Args, BinaryOpKind, Node, NodeKind, Path, PathValue, ShortCircuitOpKind, UnaryOpKind,
};
use crate::syntax::token::Token;
use std::rc::Rc;

/// `+`でつなげた文字列の、バイト数の上限。`A = B + B`のような定数を繰り返して、大きくなりすぎないようにする
const MAX_STRING_LEN: usize = 1 << 20;

const USE_VEC: &str = "use `Vec` if the length is decided when the program runs";

/// 定数を使う場所
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ConstantKind {
    /// `const`
    Item,
    /// `[T; N]`の`N`
    ArrayLen,
    /// 仮引数の既定値
    Default,
}

impl ConstantKind {
    /// `const`と同じように登録した、`func`の種類
    pub fn of(func: &Function) -> Self {
        if is_default_name(&func.name) {
            ConstantKind::Default
        } else {
            ConstantKind::Item
        }
    }
}

/// 型と値。型は、`{integer}`などの決まっていないものにはならない
type Value = (Type, ConstantValue);

/// 配列などの値。中の値は使えないので、型も必要ない
const AGGREGATE: Value = (Type::Unknown, ConstantValue::Aggregate);

/// `node`の中で使っている、他の定数。定数の中に書けない式がある場合は、エラーを報告する
pub fn find_dependencies<'a>(
    p: &Program<'a>,
    node: &Node<'a>,
    kind: ConstantKind,
) -> Option<Vec<Rc<Function<'a>>>> {
    let mut found = vec![];
    visit(p, node, kind, &mut found).then_some(found)
}

fn visit<'a>(
    p: &Program<'a>,
    node: &Node<'a>,
    kind: ConstantKind,
    found: &mut Vec<Rc<Function<'a>>>,
) -> bool {
    let mut visit_all = |nodes: &mut dyn Iterator<Item = &Node<'a>>| {
        // 誤りがあっても、残りも調べて、まとめて報告する
        let invalid = nodes.filter(|node| !visit(p, node, kind, found)).count();
        invalid == 0
    };
    match &node.kind {
        NodeKind::Integer { .. } | NodeKind::Float { .. } | NodeKind::String { .. } => true,
        NodeKind::Array { items, .. } | NodeKind::Tuple { items } => visit_all(&mut items.iter()),
        NodeKind::Struct {
            obj, path, names, ..
        } if created_with(p, path, &obj.borrow().ty.get_type(), names).is_some() => {
            report(p, node.token, "create a .NET object", kind)
        }
        NodeKind::Struct { values, .. } => visit_all(&mut values.iter()),
        NodeKind::Repeat { value: expr, .. }
        | NodeKind::Cast { expr, .. }
        | NodeKind::UnaryOp {
            kind: UnaryOpKind::Neg | UnaryOpKind::Not,
            expr,
        } => visit(p, expr, kind, found),
        NodeKind::BinaryOp { lhs, rhs, .. } | NodeKind::ShortCircuitOp { lhs, rhs, .. } => {
            visit_all(&mut [&**lhs, &**rhs].into_iter())
        }
        // `..base`とその前の値を、コンパイラが作った変数に入れている
        NodeKind::Variable { obj } if obj.borrow().is_operand() => true,
        NodeKind::Block { stmts }
            if let Some((last, stmts)) = stmts.split_last()
                && stmts.iter().all(Node::binds_operand) =>
        {
            visit_all(&mut stmts.iter().chain([last]))
        }
        NodeKind::Let {
            init: Some(init), ..
        } if node.binds_operand() => visit(p, init, kind, found),
        NodeKind::Call { path, args, .. } => match p.find_def(path, NameKind::Value) {
            Ok(Def::Constructor(..)) => visit_all(&mut args.values.iter()),
            _ => report(p, node.token, "call a function", kind),
        },
        NodeKind::Path { path, .. } => match p.find_def(path, NameKind::Value) {
            Ok(Def::Fn(func) | Def::AssociatedFn(_, func)) if func.is_const => {
                found.push(func);
                true
            }
            Err(_) if path.is_outer && path.segments.len() == 1 => {
                report_variable(p, node.token, path, kind)
            }
            // 他のエラーは、型検査で報告する
            _ => true,
        },
        NodeKind::Variable { .. } | NodeKind::Field { .. } | NodeKind::ArrayRef { .. } => {
            report(p, node.token, "use a part of another value", kind)
        }
        NodeKind::UnaryOp { .. } => report(p, node.token, "use a reference", kind),
        NodeKind::Lambda { .. } => report(p, node.token, "use a closure", kind),
        NodeKind::Method { .. } | NodeKind::CallValue { .. } | NodeKind::Builtin { .. } => {
            report(p, node.token, "call a function", kind)
        }
        // `()`は、型検査で型が違うことを報告する
        NodeKind::Empty => true,
        _ => report(p, node.token, "use this expression", kind),
    }
}

/// 定数`name`を変更しようとしたことを報告する
#[track_caller]
pub fn report_changed(at: Location, action: &str, name: &str) {
    not_mutable(at, action, &format!("`{name}` is a constant"));
    at.help(&format!("copy it into a variable: `let mut x = {name};`"));
}

/// 定数の中には書けない式を報告する
fn report(p: &Program, token: &[Token], action: &str, kind: ConstantKind) -> bool {
    let at = p.at(token);
    match kind {
        ConstantKind::Item => {
            report_error(
                at,
                Code::NotConstant,
                &format!("cannot {action} in a constant"),
            );
            at.help(
                "a constant can be made only of literals, operators, other constants, and the arrays, tuples, structs and enums that contain them",
            );
        }
        ConstantKind::ArrayLen => {
            report_error(
                at,
                Code::NotConstant,
                &format!(
                    "cannot {action} in the length of an array, because it must be a constant"
                ),
            );
            at.help(USE_VEC);
        }
        ConstantKind::Default => {
            report_error(
                at,
                Code::InvalidParam,
                &format!("cannot {action} in a default value"),
            );
            at.help(
                "a default value can be made only of literals, operators, constants, and the arrays, tuples, structs and enums that contain them",
            );
        }
    }
    false
}

fn report_variable(p: &Program, token: &[Token], path: &Path, kind: ConstantKind) -> bool {
    let at = p.at(token);
    let name = path.name();
    match kind {
        ConstantKind::Item => {
            report_error(
                at,
                Code::NotConstant,
                &format!("cannot use the variable `{name}` in a constant"),
            );
            at.help("declare it with `const`, or use `let` instead of `const`");
        }
        ConstantKind::ArrayLen => {
            report_error(
                at,
                Code::NotConstant,
                &format!("the length of an array must be a constant, but `{name}` is a variable"),
            );
            at.help(USE_VEC);
        }
        ConstantKind::Default => {
            report_error(
                at,
                Code::InvalidParam,
                &format!("cannot use the variable `{name}` in a default value"),
            );
            at.help(
                "receive an `Option` whose default value is `None`, and choose the value in the function",
            );
        }
    }
    false
}

/// 型検査とコード生成が終わった`node`の値。計算できない場合は、エラーを報告する
pub fn evaluate(p: &Program, node: &Node) -> Option<Value> {
    let value = match &node.kind {
        NodeKind::Integer { ty, num } => {
            (default_type(ty.get_type()), ConstantValue::Integer(*num))
        }
        NodeKind::Float { ty, num } => {
            let ty = default_type(ty.get_type());
            let num = num.parse().ok()?;
            (ty.clone(), ConstantValue::Float(round(num, &ty)))
        }
        NodeKind::String { ty, str } => (ty.get_type(), ConstantValue::String(str.clone())),
        NodeKind::Path { value, .. } => path_value(p, node.token, value.borrow().as_ref()?)?,
        NodeKind::Array { items: nodes, .. }
        | NodeKind::Tuple { items: nodes }
        | NodeKind::Struct { values: nodes, .. }
        | NodeKind::Call {
            args: Args { values: nodes, .. },
            ..
        } => {
            // 誤りがあっても、残りも調べて、まとめて報告する
            let values = nodes.iter().map(|node| evaluate(p, node));
            let values = values.collect::<Vec<_>>();
            values.into_iter().collect::<Option<Vec<_>>>()?;
            AGGREGATE
        }
        NodeKind::Variable { .. } => AGGREGATE,
        NodeKind::Repeat { value, .. } => {
            evaluate(p, value)?;
            AGGREGATE
        }
        NodeKind::Block { stmts } => {
            let (last, stmts) = stmts.split_last()?;
            for stmt in stmts {
                if let NodeKind::Let {
                    init: Some(init), ..
                } = &stmt.kind
                {
                    evaluate(p, init)?;
                }
            }
            evaluate(p, last)?
        }
        NodeKind::Cast { ty, expr } => {
            cast(p, evaluate(p, expr)?, ty.get_type()).or_else(|| unsupported(p, node.token))?
        }
        NodeKind::UnaryOp { kind, expr } => {
            let (ty, value) = evaluate(p, expr)?;
            let value = match (kind, value) {
                (UnaryOpKind::Neg, ConstantValue::Integer(num)) => ConstantValue::Integer(-num),
                (UnaryOpKind::Neg, ConstantValue::Float(num)) => ConstantValue::Float(-num),
                (UnaryOpKind::Not, ConstantValue::Integer(num)) if ty == Type::Bool => {
                    ConstantValue::Integer(1 - num)
                }
                (UnaryOpKind::Not, ConstantValue::Integer(num)) => {
                    let num = if ty.is_unsigned() {
                        integer_type(p, &ty)?.range().1 - num
                    } else {
                        !num
                    };
                    ConstantValue::Integer(num)
                }
                _ => return unsupported(p, node.token),
            };
            (ty, value)
        }
        NodeKind::BinaryOp { kind, lhs, rhs } => {
            let (ty, lhs) = evaluate(p, lhs)?;
            let (_, rhs) = evaluate(p, rhs)?;
            binary_op(p, node.token, *kind, &ty, lhs, rhs)?
        }
        NodeKind::ShortCircuitOp { kind, lhs, rhs } => {
            let (ty, lhs) = evaluate(p, lhs)?;
            // 使わない場合も、誤りがないかを調べる
            let (_, rhs) = evaluate(p, rhs)?;
            let is_true = lhs == ConstantValue::Integer(1);
            let value = match kind {
                ShortCircuitOpKind::And if is_true => rhs,
                ShortCircuitOpKind::Or if !is_true => rhs,
                _ => lhs,
            };
            (ty, value)
        }
        _ => return unsupported(p, node.token),
    };
    check_range(p, node, &value)?;
    Some(value)
}

fn unsupported<T>(p: &Program, token: &[Token]) -> Option<T> {
    report(p, token, "use this expression", ConstantKind::Item);
    None
}

/// 型推論で決まらなかったリテラルの型は、`i32`か`f64`になる
fn default_type(ty: Type) -> Type {
    match ty {
        Type::Numeric(Numeric::Integer) => Type::Numeric(Numeric::I32),
        Type::Float(Float::F) => Type::Float(Float::F64),
        ty => ty,
    }
}

/// 整数で表す値の型の、値の範囲と同じ範囲の整数型
fn integer_type(p: &Program, ty: &Type) -> Option<Numeric> {
    match ty {
        Type::Numeric(ty) => Some(*ty),
        Type::Char => Some(Numeric::U16),
        Type::Enum(..) => Some(p.enum_repr(ty)),
        _ => None,
    }
}

/// `f32`の値は、計算するたびに`f32`に丸める
fn round(num: f64, ty: &Type) -> f64 {
    if *ty == Type::Float(Float::F32) {
        (num as f32).into()
    } else {
        num
    }
}

/// 計算した値が、型の範囲に入っているか。リテラルの範囲は、`gen_il_integer`で調べる
fn check_range(p: &Program, node: &Node, (ty, value): &Value) -> Option<()> {
    let is_calculated = matches!(
        node.kind,
        NodeKind::UnaryOp { .. } | NodeKind::BinaryOp { .. }
    );
    if is_calculated
        && let ConstantValue::Integer(num) = value
        && let Some(numeric) = integer_type(p, ty)
        && let (min, max) = numeric.range()
        && !(min..=max).contains(num)
    {
        let at = p.at(node.token);
        report_error(
            at,
            Code::OutOfRange,
            &format!("this calculation overflows `{ty}`"),
        );
        // `i128`の範囲を超えた値は、正確には分からない
        at.help(&if *num == i128::MAX {
            format!("the range of `{ty}` is `{min}..<={max}`")
        } else {
            format!("the result is `{num}`, but the range of `{ty}` is `{min}..<={max}`")
        });
        return None;
    }
    Some(())
}

/// 他の定数や、`enum`の値
fn path_value(p: &Program, token: &[Token], value: &PathValue) -> Option<Value> {
    Some(match value {
        PathValue::Constant(constant) => (constant.ty.clone(), constant.value.clone()),
        PathValue::Variant(ed, field) => (ed.ty(), ConstantValue::Integer(field.value.into())),
        PathValue::Constructor(_) => AGGREGATE,
        PathValue::StaticField(field) => {
            let value = match &field.constant {
                Some(LibraryConstant::I32(num)) => {
                    integer_value(p, &field.ty.get_type(), (*num).into())
                }
                Some(LibraryConstant::I64(num)) => {
                    integer_value(p, &field.ty.get_type(), (*num).into())
                }
                Some(LibraryConstant::F32(num)) => ConstantValue::Float((*num).into()),
                Some(LibraryConstant::F64(num)) => ConstantValue::Float(*num),
                Some(LibraryConstant::String(str)) => ConstantValue::String(str.clone()),
                None => {
                    report(p, token, "use a static field", ConstantKind::Item);
                    return None;
                }
            };
            (field.ty.get_type(), value)
        }
        PathValue::Function(..) => {
            report(p, token, "use a function", ConstantKind::Item);
            return None;
        }
    })
}

/// .NETの定数の値。符号のない大きな値は、同じビットの負の数になっている
fn integer_value(p: &Program, ty: &Type, num: i128) -> ConstantValue {
    ConstantValue::Integer(match integer_type(p, ty) {
        Some(numeric) => wrap(num, numeric),
        None => num,
    })
}

/// `ty`型の範囲に入らない部分を捨てる
fn wrap(num: i128, ty: Numeric) -> i128 {
    match ty {
        Numeric::I8 => (num as i8).into(),
        Numeric::I16 => (num as i16).into(),
        Numeric::I32 | Numeric::Integer => (num as i32).into(),
        Numeric::I64 => (num as i64).into(),
        Numeric::U8 => (num as u8).into(),
        Numeric::U16 => (num as u16).into(),
        Numeric::U32 => (num as u32).into(),
        Numeric::U64 => (num as u64).into(),
    }
}

/// `as`で、`ty`型に変換した値。`gen_il_cast`と同じ結果になる。変換できない場合は`None`
fn cast(p: &Program, (from, value): Value, ty: Type) -> Option<Value> {
    let ty = default_type(ty);
    let value = match (value, &ty) {
        (value, _) if from == ty => value,
        (ConstantValue::Integer(num), Type::Float(Float::F32)) => {
            ConstantValue::Float((num as f32).into())
        }
        (ConstantValue::Integer(num), Type::Float(_)) => ConstantValue::Float(num as f64),
        (ConstantValue::Integer(num), _) => {
            ConstantValue::Integer(wrap(num, integer_type(p, &ty)?))
        }
        (ConstantValue::Float(num), Type::Float(_)) => ConstantValue::Float(round(num, &ty)),
        (ConstantValue::Float(num), Type::Numeric(numeric)) => {
            // 範囲に入らない値は、最も近い値になる。`NaN`は`0`になる
            let (min, max) = numeric.range();
            ConstantValue::Integer((num as i128).clamp(min, max))
        }
        _ => return None,
    };
    Some((ty, value))
}

fn binary_op(
    p: &Program,
    token: &[Token],
    kind: BinaryOpKind,
    ty: &Type,
    lhs: ConstantValue,
    rhs: ConstantValue,
) -> Option<Value> {
    use BinaryOpKind::*;
    let fail = |message: &str| {
        report_error(p.at(token), Code::OutOfRange, message);
        None
    };
    let value = match (lhs, rhs) {
        (ConstantValue::Integer(l), ConstantValue::Integer(r)) => match kind {
            Div | Rem if r == 0 => return fail("this calculation divides a number by zero"),
            Shl | Shr if !(0..integer_type(p, ty)?.bits().into()).contains(&r) => {
                let bits = integer_type(p, ty)?.bits();
                return fail(&format!(
                    "cannot shift a value of type `{ty}` by {r} bits, because it has only {bits} bits"
                ));
            }
            Add => ConstantValue::Integer(l + r),
            Sub => ConstantValue::Integer(l - r),
            // `u64`の最大値を掛けると、`i128`の範囲も超える
            Mul => ConstantValue::Integer(l.checked_mul(r).unwrap_or(i128::MAX)),
            Div => ConstantValue::Integer(l / r),
            Rem => ConstantValue::Integer(l % r),
            BitXor => ConstantValue::Integer(l ^ r),
            BitAnd => ConstantValue::Integer(l & r),
            BitOr => ConstantValue::Integer(l | r),
            // 実行する時と同じように、上の桁は捨てる
            Shl => ConstantValue::Integer(wrap(l << r, integer_type(p, ty)?)),
            Shr => ConstantValue::Integer(l >> r),
            Eq | Ne | Lt | Le | Gt | Ge => return Some(compare(kind, l.partial_cmp(&r))),
        },
        (ConstantValue::Float(l), ConstantValue::Float(r)) => {
            let num = match kind {
                Add => l + r,
                Sub => l - r,
                Mul => l * r,
                Div => l / r,
                Rem => l % r,
                Eq | Ne | Lt | Le | Gt | Ge => return Some(compare(kind, l.partial_cmp(&r))),
                _ => return unsupported(p, token),
            };
            ConstantValue::Float(round(num, ty))
        }
        (ConstantValue::String(l), ConstantValue::String(r)) => match kind {
            Add if l.len() + r.len() > MAX_STRING_LEN => {
                return fail("this string is too long for a constant");
            }
            Add => ConstantValue::String(l + &r),
            Eq | Ne => return Some(compare(kind, Some(l.cmp(&r)))),
            _ => return unsupported(p, token),
        },
        _ => return unsupported(p, token),
    };
    Some((ty.clone(), value))
}

/// 比べた結果`ordering`から、比較演算子の値を決める。`NaN`と比べた場合は`None`になる
fn compare(kind: BinaryOpKind, ordering: Option<std::cmp::Ordering>) -> Value {
    let result = match kind {
        BinaryOpKind::Eq => ordering.is_some_and(|ordering| ordering.is_eq()),
        BinaryOpKind::Ne => ordering.is_none_or(|ordering| ordering.is_ne()),
        BinaryOpKind::Lt => ordering.is_some_and(|ordering| ordering.is_lt()),
        BinaryOpKind::Le => ordering.is_some_and(|ordering| ordering.is_le()),
        BinaryOpKind::Gt => ordering.is_some_and(|ordering| ordering.is_gt()),
        _ => ordering.is_some_and(|ordering| ordering.is_ge()),
    };
    (Type::Bool, ConstantValue::Integer(result.into()))
}
