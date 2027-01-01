//! 型の合わない値の、直し方の案内

use crate::analysis::typing::try_op::Fallible;
use crate::error::{Fix, Help};
use crate::program::types::{Float, Numeric, Type};
use crate::standard::is_std;
use crate::syntax::token::{Token, TokenKind};

/// 参照の先の値が必要な場合
pub const DEREF_HELP: &str = "add `*` to use the value that the reference points to";

/// `message`の中の`` `x as i32` ``のような、最初のコードが、そのまま適用できる直し方になるもの
fn with_code(message: impl Into<String>) -> Help {
    let message = message.into();
    let code = message.split('`').nth(1).unwrap_or("x").to_string();
    Help::new(message, Fix::Expr(code))
}

const CHAR_HELP: &str = "write a character with single quotes, such as `'a'`";

/// `from_iter`で作る、標準ライブラリのコレクション
const COLLECTIONS: [&str; 4] = ["HashMap", "HashSet", "VecDeque", "BinaryHeap"];

/// `expect`型の場所に、`actual`型の値がある場合の、直し方。`token`は、エラーを報告する場所
pub(super) fn suggest_conversion(expect: &Type, actual: &Type, token: &[Token]) -> Option<Help> {
    suggest_wrapping(expect, actual)
        .or_else(|| suggest_unwrapping(expect, actual))
        .or_else(|| match (expect, actual) {
            (_, Type::Ptr(_, ty))
                if (is_simple(expect) || *expect == Type::String)
                    && expect.may_equal(&ty.get_type()) =>
            {
                Some(Help::new(DEREF_HELP, Fix::Expr("*x".to_string())))
            }
            (Type::Bool, _) => suggest_condition(actual, token),
            (Type::Numeric(_) | Type::Float(_), Type::String) => Some(
                format!(
                    "convert the string with `x.parse::<{}>()`, which returns a `Result`",
                    number_name(expect)?
                )
                .into(),
            ),
            (Type::String, _) if is_simple(actual) => {
                Some(with_code("convert the value with `x.to_string()`"))
            }
            (Type::Char, Type::String) => Some(CHAR_HELP.into()),
            (Type::Char, Type::Numeric(_)) => Some(with_code("convert the value with `x as char`")),
            (Type::Vec(_), Type::Ptr(_, ty)) if expect.may_equal(&ty.get_type()) => Some(
                with_code("write `x.clone()` to copy the value that the reference points to"),
            ),
            _ => suggest_cast(expect, actual).or_else(|| suggest_collection(expect, actual)),
        })
}

/// `Option`か`Result`の値を、中の値と比べる場合の、直し方
fn suggest_wrapped(lhs: &Type, rhs: &Type) -> Option<String> {
    let kind = Fallible::from_type(lhs).or_else(|| Fallible::from_type(rhs))?;
    suggest_unwrapping(lhs, rhs).or_else(|| suggest_unwrapping(rhs, lhs))?;
    let (success, _) = kind.variants();
    Some(format!("write `{success}(x)` to compare it with a value"))
}

/// 演算子の左右の値の型が違う場合の、直し方
pub fn suggest_common_type(lhs: &Type, rhs: &Type, is_comparison: bool) -> Option<String> {
    // どちらの値を変えるかは利用者が選ぶので、そのまま適用できるものはない
    let has_string = [lhs, rhs].contains(&&Type::String);
    if has_string && (is_simple(lhs) || is_simple(rhs)) {
        let help = match (is_comparison, [lhs, rhs].contains(&&Type::Char)) {
            (true, true) => CHAR_HELP,
            (true, false) => "convert the other value with `x.to_string()`",
            (false, _) => {
                "convert the other value with `x.to_string()`, or use `format!(\"{a}{b}\")`"
            }
        };
        return Some(help.to_string());
    }
    let of_value = if is_comparison {
        suggest_wrapped(lhs, rhs)
    } else {
        suggest_unwrapping(lhs, rhs)
            .or_else(|| suggest_unwrapping(rhs, lhs))
            .map(|help| help.message)
    };
    of_value.or_else(|| match (lhs, rhs) {
        (Type::Float(_), Type::Numeric(_)) => Some(suggest_cast(lhs, rhs)?.message),
        (Type::Numeric(_), Type::Float(_)) => Some(suggest_cast(rhs, lhs)?.message),
        (Type::Numeric(l), Type::Numeric(r)) => {
            // 値の範囲が広い方の型にそろえる
            let (from, to) = if l.fits_in(*r) { (l, r) } else { (r, l) };
            Some(format!(
                "convert the `{}` value with `x as {}`",
                from.name(),
                to.name()
            ))
        }
        (Type::Float(_), Type::Float(_)) => {
            Some("convert the `f32` value with `x as f64`".to_string())
        }
        _ => None,
    })
}

/// `to_string`で文字列にできることが、型だけで分かるか
fn is_simple(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Numeric(_) | Type::Float(_) | Type::Bool | Type::Char
    )
}

/// `Option`か`Result`が必要な場所に、中の値を書いた場合
fn suggest_wrapping(expect: &Type, actual: &Type) -> Option<Help> {
    let kind = Fallible::from_type(expect)?;
    let args = expect.type_args();
    if Fallible::from_type(actual) == Some(kind) {
        let value = actual.type_args().first()?.get_type();
        let is_boxed = |ty: &Type| matches!(ty, Type::Box(ty) if ty.get_type().may_equal(&value));
        return (args.first()?.with_type(is_boxed))
            .then(|| with_code("write `Box::new(x)` to put the value in a `Box`"));
    }
    let (success, failure) = kind.variants();
    let accepts = |index: usize| {
        let ty = args.get(index).map(|ty| ty.get_type());
        ty.is_some_and(|ty| ty.accepts_erased(actual) || ty.may_equal(actual))
    };
    let value = if *actual == Type::Unit { "()" } else { "x" };
    if accepts(0) {
        Some(with_code(format!(
            "write `{success}({value})` to wrap the value"
        )))
    } else if kind == Fallible::Result && accepts(1) {
        Some(with_code(format!(
            "write `{failure}({value})` to return the error"
        )))
    } else {
        None
    }
}

/// 中の値が必要な場所に、`Option`か`Result`を書いた場合
fn suggest_unwrapping(expect: &Type, actual: &Type) -> Option<Help> {
    let kind = Fallible::from_type(actual)?;
    let value = actual.type_args().first()?.get_type();
    let accepts = expect.accepts_erased(&value) || expect.may_equal(&value);
    if Fallible::from_type(expect).is_some() || !accepts {
        return None;
    }
    let reason = match kind {
        Fallible::Option => "the value may be `None`",
        Fallible::Result => "the value may be an error",
    };
    Some(format!("{reason}, so take it out with `?`, `match`, `if let` or `unwrap_or(..)`").into())
}

/// 条件に、`bool`ではない値を書いた場合
fn suggest_condition(actual: &Type, token: &[Token]) -> Option<Help> {
    let actual = actual.clone().auto_deref();
    match &actual {
        Type::Unit if token.iter().any(|token| token.kind == TokenKind::Assign) => {
            Some("write `==` to compare the values".into())
        }
        Type::Numeric(_) => Some(with_code("compare the value, such as `x != 0`")),
        Type::Float(_) => Some(with_code("compare the value, such as `x != 0.0`")),
        Type::String | Type::Vec(_) => {
            Some(with_code("write what to check, such as `!x.is_empty()`"))
        }
        _ => Some(with_code(match Fallible::from_type(&actual)? {
            Fallible::Option => "write `x.is_some()`, or `if let Some(y) = x` to use the value",
            Fallible::Result => "write `x.is_ok()`, or `if let Ok(y) = x` to use the value",
        })),
    }
}

/// `as`で変換できる場合
fn suggest_cast(expect: &Type, actual: &Type) -> Option<Help> {
    let name = number_name(expect)?;
    let conversion = format!("convert the value with `x as {name}`");
    match (expect, actual) {
        (Type::Float(_), Type::Numeric(Numeric::Integer)) => Some(Help::new(
            format!("write the number with a decimal point, such as `1.0`, or {conversion}"),
            Fix::Expr(format!("x as {name}")),
        )),
        (Type::Numeric(_), Type::Float(_)) => Some(with_code(format!(
            "{conversion}, which discards the fraction"
        ))),
        (Type::Numeric(to), Type::Numeric(from)) if !from.fits_in(*to) => Some(with_code(format!(
            "{conversion}, which discards the part that is out of range"
        ))),
        (Type::Numeric(Numeric::U8), Type::Char) => {
            Some("write `b'a'` to get the value of an ASCII character".into())
        }
        (_, Type::Numeric(_) | Type::Float(_)) | (Type::Numeric(_), Type::Char) => {
            Some(with_code(conversion))
        }
        _ => None,
    }
}

/// `as`の後ろに書く、数値型の名前
fn number_name(ty: &Type) -> Option<&'static str> {
    match ty {
        Type::Numeric(Numeric::Integer) => Some("i32"),
        Type::Numeric(ty) => Some(ty.name()),
        Type::Float(Float::F32) => Some("f32"),
        Type::Float(_) => Some("f64"),
        _ => None,
    }
}

/// 文字列の代わりに、`Vec`が必要な場合
fn suggest_parts(expect: &Type) -> Option<Help> {
    let Type::Vec(item) = expect else {
        return None;
    };
    let help = match item.get_type() {
        Type::Char => "write `x.chars()` to get the characters",
        Type::Numeric(Numeric::U8) => "write `x.to_bytes()` to get the bytes in UTF-8",
        _ => return None,
    };
    Some(with_code(help))
}

/// 同じ値を入れられる、別のコレクションに変換できる場合
fn suggest_collection(expect: &Type, actual: &Type) -> Option<Help> {
    if let Type::Box(content) = expect {
        let help = "write `Box::new(x)` to put the value in a `Box`";
        return (content.get_type().accepts_erased(actual)).then(|| with_code(help));
    }
    let item = match actual {
        Type::Vec(item) | Type::Array(item, _) => Some(item.get_type()),
        Type::String => return suggest_parts(expect),
        _ if actual.slice_item().is_some() => actual.slice_item().map(|item| item.get_type()),
        Type::Class(_, None, path, ..) if is_std(path) && path.last()? == "iter" => None,
        Type::Class(_, None, path, name, ..)
            if is_std(path) && ["Iter", "IntoIter", "Range"].contains(&name.as_str()) =>
        {
            None
        }
        _ => return None,
    };
    match expect {
        Type::Vec(expect) => {
            if item.is_some_and(|item| !expect.get_type().may_equal(&item)) {
                return None;
            }
            Some(with_code(match actual {
                Type::Vec(_) => return None,
                Type::Array(..) => "write `Vec::from(x)` to create a `Vec` from the array",
                _ if actual.slice_item().is_some() => {
                    "write `x.to_vec()` to copy the values into a `Vec`"
                }
                _ => "write `x.collect()` to put the values in a `Vec`",
            }))
        }
        Type::String if item == Some(Type::Char) => {
            Some(with_code(
                "write `x.join(\"\")` to create a string from the characters",
            ))
        }
        Type::String if item == Some(Type::Numeric(Numeric::U8)) => Some(
            "write `string::from_utf8(&x)`, which returns a `Result`, to create a string from the bytes"
                .into(),
        ),
        Type::Class(_, None, path, name, _, args)
            if is_std(path) && COLLECTIONS.contains(&name.as_str()) =>
        {
            let expect = match &args[..] {
                [item] => item.get_type(),
                pair => Type::Tuple(pair.to_vec()),
            };
            if item.is_some_and(|item| !expect.may_equal(&item)) {
                return None;
            }
            Some(with_code(match actual {
                Type::Array(..) => format!("write `{name}::from(x)`"),
                Type::Vec(_) => format!("write `{name}::from_iter(x.into_iter())`"),
                _ if actual.slice_item().is_some() => return None,
                _ => format!("write `{name}::from_iter(x)`"),
            }))
        }
        _ => None,
    }
}
