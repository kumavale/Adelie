//! `println!`などの、組み込みのマクロのコード生成

use crate::codegen::call::{push_il_call_runtime, push_il_unreachable};
use crate::codegen::concat::{MAX_CONCAT, concat_fn, push_il_concat};
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::operator::{box_content, report_mismatched_operands};
use crate::codegen::reference::{common_slice, push_il_compared, push_il_deref};
use crate::codegen::{gen_il, gen_il_read};
use crate::error::{
    ArgCount, Code, Location, Result, mismatched_types, report_error, wrong_arg_count,
};
use crate::program::Program;
use crate::program::traits::StdTrait;
use crate::program::types::{Numeric, RRType, Type};
use crate::snippet::{macro_args, position, source_text};
use crate::syntax::ast::{Access, Align, Builtin, Count, FormatKind, FormatSpec, Node};
use crate::syntax::token::Token;

pub fn gen_il_builtin(
    token: &[Token],
    p: &Program,
    kind: Builtin,
    args: Vec<Node>,
) -> Result<RRType> {
    match kind {
        Builtin::Assert => gen_il_builtin_assert(token, p, args),
        Builtin::AssertEq => gen_il_builtin_assert_eq(token, p, args, true),
        Builtin::AssertNe => gen_il_builtin_assert_eq(token, p, args, false),
        Builtin::Dbg | Builtin::Matches => unreachable!(),
        Builtin::Eprint => gen_il_eprint(token, p, args, false),
        Builtin::Eprintln => gen_il_eprint(token, p, args, true),
        Builtin::Format => {
            gen_il_text(p, args)?;
            Ok(RRType::new(Type::String))
        }
        Builtin::Formatted(spec) => gen_il_formatted(p, &spec, args),
        Builtin::IncludeBytes => gen_il_include(token, p, args, "embed::bytes"),
        Builtin::IncludeDir => gen_il_include(token, p, args, "embed::dir"),
        Builtin::IncludeStr => gen_il_include(token, p, args, "embed::text"),
        Builtin::Panic => gen_il_builtin_panic(token, p, args),
        Builtin::Print => gen_il_write(p, args, "Write"),
        Builtin::Println => gen_il_write(p, args, "WriteLine"),
        Builtin::ReadLine => gen_il_builtin_read_line(token, p),
    }
}

/// e.g. `src/main.ad:2:5`
pub fn push_il_location(p: &Program, token: &[Token]) {
    p.push_il(Inst::Ldstr(position(token)));
}

/// assertion failed: {arg}
fn gen_il_builtin_assert(token: &[Token], p: &Program, mut args: Vec<Node>) -> Result<RRType> {
    if args.len() != 1 {
        wrong_arg_count(p.at(token), ArgCount::Exactly(1), args.len());
        return Err(());
    }
    let arg = args.pop().unwrap();
    let expr = source_text(macro_args(token));
    let ty = gen_il(arg, p, Access::Value)?;
    if !Type::Bool.accepts(&ty.get_type()) {
        mismatched_types(p.at(token), &Type::Bool, &ty.get_type());
    }
    let label = format!("IL_assert{}", crate::seq!());
    p.push_il(Inst::Brtrue(label.clone()));
    p.push_il(Inst::Ldstr(format!("assertion failed: {expr}")));
    push_il_begin_panic(p, token)?;
    p.push_il_label(&label);
    Ok(RRType::new(Type::Unit))
}

/// `assert_eq!`と`assert_ne!`。`is_eq`は、等しい場合に成功するか
fn gen_il_builtin_assert_eq(
    token: &[Token],
    p: &Program,
    mut args: Vec<Node>,
    is_eq: bool,
) -> Result<RRType> {
    let rhs = args.pop().unwrap();
    let lhs = args.pop().unwrap();
    let slice = common_slice(p, &lhs, &rhs);
    let lhs_ty = gen_il_read(lhs, p, 0)?.get_type();
    let ty = push_il_compared(p, &lhs_ty, slice.as_ref());
    let has_eq = !ty.is_primitive() && p.implements(&ty, StdTrait::Eq);
    let push_il_box = |ty: &Type| {
        if !has_eq {
            p.push_il(Inst::Box(ty.to_ilstr()));
        }
    };
    push_il_box(&ty);
    let rhs_ty = gen_il_read(rhs, p, 1)?.get_type();
    let rty = push_il_compared(p, &rhs_ty, slice.as_ref());
    push_il_box(&rty);
    if lhs_ty.unify(&rhs_ty).is_none() || ty.unify(&rty).is_none() {
        report_mismatched_operands(p.at(token), &lhs_ty, &rhs_ty, true);
        return Err(());
    }
    p.push_il(Inst::LdcI4(is_eq.into()));
    push_il_location(p, token);
    let has_debug = p.implements(&ty, StdTrait::Debug);
    let (name, type_args) = match (has_eq, has_debug) {
        (false, false) => ("assert::objects", vec![]),
        (false, true) => ("assert::objects_with_debug", vec![&ty]),
        (true, false) => ("assert::values", vec![&ty]),
        (true, true) => ("assert::values_with_debug", vec![&ty]),
    };
    push_il_call_runtime(p.at(token), p, name, &type_args)?;
    Ok(RRType::new(Type::Unit))
}

/// 引数は、リソースの中の位置。短い`include_str!`の場合は、文字列リテラルになる。
/// `name`は、リソースから取り出す関数
fn gen_il_include(token: &[Token], p: &Program, args: Vec<Node>, name: &str) -> Result<RRType> {
    for arg in args {
        let ty = gen_il(arg, p, Access::Value)?;
        if ty.get_type() == Type::String {
            return Ok(ty);
        }
    }
    push_il_call_runtime(p.at(token), p, name, &[])?;
    Ok(p.runtime_callee(name, vec![]).result_type())
}

/// panicked at '{msg}', src/main.rs:2:5
fn gen_il_builtin_panic(token: &[Token], p: &Program, args: Vec<Node>) -> Result<RRType> {
    if args.is_empty() {
        p.push_il(Inst::Ldstr("explicit panic".to_string()));
    } else {
        p.push_il(Inst::LdcI4(args.len() as i32));
        p.push_il(Inst::Newarr("object".to_string()));
        for (i, arg) in args.into_iter().enumerate() {
            p.push_il(Inst::Dup);
            p.push_il(Inst::LdcI4(i as i32));
            // 配列、`dup`した配列、添字
            let ty = push_il_deref(p, &gen_il_read(arg, p, 3)?.get_type());
            // `Display`を実装していない型は、.NETの`ToString`で表示する
            let ty = if ty.is_primitive() || p.implements(&ty, StdTrait::Display) {
                push_il_display(p.at(token), p, ty)?
            } else {
                ty
            };
            p.push_il(Inst::Box(ty.to_ilstr()));
            p.push_il(Inst::StelemRef);
        }
        p.push_il(Inst::Call(concat_fn(&["object[]"])));
    }
    push_il_begin_panic(p, token)?;
    Ok(RRType::new(Type::Never))
}

/// スタックにあるメッセージを表示して、プログラムを終了する
fn push_il_begin_panic(p: &Program, token: &[Token]) -> Result<()> {
    push_il_location(p, token);
    push_il_call_runtime(p.at(token), p, "begin_panic", &[])?;
    push_il_unreachable(p);
    Ok(())
}

/// スタックにある`ty`型の値を、`Console.Write`と`Convert.ToString`に渡せる型に変換する。変換した後の型を返す
fn push_il_display(at: Location, p: &Program, ty: Type) -> Result<Type> {
    match ty {
        // 地域の設定によって結果が変わらないように、設定を使わない`CultureInfo`を渡す
        Type::Numeric(_) | Type::Float(_) => {
            let culture = "[System.Runtime]System.Globalization.CultureInfo";
            p.push_il(Inst::Call(IlMethod::new(
                &format!("class {culture}"),
                culture,
                "get_InvariantCulture",
                &[],
            )));
            p.push_il(Inst::Call(IlMethod::new(
                "string",
                "[System.Runtime]System.Convert",
                "ToString",
                &[
                    &ty.to_ilstr(),
                    "class [System.Runtime]System.IFormatProvider",
                ],
            )));
        }
        _ if ty.is_primitive() || ty == Type::Never => return Ok(ty),
        _ => push_il_call_runtime(at, p, "to_string", &[&ty])?,
    }
    Ok(Type::String)
}

/// `method`は、`System.Console`の`Write`か`WriteLine`。
/// 書き込む回数が多いほど遅くなるので、表示する値が2つ以上ある場合は、1つの文字列にまとめる
fn gen_il_write(p: &Program, mut args: Vec<Node>, method: &str) -> Result<RRType> {
    let ty = match args.len() {
        0 => None,
        1 => Some(gen_il_displayed(p, args.remove(0), 0)?),
        _ => {
            gen_il_concat(p, args)?;
            Some(Type::String)
        }
    };
    p.push_il(Inst::Call(IlMethod {
        params: ty.map(|ty| ty.to_ilstr()).into_iter().collect(),
        ..IlMethod::new("void", "[System.Console]System.Console", method, &[])
    }));
    Ok(RRType::new(Type::Unit))
}

/// 標準エラー出力に書く
fn gen_il_eprint(
    token: &[Token],
    p: &Program,
    args: Vec<Node>,
    has_newline: bool,
) -> Result<RRType> {
    gen_il_text(p, args)?;
    p.push_il(Inst::LdcI4(has_newline as i32));
    push_il_call_runtime(p.at(token), p, "eprint", &[])?;
    Ok(RRType::new(Type::Unit))
}

/// 表示する値をつなげた、1つの文字列
fn gen_il_text(p: &Program, mut args: Vec<Node>) -> Result<()> {
    match args.len() {
        0 => p.push_il(Inst::Ldstr(String::new())),
        1 => {
            let ty = gen_il_displayed(p, args.remove(0), 0)?;
            push_il_to_string(p, &ty);
        }
        _ => gen_il_concat(p, args)?,
    }
    Ok(())
}

/// スタックにある、`gen_il_displayed`の値を、文字列に変換する
fn push_il_to_string(p: &Program, ty: &Type) {
    if !matches!(ty, Type::String | Type::Never) {
        p.push_il(Inst::Call(IlMethod::new(
            "string",
            "[System.Runtime]System.Convert",
            "ToString",
            &[&ty.to_ilstr()],
        )));
    }
}

/// 2つ以上の値を、1つの文字列にまとめる
fn gen_il_concat(p: &Program, args: Vec<Node>) -> Result<()> {
    let count = args.len();
    // 2回までに分けて連結する方が、配列を作るより速い
    let uses_array = count > MAX_CONCAT * 2 - 1;
    // スタックにある、まだ連結していない文字列の数
    let mut strings = 0;
    if uses_array {
        p.push_il(Inst::LdcI4(count as i32));
        p.push_il(Inst::Newarr("string".to_string()));
    }
    for (i, arg) in args.into_iter().enumerate() {
        if uses_array {
            p.push_il(Inst::Dup);
            p.push_il(Inst::LdcI4(i as i32));
        }
        // 配列、`dup`した配列、添字か、前にある文字列
        let ty = gen_il_displayed(p, arg, if uses_array { 3 } else { strings })?;
        push_il_to_string(p, &ty);
        if uses_array {
            p.push_il(Inst::StelemRef);
            continue;
        }
        strings += 1;
        if strings == MAX_CONCAT && i + 1 < count {
            push_il_concat(p, strings);
            strings = 1;
        }
    }
    if uses_array {
        p.push_il(Inst::Call(concat_fn(&["string[]"])));
    } else {
        push_il_concat(p, strings);
    }
    Ok(())
}

/// `Console.Write`と`Convert.ToString`に渡せる型の値。スタックには、先に`stacked`個の値がある
fn gen_il_displayed(p: &Program, arg: Node, stacked: usize) -> Result<Type> {
    let token = arg.token;
    let ty = push_il_deref(p, &gen_il_read(arg, p, stacked)?.get_type());
    check_displayed(p, token, &ty)?;
    push_il_display(p.at(token), p, ty)
}

/// `ty`型の値を表示できるか
fn check_displayed(p: &Program, token: &[Token], ty: &Type) -> Result<()> {
    if *ty != Type::Never
        && !ty.is_primitive()
        && let Err(causes) = p.check_implemented(ty, &StdTrait::Display.ty())
    {
        report_error(
            p.at(token),
            Code::TraitNotImplemented,
            &format!("cannot print a value of type `{ty}`"),
        );
        if p.implements(ty, StdTrait::Debug) {
            p.at(token).help(
                "write `{:?}` to show the contents of the value, such as `println!(\"{:?}\", x)`",
            );
        } else if let Some(help) = p.suggest_cause(&causes) {
            p.at(token).suggest(help);
        }
        return Err(());
    }
    Ok(())
}

/// `{:>8.2}`などで表示する、1つの文字列
fn gen_il_formatted(p: &Program, spec: &FormatSpec, args: Vec<Node>) -> Result<RRType> {
    let mut args = args.into_iter();
    let value = args.next().unwrap();
    let token = value.token;
    let at = p.at(token);
    let mut ty = push_il_deref(p, &gen_il_read(value, p, 0)?.get_type());
    // 数値かどうかで書式が変わるので、`Box`の中の値を使う
    while let Type::Box(content) = &ty {
        p.push_il(Inst::Ldfld(box_content(&ty)));
        ty = content.get_type();
    }
    if ty == Type::Never {
        return Ok(RRType::new(ty));
    }
    check_spec(at, spec, &ty)?;

    let uses_default_align = spec.align.is_none() && spec.width != Count::None;
    let is_display = spec.kind == FormatKind::Display;
    if uses_default_align && is_display && matches!(ty, Type::Param(_)) {
        // 数値かどうかは、実行するまで分からない
        check_displayed(p, token, &ty)?;
        push_il_count(p, spec.width, &mut args, 1)?;
        p.push_il(Inst::LdcI4(spec.fill.into()));
        push_il_call_runtime(at, p, "fmt::pad_value", &[&ty])?;
        return Ok(RRType::new(Type::String));
    }
    let radix = match spec.kind {
        FormatKind::Display | FormatKind::Debug => None,
        FormatKind::Binary => Some((2, "0b")),
        FormatKind::Octal => Some((8, "0o")),
        FormatKind::LowerHex | FormatKind::UpperHex => Some((16, "0x")),
    };
    if let Some((base, _)) = radix {
        if let Type::Numeric(ty) = &ty {
            p.push_il_insts(ty.zero_extend_insts());
        }
        p.push_il(Inst::LdcI4(base));
        let is_upper = spec.kind == FormatKind::UpperHex;
        p.push_il(Inst::LdcI4(is_upper.into()));
        push_il_call_runtime(at, p, "fmt::radix", &[])?;
    } else if spec.kind == FormatKind::Debug {
        if let Err(causes) = p.check_implemented(&ty, &StdTrait::Debug.ty()) {
            let message = format!("cannot show the contents of a value of type `{ty}`");
            report_error(at, Code::TraitNotImplemented, &message);
            if let Some(help) = p.suggest_cause(&causes) {
                at.suggest(help);
            }
            return Err(());
        }
        p.push_il(Inst::LdcI4(spec.is_alternate.into()));
        match spec.precision {
            Count::None => p.push_il(Inst::LdcI4(-1)),
            // 値と`is_alternate`が、先に積んである
            precision => push_il_count(p, precision, &mut args, 2)?,
        }
        push_il_call_runtime(at, p, "fmt::debug", &[&ty])?;
    } else if spec.precision != Count::None {
        let is_float = matches!(ty, Type::Float(_));
        if is_float {
            p.push_il(Inst::ConvR8);
        }
        push_il_count(p, spec.precision, &mut args, 1)?;
        let name = if is_float { "fixed" } else { "truncate" };
        push_il_call_runtime(at, p, &format!("fmt::{name}"), &[])?;
    } else {
        check_displayed(p, token, &ty)?;
        let ty = push_il_display(at, p, ty.clone())?;
        push_il_to_string(p, &ty);
    }

    let prefix = radix
        .filter(|_| spec.is_alternate)
        .map(|(_, prefix)| prefix);
    let is_signed = spec.has_plus || spec.has_zeros || prefix.is_some();
    if !is_signed && spec.width == Count::None {
        return Ok(RRType::new(Type::String));
    }
    push_il_count(p, spec.width, &mut args, 1)?;
    p.push_il(Inst::LdcI4(spec.fill.into()));
    let default_align = match ty {
        Type::Numeric(_) | Type::Float(_) => Align::Right,
        _ => Align::Left,
    };
    p.push_il(Inst::LdcI4(spec.align.unwrap_or(default_align) as i32));
    if is_signed {
        p.push_il(Inst::Ldstr(prefix.unwrap_or_default().to_string()));
        p.push_il(Inst::LdcI4(spec.has_plus.into()));
        p.push_il(Inst::LdcI4(spec.has_zeros.into()));
        push_il_call_runtime(at, p, "fmt::pad_number", &[])?;
    } else {
        push_il_call_runtime(at, p, "fmt::pad", &[])?;
    }
    Ok(RRType::new(Type::String))
}

/// `spec`を、`ty`型の値に使えるか
fn check_spec(at: Location, spec: &FormatSpec, ty: &Type) -> Result<()> {
    let is_integer = matches!(ty, Type::Numeric(_));
    let is_float = matches!(ty, Type::Float(_));
    let kind = match spec.kind {
        FormatKind::Debug => return Ok(()),
        FormatKind::Display => None,
        FormatKind::Binary => Some("b"),
        FormatKind::Octal => Some("o"),
        FormatKind::LowerHex => Some("x"),
        FormatKind::UpperHex => Some("X"),
    };
    let (name, expect) = if let Some(kind) = kind.filter(|_| !is_integer) {
        (kind, "an integer")
    } else if spec.has_plus && !is_integer && !is_float {
        ("+", "a number")
    } else if spec.has_zeros && !is_integer && !is_float {
        ("0", "a number")
    } else if spec.precision != Count::None && !is_float && *ty != Type::String {
        (".", "a floating-point number or a string")
    } else {
        return Ok(());
    };
    report_error(
        at,
        Code::InvalidMacroArgs,
        &format!("the format specifier `{name}` requires {expect}, but this value is `{ty}`"),
    );
    if name == "." && is_integer {
        at.help("convert it with `as f64` to show the digits after the decimal point");
    }
    Err(())
}

/// `{:>8.2}`の幅か桁数を積む。書いていない場合は`0`になる。スタックには、先に`stacked`個の値がある
fn push_il_count<'a>(
    p: &Program,
    count: Count,
    args: &mut impl Iterator<Item = Node<'a>>,
    stacked: usize,
) -> Result<()> {
    match count {
        Count::None => p.push_il(Inst::LdcI4(0)),
        Count::Literal(count) => p.push_il(Inst::LdcI4(count)),
        Count::Argument => {
            let arg = args.next().unwrap();
            let token = arg.token;
            let ty = push_il_deref(p, &gen_il_read(arg, p, stacked)?.get_type());
            let expect = Type::Numeric(Numeric::I32);
            if !expect.accepts(&ty) {
                mismatched_types(p.at(token), &expect, &ty);
                return Err(());
            }
            push_il_location(p, token);
            push_il_call_runtime(p.at(token), p, "fmt::count", &[])?;
        }
    }
    Ok(())
}

fn gen_il_builtin_read_line(token: &[Token], p: &Program) -> Result<RRType> {
    push_il_call_runtime(p.at(token), p, "read_line", &[])?;
    Ok(p.runtime_callee("read_line", vec![]).rettype)
}
