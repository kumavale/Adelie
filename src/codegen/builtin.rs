//! `println!`などの、組み込みのマクロのコード生成

use crate::codegen::call::{push_il_call_runtime, push_il_unreachable};
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::operator::report_mismatched_operands;
use crate::codegen::variable::push_il_deref;
use crate::codegen::{gen_il, gen_il_read};
use crate::error::{Location, Result, e0000, e0012, e0029};
use crate::program::Program;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::snippet::source_text;
use crate::syntax::ast::{Access, Builtin, Node};
use crate::syntax::token::{Token, TokenKind};

pub fn gen_il_builtin(
    token: &[Token],
    p: &Program,
    kind: Builtin,
    args: Vec<Node>,
) -> Result<RRType> {
    match kind {
        Builtin::Assert => gen_il_builtin_assert(token, p, args),
        Builtin::AssertEq => gen_il_builtin_assert_eq(token, p, args),
        Builtin::Eprint => gen_il_eprint(token, p, args, false),
        Builtin::Eprintln => gen_il_eprint(token, p, args, true),
        Builtin::IncludeBytes => gen_il_include(token, p, args, "embed::bytes"),
        Builtin::IncludeDir => gen_il_include(token, p, args, "embed::dir"),
        Builtin::IncludeStr => gen_il_include(token, p, args, "embed::text"),
        Builtin::Panic => gen_il_builtin_panic(token, p, args),
        Builtin::Print => gen_il_write(p, args, "Write"),
        Builtin::Println => gen_il_write(p, args, "WriteLine"),
        Builtin::ReadLine => gen_il_builtin_read_line(p),
    }
}

/// e.g. `src/main.ad:2:5`
pub fn push_il_location(p: &Program, token: &[Token]) {
    p.push_il(Inst::Ldstr(format!(
        "{}:{}:{}",
        token[0].file.path,
        token[0].line,
        token[0].cur.start + 1
    )));
}

/// assertion failed: {arg}
fn gen_il_builtin_assert(token: &[Token], p: &Program, mut args: Vec<Node>) -> Result<RRType> {
    if args.len() != 1 {
        e0029(p.at(token), 1, false, args.len());
        return Err(());
    }
    let arg = args.pop().unwrap();
    // `assert!(`と`)`の間
    let tokens = match token {
        [_, _, _, tokens @ .., last_arg, _] if last_arg.kind == TokenKind::Comma => tokens,
        [_, _, _, tokens @ .., _] => tokens,
        _ => &[],
    };
    let expr = source_text(tokens);
    let ty = gen_il(arg, p, Access::Value)?;
    if !Type::Bool.accepts(&ty.get_type()) {
        e0012(p.at(token), &Type::Bool, &ty.get_type());
    }
    let label = format!("IL_assert{}", crate::seq!());
    p.push_il(Inst::Brtrue(label.clone()));
    p.push_il(Inst::Ldstr(format!("assertion failed: {expr}")));
    push_il_begin_panic(p, token)?;
    p.push_il_label(&label);
    Ok(RRType::new(Type::Unit))
}

fn gen_il_builtin_assert_eq(token: &[Token], p: &Program, mut args: Vec<Node>) -> Result<RRType> {
    let rhs = args.pop().unwrap();
    let lhs = args.pop().unwrap();
    let lhs_ty = gen_il_read(lhs, p, 0)?.get_type();
    let ty = push_il_deref(p, &lhs_ty);
    let implements = |of_trait| !ty.is_primitive() && p.implements(&ty, of_trait);
    let (has_eq, has_display) = (implements(StdTrait::Eq), implements(StdTrait::Display));
    let push_il_box = |ty: &Type| {
        if !has_eq {
            p.push_il(Inst::Box(ty.to_ilstr()));
        }
    };
    push_il_box(&ty);
    let rhs_ty = gen_il_read(rhs, p, 1)?.get_type();
    push_il_box(&push_il_deref(p, &rhs_ty));
    if lhs_ty.unify(&rhs_ty).is_none() {
        report_mismatched_operands(p.at(token), &lhs_ty, &rhs_ty);
        return Err(());
    }
    push_il_location(p, token);
    match (has_eq, has_display) {
        (false, false) => push_il_call_runtime(p.at(token), p, "assert_equals", &[])?,
        (false, true) => push_il_call_runtime(p.at(token), p, "assert_equals_displayed", &[&ty])?,
        (true, false) => push_il_call_runtime(p.at(token), p, "assert_eq", &[&ty])?,
        (true, true) => push_il_call_runtime(p.at(token), p, "assert_eq_displayed", &[&ty])?,
    }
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
        p.push_il(Inst::Call(concat(&["object[]"])));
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
    // 4つまでは、配列を作らずに渡せる
    let uses_array = count > 4;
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
        let ty = gen_il_displayed(p, arg, if uses_array { 3 } else { i })?;
        push_il_to_string(p, &ty);
        if uses_array {
            p.push_il(Inst::StelemRef);
        }
    }
    p.push_il(Inst::Call(if uses_array {
        concat(&["string[]"])
    } else {
        concat(&vec!["string"; count])
    }));
    Ok(())
}

/// 文字列をつなげる関数
fn concat(params: &[&str]) -> IlMethod {
    IlMethod::new("string", "[System.Runtime]System.String", "Concat", params)
}

/// `Console.Write`と`Convert.ToString`に渡せる型の値。スタックには、先に`stacked`個の値がある
fn gen_il_displayed(p: &Program, arg: Node, stacked: usize) -> Result<Type> {
    let token = arg.token;
    let ty = push_il_deref(p, &gen_il_read(arg, p, stacked)?.get_type());
    if ty != Type::Never
        && !ty.is_primitive()
        && let Err(causes) = p.check_implemented(&ty, &StdTrait::Display.ty())
    {
        e0000(p.at(token), &format!("cannot print a value of type `{ty}`"));
        if let Some(help) = p.suggest_cause(&causes) {
            p.at(token).help(&help);
        }
        return Err(());
    }
    push_il_display(p.at(token), p, ty)
}

fn gen_il_builtin_read_line(p: &Program) -> Result<RRType> {
    p.push_il(Inst::Call(IlMethod::new(
        "string",
        "[System.Console]System.Console",
        "ReadLine",
        &[],
    )));
    Ok(RRType::new(Type::String))
}
