//! `println!`などの、組み込みのマクロのコード生成

use crate::analysis::typing::builtin::{FmtKind, parse_format};
use crate::codegen::call::{push_il_call_runtime, push_il_unreachable};
use crate::codegen::literal::push_il_ldstr;
use crate::codegen::operator::report_mismatched_operands;
use crate::codegen::variable::push_il_deref;
use crate::codegen::{gen_il, gen_il_operand};
use crate::error::{Location, Result, e0000, e0012, e0029};
use crate::program::Program;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Builtin, Node};
use crate::syntax::token::Token;

pub fn gen_il_builtin(
    token: &[Token],
    p: &Program,
    kind: Builtin,
    args: Vec<Node>,
) -> Result<RRType> {
    match kind {
        Builtin::Assert => gen_il_builtin_assert(token, p, args),
        Builtin::AssertEq => gen_il_builtin_assert_eq(token, p, args),
        Builtin::Panic => gen_il_builtin_panic(token, p, args),
        Builtin::Print => gen_il_builtin_print(token, p, args),
        Builtin::Println => gen_il_builtin_println(token, p, args),
        Builtin::ReadLine => gen_il_builtin_read_line(p),
    }
}

/// e.g. `src/main.ad:2:5`
pub fn push_il_location(p: &Program, token: &[Token]) {
    push_il_ldstr(
        p,
        &format!(
            "{}:{}:{}",
            token[0].file.path,
            token[0].line,
            token[0].cur.start + 1
        ),
    );
}

/// assertion failed: {arg}
fn gen_il_builtin_assert(token: &[Token], p: &Program, mut args: Vec<Node>) -> Result<RRType> {
    if args.len() != 1 {
        e0029(p.at(token), 1, args.len());
        return Err(());
    }
    let arg = args.pop().unwrap();
    let stringizing_arg = arg
        .token
        .iter()
        .map(|t| format!("{}", t.kind))
        .collect::<Vec<_>>()
        .join(" ");
    let ty = gen_il(arg, p, Access::Value)?;
    if !Type::Bool.accepts(&ty.get_type()) {
        e0012(p.at(token), &Type::Bool, &ty.get_type());
    }
    let label_seq = crate::seq!();
    p.push_il_text(format!("brtrue IL_assert{label_seq}"));
    push_il_ldstr(p, &format!("assertion failed: {stringizing_arg}"));
    push_il_begin_panic(p, token)?;
    p.push_il_text(format!("IL_assert{label_seq}:"));
    Ok(RRType::new(Type::Unit))
}

fn gen_il_builtin_assert_eq(token: &[Token], p: &Program, mut args: Vec<Node>) -> Result<RRType> {
    let rhs = args.pop().unwrap();
    let lhs = args.pop().unwrap();
    let lhs_ty = gen_il_operand(lhs, p, 0)?.get_type();
    let ty = push_il_deref(p, &lhs_ty);
    let implements = |of_trait| !ty.is_primitive() && p.implements(&ty, of_trait);
    let (has_eq, has_display) = (implements(StdTrait::Eq), implements(StdTrait::Display));
    let push_il_box = |ty: &Type| {
        if !has_eq {
            p.push_il_text(format!("box {}", ty.to_ilstr()));
        }
    };
    push_il_box(&ty);
    let rhs_ty = gen_il_operand(rhs, p, 1)?.get_type();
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

/// panicked at '{msg}', src/main.rs:2:5
fn gen_il_builtin_panic(token: &[Token], p: &Program, args: Vec<Node>) -> Result<RRType> {
    if args.is_empty() {
        push_il_ldstr(p, "explicit panic");
    } else {
        // `System.String::Format`の書式に変換する
        let mut format = String::new();
        let mut values = vec![];
        for piece in parse_format(token, p, args)? {
            match piece {
                FmtKind::Literal(s) => format.push_str(&s.replace('{', "{{").replace('}', "}}")),
                FmtKind::Arg(arg) => {
                    format.push_str(&format!("{{{}}}", values.len()));
                    values.push(arg);
                }
            }
        }
        push_il_ldstr(p, &format);
        p.push_il_text(format!("ldc.i4 {}", values.len()));
        p.push_il_text("newarr object");
        for (i, arg) in values.into_iter().enumerate() {
            p.push_il_text("dup");
            p.push_il_text(format!("ldc.i4 {}", i));
            // 書式、配列、`dup`した配列、添字
            let ty = push_il_deref(p, &gen_il_operand(arg, p, 4)?.get_type());
            // `Display`を実装していない型は、.NETの`ToString`で表示する
            let ty = if !ty.is_primitive() && p.implements(&ty, StdTrait::Display) {
                push_il_display(p.at(token), p, &ty)?
            } else {
                ty
            };
            p.push_il_text(format!("box {}", ty.to_ilstr()));
            p.push_il_text("stelem.ref");
        }
        p.push_il_text("call string [System.Runtime]System.String::Format(string, object[])");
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

/// スタックにある`ty`型の値を、`Display`を使って`string`に変換する。変換した後の型を返す
fn push_il_display(at: Location, p: &Program, ty: &Type) -> Result<Type> {
    push_il_call_runtime(at, p, "to_string", &[ty])?;
    Ok(Type::String)
}

fn gen_il_builtin_print(token: &[Token], p: &Program, args: Vec<Node>) -> Result<RRType> {
    for piece in parse_format(token, p, args)? {
        gen_il_write(p, piece, "Write")?;
    }
    Ok(RRType::new(Type::Unit))
}

fn gen_il_builtin_println(token: &[Token], p: &Program, args: Vec<Node>) -> Result<RRType> {
    let mut pieces = if args.is_empty() {
        vec![]
    } else {
        parse_format(token, p, args)?
    };
    if let Some(last) = pieces.pop() {
        for piece in pieces {
            gen_il_write(p, piece, "Write")?;
        }
        gen_il_write(p, last, "WriteLine")?;
    } else {
        p.push_il_text("call void [System.Console]System.Console::WriteLine()");
    }
    Ok(RRType::new(Type::Unit))
}

/// `method`は`System.Console`の`Write`か`WriteLine`
fn gen_il_write(p: &Program, piece: FmtKind, method: &str) -> Result<()> {
    let ty = match piece {
        FmtKind::Literal(s) => {
            push_il_ldstr(p, &s);
            Type::String
        }
        FmtKind::Arg(arg) => {
            let token = arg.token;
            let ty = push_il_deref(p, &gen_il_operand(arg, p, 0)?.get_type());
            if ty == Type::Never || ty.is_primitive() {
                ty
            } else if let Err(causes) = p.check_implemented(&ty, &StdTrait::Display.ty()) {
                e0000(p.at(token), &format!("cannot print a value of type `{ty}`"));
                if let Some(help) = p.suggest_cause(&causes) {
                    p.at(token).help(&help);
                }
                return Err(());
            } else {
                push_il_display(p.at(token), p, &ty)?
            }
        }
    };
    p.push_il_text(format!(
        "call void [System.Console]System.Console::{method}({})",
        ty.to_ilstr()
    ));
    Ok(())
}

fn gen_il_builtin_read_line(p: &Program) -> Result<RRType> {
    p.push_il_text("call string [System.Console]System.Console::ReadLine()");
    Ok(RRType::new(Type::String))
}
