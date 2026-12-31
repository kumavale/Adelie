//! `println!`などの、組み込みのマクロの型検査

use crate::analysis::typing::infer::{type_inference, type_inference_both};
use crate::analysis::typing::typing;
use crate::error::{ArgCount, Code, Result, report_error, wrong_arg_count};
use crate::program::Program;
use crate::program::object::SymbolTable;
use crate::program::types::{Numeric, RRType, Type};
use crate::syntax::ast::{Access, Builtin, Node};
use crate::syntax::token::Token;
use std::cell::RefCell;

pub fn typing_builtin(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    kind: Builtin,
    args: Vec<Node>,
) -> Result<RRType> {
    match kind {
        Builtin::Assert => typing_builtin_assert(token, st, p, args),
        Builtin::AssertEq | Builtin::AssertNe => typing_builtin_assert_eq(token, st, p, args),
        Builtin::Dbg | Builtin::Matches => unreachable!(),
        Builtin::Format => {
            typing_printed_values(st, p, args)?;
            Ok(RRType::new(Type::String))
        }
        Builtin::Formatted(_) => typing_formatted(st, p, args),
        Builtin::IncludeBytes => Ok(p.runtime_callee("embed::bytes", vec![]).result_type()),
        Builtin::IncludeDir => Ok(p.runtime_callee("embed::dir", vec![]).result_type()),
        Builtin::IncludeStr => Ok(RRType::new(Type::String)),
        Builtin::Panic => {
            typing_printed_values(st, p, args)?;
            Ok(RRType::new(Type::Never))
        }
        Builtin::Print | Builtin::Println | Builtin::Eprint | Builtin::Eprintln => {
            typing_printed_values(st, p, args)?;
            Ok(RRType::new(Type::Unit))
        }
        Builtin::ReadLine => typing_builtin_read_line(token, p, args),
    }
}

fn typing_builtin_assert(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    mut args: Vec<Node>,
) -> Result<RRType> {
    if args.len() != 1 {
        wrong_arg_count(p.at(token), ArgCount::Exactly(1), args.len());
        return Err(());
    }
    let arg = args.pop().unwrap();
    let ty = typing(arg, st, p, Access::Value)?;
    type_inference(p, &RRType::new(Type::Bool), &ty);
    Ok(RRType::new(Type::Unit))
}

fn typing_builtin_assert_eq(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    mut args: Vec<Node>,
) -> Result<RRType> {
    if args.len() != 2 {
        wrong_arg_count(p.at(token), ArgCount::Exactly(2), args.len());
        return Err(());
    }
    let rhs = args.pop().unwrap();
    let lhs = args.pop().unwrap();
    let lty = typing(lhs, st, p, Access::Value)?;
    let rty = typing(rhs, st, p, Access::Value)?;
    type_inference_both(p, &lty, &rty);
    Ok(RRType::new(Type::Unit))
}

/// 表示する値。書式文字列は、構文解析で置き換えている
fn typing_printed_values(st: &RefCell<SymbolTable>, p: &Program, args: Vec<Node>) -> Result<()> {
    for arg in args {
        typing(arg, st, p, Access::Value)?;
    }
    Ok(())
}

/// `{:>8.2}`などで表示する値と、桁数と幅
fn typing_formatted(st: &RefCell<SymbolTable>, p: &Program, args: Vec<Node>) -> Result<RRType> {
    for (i, arg) in args.into_iter().enumerate() {
        let ty = typing(arg, st, p, Access::Value)?;
        if i > 0 && !matches!(ty.get_type(), Type::Ptr(..)) {
            type_inference(p, &RRType::new(Type::Numeric(Numeric::I32)), &ty);
        }
    }
    Ok(RRType::new(Type::String))
}

fn typing_builtin_read_line(token: &[Token], p: &Program, args: Vec<Node>) -> Result<RRType> {
    if !args.is_empty() {
        report_error(
            p.at(token),
            Code::InvalidMacroArgs,
            "`read_line!` takes no arguments",
        );
        return Err(());
    }
    Ok(p.runtime_callee("read_line", vec![]).rettype)
}
