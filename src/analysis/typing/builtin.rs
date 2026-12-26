//! `println!`などの、組み込みのマクロの型検査

use crate::analysis::typing::infer::{type_inference, type_inference_both};
use crate::analysis::typing::typing;
use crate::error::{Result, e0000, e0029};
use crate::program::Program;
use crate::program::object::SymbolTable;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Access, Builtin, Node, NodeKind};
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
        Builtin::AssertEq => typing_builtin_assert_eq(token, st, p, args),
        Builtin::Panic => typing_builtin_panic(token, st, p, args),
        Builtin::Print => typing_builtin_print(token, st, p, args),
        Builtin::Println => typing_builtin_println(token, st, p, args),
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
        e0029(p.at(token), 1, args.len());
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
        e0029(p.at(token), 2, args.len());
        return Err(());
    }
    let rhs = args.pop().unwrap();
    let lhs = args.pop().unwrap();
    let lty = typing(lhs, st, p, Access::Value)?;
    let rty = typing(rhs, st, p, Access::Value)?;
    type_inference_both(p, &lty, &rty);
    Ok(RRType::new(Type::Unit))
}

fn typing_builtin_panic(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    args: Vec<Node>,
) -> Result<RRType> {
    if args.is_empty() {
        return Ok(RRType::new(Type::Never));
    }
    typing_format(token, st, p, args)?;
    Ok(RRType::new(Type::Never))
}

fn typing_builtin_print(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    args: Vec<Node>,
) -> Result<RRType> {
    if args.is_empty() {
        let message = "requires at least a format string argument";
        e0000(p.at(token), message);
        return Err(());
    }
    typing_format(token, st, p, args)
}

fn typing_builtin_println(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    args: Vec<Node>,
) -> Result<RRType> {
    if args.is_empty() {
        return Ok(RRType::new(Type::Unit));
    }
    typing_format(token, st, p, args)
}

fn typing_builtin_read_line(token: &[Token], p: &Program, args: Vec<Node>) -> Result<RRType> {
    if !args.is_empty() {
        e0000(p.at(token), "read_line! takes no arguments");
    }
    Ok(RRType::new(Type::String))
}

fn typing_format(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    args: Vec<Node>,
) -> Result<RRType> {
    for piece in parse_format(token, p, args)? {
        if let FmtKind::Arg(arg) = piece {
            typing(arg, st, p, Access::Value)?;
        }
    }
    Ok(RRType::new(Type::Unit))
}

pub enum FmtKind<'a> {
    Literal(String),
    Arg(Node<'a>),
}

/// 書式文字列を分解して、`{}`を引数に置き換える。
/// 引数が1つだけの場合は、書式文字列でなくてもよい。
///
/// e.g.
/// - `"1+1={}", 2` => `[Literal("1+1="), Arg(2)]`
/// - `"{{}}"`      => `[Literal("{}")]`
/// - `"{{{}}}", 1` => `[Literal("{"), Arg(1), Literal("}")]`
/// - `1`           => `[Arg(1)]`
pub fn parse_format<'n>(
    token: &[Token],
    p: &Program,
    args: Vec<Node<'n>>,
) -> Result<Vec<FmtKind<'n>>> {
    // TODO: `{.*}`
    fn push_char(pieces: &mut Vec<FmtKind>, c: char) {
        if let Some(FmtKind::Literal(s)) = pieces.last_mut() {
            s.push(c);
        } else {
            pieces.push(FmtKind::Literal(c.to_string()));
        }
    }
    let argc = args.len();
    let mut args = args.into_iter();
    let format = args.next().unwrap();
    let error = |message: &str| {
        e0000(p.at(format.token), message);
        Err(())
    };
    let NodeKind::String { str, .. } = &format.kind else {
        if argc != 1 {
            return error("format argument must be a string literal");
        }
        return Ok(vec![FmtKind::Arg(format)]);
    };

    let mut pieces = vec![];
    let mut placeholder_count = 0;
    let mut chars = str.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            '{' if chars.next_if_eq(&'{').is_some() => push_char(&mut pieces, '{'),
            '}' if chars.next_if_eq(&'}').is_some() => push_char(&mut pieces, '}'),
            '{' if chars.next_if_eq(&'}').is_some() => {
                placeholder_count += 1;
                pieces.extend(args.next().map(FmtKind::Arg));
            }
            // TODO: Formatting Parameters
            '{' => return error("unimplemented formatting parameters"),
            '}' => return error("invalid format string: unmatched `}` found"),
            _ => push_char(&mut pieces, c),
        }
    }
    if placeholder_count != argc - 1 {
        let message = format!(
            "invalid format: {} placeholder[s] but {} argument[s] were supplied",
            placeholder_count,
            argc - 1
        );
        e0000(p.at(token), &message);
        return Err(());
    }
    Ok(pieces)
}
