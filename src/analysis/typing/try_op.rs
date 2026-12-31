//! `Option`と`Result`の値を取り出す演算子`?`の型検査

use crate::analysis::typing::infer::decide_conversion;
use crate::analysis::typing::{declare_temporary, typing};
use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::callee::{CalleeCell, Conversion};
use crate::program::object::SymbolTable;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use crate::syntax::ast::{Access, Node};
use crate::syntax::token::Token;
use std::cell::{Cell, RefCell};
use std::rc::Rc;

/// `?`を使える型
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Fallible {
    Option,
    Result,
}

impl Fallible {
    /// 標準ライブラリの`Option`か`Result`か
    pub fn from_type(ty: &Type) -> Option<Self> {
        let Type::Class(_, None, path, name, ..) = ty else {
            return None;
        };
        match name.as_str() {
            "Option" if is_std(path) => Some(Fallible::Option),
            "Result" if is_std(path) => Some(Fallible::Result),
            _ => None,
        }
    }

    /// 値を取り出せる場合と、関数から戻る場合の、`enum`の値の名前
    pub fn variants(self) -> (&'static str, &'static str) {
        match self {
            Fallible::Option => ("Some", "None"),
            Fallible::Result => ("Ok", "Err"),
        }
    }
}

pub fn is_result(ty: &Type) -> bool {
    Fallible::from_type(ty) == Some(Fallible::Result)
}

/// `expr?`を書いた場所`token`のうち、`?`の部分
pub fn question(token: &[Token]) -> &[Token] {
    &token[token.len() - 1..]
}

/// `matched_ty`を、`expr`の型にする
pub fn typing_try(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Node,
    matched_ty: &RRType,
    func_retty: &RRType,
    conversion: &CalleeCell,
) -> Result<RRType> {
    let ty = typing(expr, st, p, Access::Value)?;
    matched_ty.set_same(&ty);
    declare_temporary(st, p.next_temporary(), &ty);
    let ty = ty.get_type();
    if ty == Type::Never {
        return Ok(RRType::new(ty));
    }
    let at = || p.at(question(token));
    let Some(kind) = Fallible::from_type(&ty) else {
        if ty == Type::Unknown {
            report_error(
                at(),
                Code::UnknownType,
                "type annotations needed for the value before `?`",
            );
            return Err(());
        }
        report_error(
            at(),
            Code::InvalidQuestionMark,
            &format!(
                "the `?` operator can be used only for `Option` and `Result` of the standard library, but this is `{ty}`"
            ),
        );
        if matches!(ty, Type::Ptr(..)) && Fallible::from_type(&ty.auto_deref()).is_some() {
            at().help("use the value instead of the reference to it: `(*x)?`");
        }
        return Err(());
    };
    let args = ty.type_args();
    // `|x| { x?; Ok(1) }`の結果を`x`に含めると、自分自身を含む型になる
    if args[1..].iter().any(|arg| arg.contains(func_retty)) {
        report_error(
            at(),
            Code::UnknownType,
            "type annotations needed for the error of this value",
        );
        at().help("write the type of the parameter, such as `|x: Result<i32, string>|`");
        return Err(());
    }
    if func_retty.get_type() == Type::Unknown {
        // クロージャの戻り値の型は、`?`で戻る時の値からも推論する
        let Type::Class(class_kind, dll, path, name, base, _) = &ty else {
            unreachable!()
        };
        let args = [&[RRType::new(Type::Unknown)], &args[1..]].concat();
        func_retty.set_type(Type::Class(
            class_kind.clone(),
            dll.clone(),
            path.clone(),
            name.clone(),
            base.clone(),
            args,
        ));
    }
    let rettype = func_retty.get_type();
    match (kind, Fallible::from_type(&rettype)) {
        (Fallible::Option, Some(Fallible::Option)) => (),
        (Fallible::Result, Some(Fallible::Result)) => {
            let conversion = Conversion {
                from: args[1].clone(),
                to: rettype.type_args()[1].clone(),
                is_decided: Cell::new(false),
                callee: Rc::clone(conversion),
            };
            decide_conversion(p, &conversion);
            p.conversions.borrow_mut().push(Rc::new(conversion));
        }
        (_, other) => {
            let returned = if rettype == Type::Unit {
                "nothing".to_string()
            } else {
                format!("`{rettype}`")
            };
            report_error(
                at(),
                Code::InvalidQuestionMark,
                &format!(
                    "the `?` operator on `{kind:?}` cannot be used in a function that returns {returned}"
                ),
            );
            at().help(match (kind, other) {
                (Fallible::Option, Some(_)) => "convert the value with `.ok_or(error)?`, which returns the error if it is `None`",
                (Fallible::Result, Some(_)) => "convert the value with `.ok()?`, which discards the error",
                (Fallible::Option, None) => "`?` returns `None` from the function, so the function must return `Option`",
                (Fallible::Result, None) => "`?` returns the error from the function, so the function must return `Result`",
            });
            return Err(());
        }
    }
    Ok(args[0].clone())
}
