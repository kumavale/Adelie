//! クロージャとデリゲート

use crate::analysis::typing::call::describe_params;
use crate::analysis::typing::infer::{infer_rettype, type_inference, type_inference_both};
use crate::analysis::typing::typing_into;
use crate::error::{Code, Failure, Result, mismatched_types, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::function::{Closure, Function};
use crate::program::member::Callable;
use crate::program::types::{FnKind, RRType, RefKind, Type};
use crate::syntax::token::Token;
use std::rc::Rc;

/// クロージャか関数を、`delegate`型の場所に入れる
pub(super) fn infer_delegate(
    p: &Program,
    delegate: &RRType,
    callable: &RRType,
    params: &[RRType],
    rettype: &RRType,
) {
    // `f = f(f)`のように、自分自身を含む型は作れない
    if delegate.contains(callable) {
        return;
    }
    let ty = delegate.get_type();
    match delegate_signature(p, &ty) {
        Ok(expect) if takes_same(&expect.params, params) => {
            expect
                .params
                .iter()
                .zip(params)
                .for_each(|(expect, param)| type_inference_both(p, expect, param));
            // 型が合わない場合は、`gen_il`でエラーにする
            infer_rettype(p, &expect.rettype, rettype);
        }
        // `System.Object`のように、デリゲートの継承元の型の場所。
        // 他の型の場合は、使った場所で`gen_il`がエラーにする
        Err(None)
            if !params.iter().any(|param| param.is_type(&Type::Unknown))
                || p.conversion(
                    &Type::Fn(FnKind::Send, params.to_vec(), rettype.clone()),
                    &ty,
                )
                .is_some() =>
        {
            // エラーは報告しているので、クロージャの外側の型検査を続ける
            _ = infer_default_delegate(p, callable, FnKind::Local);
            return;
        }
        result => {
            let Callable {
                token, is_function, ..
            } = find_callable(p, callable);
            let kind = if is_function { "function" } else { "closure" };
            let failure = match result {
                Ok(expect) => Failure::new(
                    if expect.params.len() == params.len() {
                        Code::MismatchedTypes
                    } else {
                        Code::WrongArgCount
                    },
                    format!(
                        "a {kind} for `{ty}` must take {}",
                        describe_params(&expect.params)
                    ),
                ),
                Err(None) => {
                    let message = format!("expected `{ty}`, found a {kind}");
                    Failure::new(Code::MismatchedTypes, message)
                }
                Err(Some(failure)) => failure,
            };
            failure.report(p.at(&token));
            p.has_invalid_closure.set(true);
        }
    }
    callable.set_same(delegate);
    infer_closures(p);
}

fn find_callable(p: &Program, ty: &RRType) -> Callable {
    p.callables
        .borrow()
        .iter()
        .find(|callable| callable.ty.is_same(ty))
        .unwrap()
        .clone()
}

/// 仮引数の型が決まったクロージャの、本体の型検査をする
pub(super) fn infer_closures(p: &Program) {
    let next = || {
        let mut pending = p.pending_closures.borrow_mut();
        let is_ready = |closure: &Rc<Closure>| {
            closure
                .func
                .params()
                .iter()
                .all(|param| param.borrow().ty.get_type() != Type::Unknown)
        };
        let i = pending.iter().position(is_ready)?;
        Some(pending.remove(i))
    };
    while let Some(closure) = next() {
        let errors = (p.errors.borrow().err_count(), p.closure_errors.get());
        // エラーは報告しているので、クロージャの外側の型検査を続ける
        let result = infer_body(p, &closure.func);
        p.closure_errors
            .set(errors.1 + p.errors.borrow().err_count() - errors.0);
        if let Ok(ty) = &result
            && let Some(callable) = p
                .callables
                .borrow_mut()
                .iter_mut()
                .find(|callable| callable.ty.is_same(&closure.ty))
        {
            callable.result = Some(ty.clone());
        }
        // 戻らないクロージャ。誤りがある場合も、呼び出した場所で別のエラーにならないようにする
        if result.map_or(true, |ty| ty.get_type() == Type::Never)
            && closure.func.rettype.get_type() == Type::Unknown
        {
            closure.func.rettype.set_type(Type::Never);
        }
    }
}

/// 関数かクロージャの、本体の型検査をする。本体の値の型を返す
pub(super) fn infer_body(p: &Program, func: &Function) -> Result<RRType> {
    func.symbol_table.borrow_mut().clear_local();
    let body = func.statements.borrow().clone();
    let symbol_table = Rc::clone(&func.symbol_table);
    p.symbol_tables.borrow_mut().push(symbol_table);
    let rettype = p.with_body(|| typing_into(body, &func.symbol_table, p, &func.rettype));
    p.symbol_tables.borrow_mut().pop();
    let rettype = rettype?;
    // 暗黙の戻り値の型推論
    type_inference_both(p, &func.rettype, &rettype);
    Ok(rettype)
}

/// `ty`型のデリゲートの値を呼び出す関数。デリゲートではない場合は`Err(None)`、使えない場合はその理由を返す
pub fn delegate_signature(p: &Program, ty: &Type) -> std::result::Result<Callee, Option<Failure>> {
    match ty {
        Type::Fn(_, params, rettype) => {
            return Ok(Callee::delegate(params.clone(), rettype.clone()));
        }
        Type::Action(_, params) => {
            return Ok(Callee::delegate(params.clone(), RRType::new(Type::Unit)));
        }
        _ => (),
    }
    // よく使うものは、ライブラリを読み込まなくても使えるようにする
    if *ty == Type::system_class("EventHandler") {
        let params = ["Object", "EventArgs"].map(|name| RRType::new(Type::system_class(name)));
        return Ok(Callee::delegate(params.to_vec(), RRType::new(Type::Unit)));
    }
    if !matches!(ty, Type::Class(_, Some(_), ..)) {
        return Err(None);
    }
    let func = p
        .library()
        .map_err(Failure::clone)?
        .delegate(ty)
        .ok_or(None)??;
    let used = func
        .params
        .iter()
        .chain([&func.rettype])
        .find_map(|ty| match ty.get_type() {
            Type::ForeignArray(_) => Some("an array"),
            Type::Action(..) => Some("`System.Action`"),
            // C#の`in`の引数は、ILでは`&T`とは違う型になる
            Type::Ptr(RefKind::Shared, _) => Some("an `in` parameter"),
            _ => None,
        });
    match used {
        Some(used) => {
            let message = format!("`{ty}` uses {used}, which is not supported by closures yet");
            Err(Some(Failure::new(Code::UnsupportedMember, message)))
        }
        None => Ok(func),
    }
}

/// `ty`型のデリゲートを呼び出した後で、スタックに戻り値が残るか
pub fn delegate_returns_value(p: &Program, ty: &Type) -> bool {
    match ty {
        // `fn`型の場合は、`()`型の値も返す
        Type::Fn(.., rettype) => !rettype.is_type(&Type::Never),
        ty => delegate_signature(p, ty).is_ok_and(|callee| callee.returns_value()),
    }
}

/// クロージャの本体が、ILでは`void`ではなく、`()`型の値を返すか
pub fn closure_returns_unit(p: &Program, closure: &Closure) -> bool {
    closure.func.rettype.is_type(&Type::Unit) && delegate_returns_value(p, &closure.ty.get_type())
}

/// `params`を仮引数とするクロージャを、`expect`を仮引数とするデリゲートにできるか
pub(super) fn takes_same(expect: &[RRType], params: &[RRType]) -> bool {
    expect.len() == params.len()
        && expect
            .iter()
            .zip(params)
            .all(|(expect, param)| param.get_type().may_equal(&expect.get_type()))
}

/// クロージャ。デリゲートの型は、変数や引数に入れる時に決まる。
/// `expect`が、`dyn Shape`を返すデリゲートの場合は、本体の値を変換できるように、戻り値の型を先に決める
pub(super) fn typing_lambda(
    token: &[Token],
    p: &Program,
    name: &str,
    expect: Option<&RRType>,
) -> RRType {
    let closure = p.find_closure(name);
    if let Some(Type::Fn(_, _, rettype)) = expect.map(RRType::get_type)
        && rettype.with_type(Type::has_dyn)
    {
        type_inference(p, &rettype, &closure.func.rettype);
    }
    let ty = closure.ty.clone();
    p.callables.borrow_mut().push(Callable {
        ty: ty.clone(),
        is_function: false,
        token: token.to_vec(),
        result: None,
    });
    p.pending_closures.borrow_mut().push(closure);
    infer_closures(p);
    ty
}

/// 別のスレッドで呼び出すクロージャが使う変数に入っているので、`fn() + Send`型にするクロージャか関数
pub(super) fn find_sent_callable(p: &Program) -> Option<RRType> {
    let is_undecided = |ty: &RRType| matches!(ty.get_type(), Type::Closure(..));
    let closures = p.closures.borrow();
    let sent = closures.iter().filter(|closure| p.is_sent(closure));
    let captured = sent.flat_map(|closure| &closure.captures);
    let mut types = captured.map(|capture| capture.obj.borrow().ty.clone());
    types.find(is_undecided)
}

/// デリゲートの型が決まっていないクロージャか関数を、`fn`型にする
pub(super) fn infer_default_delegate(p: &Program, callable: &RRType, kind: FnKind) -> Result<()> {
    let Type::Closure(params, rettype) = callable.get_type() else {
        unreachable!()
    };
    if params.iter().any(|param| param.get_type() == Type::Unknown) {
        return check_callable(p, &find_callable(p, callable));
    }
    callable.set_type(Type::Fn(kind, params, rettype));
    infer_closures(p);
    Ok(())
}

/// クロージャか関数の型が、最後まで決まったかを調べる
pub(super) fn check_callable(
    p: &Program,
    Callable {
        ty,
        token,
        is_function,
        result,
    }: &Callable,
) -> Result<()> {
    let (Type::Closure(params, rettype) | Type::Fn(_, params, rettype)) = ty.get_type() else {
        return Ok(());
    };
    let is_unknown = |ty: &RRType| ty.get_type().has_unknown();
    let is_nested = |ty: &RRType| matches!(ty.get_type(), Type::Ptr(RefKind::Mut, ty) if ty.get_type().is_mut_ref());
    let at = p.at(token);
    // 値の型が合わないので、決まらなかった場合
    if let Some(result) = result
        && is_unknown(&rettype)
        && !params.iter().any(is_unknown)
        && !rettype.get_type().accepts_erased(&result.get_type())
    {
        mismatched_types(at, &rettype.get_type(), &result.get_type());
    } else if params.iter().chain([&rettype]).any(is_unknown) && *is_function {
        report_error(
            at,
            Code::UnknownType,
            "type annotations needed for this function",
        );
        at.help("write the generic arguments, such as `f::<i32>`");
    } else if params.iter().chain([&rettype]).any(is_unknown) {
        report_error(
            at,
            Code::UnknownType,
            "type annotations needed for this closure",
        );
        at.help(if params.iter().any(is_unknown) {
            "write the types of the parameters, such as `|x: i32| x + 1`"
        } else {
            "write the type of the result, such as `|| -> Vec<i32> { Vec::new() }`"
        });
    } else if params.iter().chain([&rettype]).any(is_nested) {
        report_error(
            at,
            Code::NotSupportedYet,
            "function values with `&mut &mut` are not supported yet",
        );
    } else {
        return Ok(());
    }
    Err(())
}

/// どの候補を選んでもクロージャの仮引数の型が同じになる場合は、その型にする。型が決まったものがあるかを返す
pub(super) fn infer_closure_params<'c>(
    p: &Program,
    candidates: impl Iterator<Item = &'c Callee>,
    arguments: &[RRType],
) -> bool {
    let candidates = candidates.collect::<Vec<_>>();
    let mut is_inferred = false;
    for (i, argument) in arguments.iter().enumerate() {
        let Type::Closure(params, _) = argument.get_type() else {
            continue;
        };
        let expect = candidates
            .iter()
            .map(|candidate| delegate_signature(p, &candidate.param(i)?.get_type()).ok());
        let Some(expect) = expect.collect::<Option<Vec<_>>>() else {
            continue;
        };
        for (j, param) in params
            .iter()
            .enumerate()
            .filter(|(_, param)| param.get_type() == Type::Unknown)
        {
            let mut types = expect.iter().filter_map(|expect| expect.params.get(j));
            if let Some(ty) = types.next()
                && !ty.get_type().has_unknown()
                && types.all(|other| other == ty)
            {
                type_inference(p, ty, param);
                is_inferred |= param.get_type() != Type::Unknown;
            }
        }
    }
    if is_inferred {
        infer_closures(p);
    }
    is_inferred
}
