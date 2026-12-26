//! メソッドの呼び出し

use crate::analysis::typing::call::{is_callable, specify_type_args, typing_args};
use crate::analysis::typing::closure::{infer_closures, infer_default_delegate};
use crate::analysis::typing::infer::{check_known, type_inference, type_inference_both};
use crate::analysis::typing::operator::check_mutable;
use crate::analysis::typing::{declare_temporary, typing};
use crate::error::{Result, e0000, e0012, e0014, e0029, e0031};
use crate::program::Program;
use crate::program::callee::{Callee, CalleeCell, DELEGATE_METHOD, Derefs};
use crate::program::object::{Object, SymbolTable};
use crate::program::resolve::wrong_arity;
use crate::program::traits::StdTrait;
use crate::program::types::{Float, Numeric, RRType, Type};
use crate::syntax::ast::{Access, Node, Path};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// `A::f(&a, ..)`や`A::f(a, ..)`のように、メソッドを関数として呼び出す
pub(super) fn typing_method_as_function(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    candidates: Vec<Callee>,
    path: &Path,
    mut args: Vec<Node>,
    callee: &CalleeCell,
) -> Result<RRType> {
    let argc = candidates[0].params.len() + 1;
    if args.is_empty() || candidates.len() == 1 && args.len() != argc {
        e0029(p.at(token), argc, args.len());
        return Err(());
    }
    let receiver = args.remove(0);
    let (receiver_token, variable) = (receiver.token, receiver.root_variable());
    let receiver_ty = typing(receiver, st, p, Access::Receiver)?;
    let owner = match &candidates[0] {
        Callee {
            of_trait: Some(_),
            type_args,
            ..
        } => type_args[0].clone(),
        candidate => RRType::new(candidate.owner.clone().unwrap()),
    };
    let expect = if candidates[0].self_value.is_some() {
        owner
    } else {
        RRType::new(Type::Ptr(owner))
    };
    type_inference_both(p, &expect, &receiver_ty);
    let (ty, expect) = (receiver_ty.get_type(), expect.get_type());
    if !expect.accepts(&ty) && !ty.is_derived_from(&expect) {
        e0012(p.at(receiver_token), &expect, &ty);
        return Err(());
    }
    let method = MethodName {
        ident: path.name(),
        generics: path.generics_from_end(0),
        scope: &path.scope,
    };
    if candidates[0].of_trait.is_some() || candidates[0].is_extension {
        return typing_candidates(token, st, p, candidates, &variable, method, args, callee);
    }
    typing_method_call(
        token,
        st,
        p,
        receiver_ty.auto_deref(),
        &variable,
        method,
        args,
        callee,
    )
}

/// 呼び出すメソッドの、呼び出す場所での書き方
#[derive(Clone, Copy)]
pub(super) struct MethodName<'n> {
    pub(super) ident: &'n str,
    pub(super) generics: Option<&'n Vec<RRType>>,
    /// 呼び出す場所のモジュール
    pub(super) scope: &'n [String],
}

/// メソッドかフィールドの前にある式。`Box`に`has_member`が成り立つものがない場合は、中身のものを使うために、
/// `derefs`の数の`*`を付けた式として扱う
pub(super) fn typing_receiver(
    expr: Node,
    st: &RefCell<SymbolTable>,
    p: &Program,
    derefs: &Derefs,
    has_member: impl Fn(&RRType) -> bool,
) -> Result<RRType> {
    let mut ty = typing(expr, st, p, Access::Receiver)?;
    let mut count = 0;
    let uses_content = |ty: RRType| matches!(ty.get_type(), Type::Box(_)) && !has_member(&ty);
    while uses_content(ty.clone().auto_deref()) {
        while let Type::Ptr(target) | Type::Box(target) = ty.get_type() {
            let is_box = matches!(ty.get_type(), Type::Box(_));
            ty = target;
            count += 1;
            let name = p.next_temporary();
            if Access::Receiver.needs_address(&ty.get_type()) {
                declare_temporary(st, name, &ty);
            }
            if is_box {
                break;
            }
        }
    }
    derefs.set(count);
    Ok(ty)
}

#[allow(clippy::too_many_arguments)]
pub(super) fn typing_method(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Node,
    method: MethodName,
    args: Vec<Node>,
    callee: &CalleeCell,
    derefs: &Derefs,
) -> Result<RRType> {
    let variable = expr.root_variable();
    let is_place = expr.is_place();
    // メソッドを使えない理由は、`typing_method_call`で報告する
    let has_method = |ty: &RRType| {
        p.find_methods(ty, method.ident, method.scope)
            .map_or(true, |methods| !methods.is_empty())
    };
    let ty = typing_receiver(expr, st, p, derefs, has_method)?;
    let temporary = if is_place && derefs.get() == 0 {
        None
    } else {
        Some(p.last_temporary())
    };
    let rettype = typing_method_call(
        token,
        st,
        p,
        ty.clone().auto_deref(),
        &variable,
        method,
        args,
        callee,
    )?;
    // トレイトのメソッドは、`&self`の場合は、参照型の値でもアドレスを受け取る
    if let Some(name) = temporary
        && callee
            .borrow()
            .as_ref()
            .is_some_and(|callee| callee.of_trait.is_some() && callee.self_value.is_none())
        && Access::Reference.needs_address(&ty.get_type())
        && !Access::Receiver.needs_address(&ty.get_type())
    {
        declare_temporary(st, name, &ty);
    }
    Ok(rettype)
}

/// `parent_ty`型の値の、メソッドの呼び出し。`variable`は、その値を含む変数
#[allow(clippy::too_many_arguments)]
pub(super) fn typing_method_call(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    parent_ty: RRType,
    variable: &Option<Rc<RefCell<Object>>>,
    method: MethodName,
    args: Vec<Node>,
    callee: &CalleeCell,
) -> Result<RRType> {
    let MethodName {
        ident,
        generics,
        scope,
    } = method;
    let check_argc = |expect: usize| {
        if let Some(generics) = generics {
            e0000(p.at(token), &wrong_arity(ident, &[0], generics.len()));
            return Err(());
        }
        if args.len() != expect {
            e0029(p.at(token), expect, args.len());
            return Err(());
        }
        Ok(())
    };
    if ident == DELEGATE_METHOD
        && let Type::Closure(params, rettype) | Type::Fn(params, rettype) = parent_ty.get_type()
    {
        let candidates = specify_type_args(
            p.at(token),
            ident,
            vec![Callee::delegate(params, rettype)],
            generics,
        )?;
        let func = callee
            .borrow_mut()
            .insert(typing_args(token, st, p, ident, candidates, args)?)
            .clone();
        // 仮引数の型が、引数の型から決まることもある
        infer_closures(p);
        return Ok(func.result_type());
    }
    if matches!(parent_ty.get_type(), Type::Closure(..)) {
        infer_default_delegate(p, &parent_ty)?;
    }
    check_known(p.at(token), &parent_ty.get_type())?;
    match &parent_ty.get_type() {
        // 型引数を受け取る型のメソッドは、まだ標準ライブラリに書けない
        Type::Vec(_) if ident == "len" => {
            check_argc(0)?;
            Ok(RRType::new(Type::Numeric(Numeric::I32)))
        }
        Type::Vec(ty) if ident == "push" => {
            check_argc(1)?;
            check_mutable(p.at(token), variable, "call `push` that takes `&mut self`");
            let arg_ty = typing(args.into_iter().next().unwrap(), st, p, Access::Value)?;
            type_inference_both(p, ty, &arg_ty);
            Ok(RRType::new(Type::Unit))
        }
        Type::Vec(ty) if ident == "pop" => {
            check_argc(0)?;
            check_mutable(p.at(token), variable, "call `pop` that takes `&mut self`");
            Ok(p.runtime_callee("vec::pop", vec![ty.clone()]).rettype)
        }
        ty => {
            let candidates = p
                .find_methods(&parent_ty, ident, scope)
                .map_err(|message| e0000(p.at(token), &message))?;
            if candidates.is_empty() {
                let help = if ident == "rev"
                    && p.infer_assoc_types(ty, &StdTrait::Iterator.ty()).is_some()
                {
                    Some("it can be used only for a range, `v.iter()` and `v.into_iter()`, so call it before the other methods".to_string())
                } else {
                    p.suggest_trait(ty, ident, scope, true)
                };
                if help.is_some()
                    || matches!(
                        ty,
                        Type::Class(..)
                            | Type::Vec(_)
                            | Type::Param(_)
                            | Type::Enum(..)
                            | Type::Unit
                    )
                    || ty.is_foreign() && p.library().is_ok()
                {
                    e0014(p.at(token), ident, &ty.to_string());
                    if let Some(help) = help {
                        p.at(token).help(&help);
                    } else if p
                        .find_field(ty, ident)
                        .is_some_and(|(_, field)| is_callable(p, &field.borrow().ty.get_type()))
                    {
                        p.at(token).help(&format!("to call the function in the field `{ident}`, write `(value.{ident})(..)`"));
                    }
                } else {
                    e0000(
                        p.at(token),
                        &format!("[compiler unimplemented!()] methods of type `{ty}`"),
                    );
                }
                return Err(());
            }
            if !p.is_method_visible(ty, ident) {
                e0031(p.at(token), &format!("method `{ident}`"));
                return Err(());
            }
            let candidates = literal_methods(p, &parent_ty, ident, candidates);
            typing_candidates(token, st, p, candidates, variable, method, args, callee)
        }
    }
}

/// `candidates`のいずれかのメソッドの呼び出し
#[allow(clippy::too_many_arguments)]
fn typing_candidates(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    candidates: Vec<Callee>,
    variable: &Option<Rc<RefCell<Object>>>,
    method: MethodName,
    args: Vec<Node>,
    callee: &CalleeCell,
) -> Result<RRType> {
    let MethodName {
        ident, generics, ..
    } = method;
    if candidates.iter().any(|candidate| candidate.takes_mut_self) {
        check_mutable(
            p.at(token),
            variable,
            &format!("call `{ident}` that takes `&mut self`"),
        );
    }
    let candidates = specify_type_args(p.at(token), ident, candidates, generics)?;
    let func = callee
        .borrow_mut()
        .insert(typing_args(token, st, p, ident, candidates, args)?)
        .clone();
    Ok(func.result_type())
}

/// 型の決まっていない数値リテラルのメソッドを呼び出す場合の、候補。
/// `i32`と`i64`に同じメソッドがある場合は、リテラルの型を決めずに、リテラルと同じ型を受け取るメソッドとして扱う
fn literal_methods(
    p: &Program,
    receiver: &RRType,
    ident: &str,
    candidates: Vec<Callee>,
) -> Vec<Callee> {
    if let [
        Callee {
            of_trait: Some(of_trait),
            ..
        },
    ] = &candidates[..]
    {
        if let Some(ty) = p.literal_type(&receiver.get_type(), of_trait) {
            type_inference(p, &RRType::new(ty), receiver);
        }
        return candidates;
    }
    let (default, other) = match receiver.get_type() {
        Type::Numeric(Numeric::Integer) => {
            (Type::Numeric(Numeric::I32), Type::Numeric(Numeric::I64))
        }
        Type::Float(Float::F) => (Type::Float(Float::F64), Type::Float(Float::F32)),
        _ => return candidates,
    };
    let common_type =
        |(ty, other_ty): (&RRType, &RRType)| match (ty.get_type(), other_ty.get_type()) {
            (ty, other_ty) if ty == default && other_ty == other => Some(receiver.clone()),
            (ty, other_ty) => (ty == other_ty).then(|| RRType::new(ty)),
        };
    if let [callee] = &candidates[..]
        && callee.is_extension
        && let Some(func) = p.find_extension(&other, ident)
        && let other = Callee::new(func, None)
        && callee.params.len() == other.params.len()
        && let Some(params) = callee
            .params
            .iter()
            .zip(&other.params)
            .map(common_type)
            .collect()
        && let Some(rettype) = common_type((&callee.rettype, &other.rettype))
    {
        return vec![Callee {
            params,
            rettype,
            ..callee.clone()
        }];
    }
    type_inference(p, &RRType::new(default), receiver);
    candidates
}
