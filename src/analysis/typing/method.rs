//! メソッドの呼び出し

use crate::analysis::typing::argument::report_names;
use crate::analysis::typing::call::{is_callable, specify_type_args, typing_args};
use crate::analysis::typing::closure::{
    delegate_signature, infer_closures, infer_default_delegate,
};
use crate::analysis::typing::infer::{check_known, type_inference, type_inference_both};
use crate::analysis::typing::try_op::Fallible;
use crate::analysis::typing::{declare_temporary, typing, typing_into};
use crate::error::{
    ArgCount, Code, Location, Result, method_not_found, mismatched_types, private_item,
    report_error, wrong_arg_count,
};
use crate::program::Program;
use crate::program::callee::{Callee, CalleeCell, DELEGATE_METHOD, Derefs};
use crate::program::member::{INTO_ITER, ITER, VEC_METHODS};
use crate::program::names::{Context, Symbol};
use crate::program::object::{Object, SymbolTable, ignored_name};
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::wrong_arity;
use crate::program::traits::StdTrait;
use crate::program::types::{Float, FnKind, Numeric, RRType, RefKind, Type};
use crate::standard::is_std;
use crate::syntax::ast::{
    Access, Args, INDEX_FROM_METHOD, INDEX_RANGE_METHOD, IterCall, Node, NodeKind, Path,
};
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
    mut args: Args,
    callee: &CalleeCell,
) -> Result<RRType> {
    let is_variadic = candidates[0].variadic_item().is_some();
    let required = candidates[0].required() + 1;
    let has_defaults = candidates[0]
        .decls
        .iter()
        .any(|decl| decl.default.is_some());
    let argc = args.values.len();
    let is_enough = argc == required || is_variadic && argc > required;
    // 名前と既定値を使う場合は、残りの引数を渡す時に調べる
    let is_arranged = has_defaults || !args.names.is_empty();
    if argc == args.names.len() || candidates.len() == 1 && !is_enough && !is_arranged {
        let expect = if is_variadic || is_arranged {
            ArgCount::AtLeast(required)
        } else {
            ArgCount::Exactly(required)
        };
        wrong_arg_count(p.at(token), expect, argc);
        if !args.names.is_empty() {
            p.at(token)
                .help("pass the value of `self` first, without a name");
        }
        return Err(());
    }
    let receiver = args.values.remove(0);
    let receiver_token = receiver.token;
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
        let kind = if candidates[0].takes_mut_self {
            RefKind::Mut
        } else {
            RefKind::Shared
        };
        RRType::new(Type::Ptr(kind, owner))
    };
    // .NETのメソッドは、中のインスタンスを使う
    let receiver_ty = match receiver_ty.clone().auto_deref().get_type() {
        Type::Owned(ty) if candidates[0].is_foreign() => {
            RRType::new(Type::Ptr(RefKind::Shared, ty))
        }
        _ => receiver_ty,
    };
    type_inference_both(p, &expect, &receiver_ty);
    let (ty, expect) = (receiver_ty.get_type(), expect.get_type());
    if !expect.accepts(&ty) && !ty.is_derived_from(&expect) {
        mismatched_types(p.at(receiver_token), &expect, &ty);
        return Err(());
    }
    let method = MethodName {
        ident: path.name(),
        generics: path.generics_from_end(0),
        scope: &path.scope,
    };
    if candidates[0].of_trait.is_some() || candidates[0].is_extension() {
        return typing_candidates(token, st, p, candidates, method, args, callee);
    }
    let owner = receiver_ty.auto_deref();
    let rettype = typing_method_call(token, st, p, owner.clone(), method, args, callee)?;
    check_init(p.at(token), &owner.get_type(), callee)?;
    Ok(rettype)
}

/// `init`のプロパティには、値を作る時にだけ書き込める。`owner`は、メソッドを呼び出す値の型
fn check_init(at: Location, owner: &Type, callee: &CalleeCell) -> Result<()> {
    let callee = callee.borrow();
    let Some(func) = callee.as_ref().filter(|func| func.init.is_some()) else {
        return Ok(());
    };
    let name = func.name.trim_start_matches("set_");
    report_error(
        at,
        Code::ReadOnlyMember,
        &format!("`{name}` can be set only when the object is created"),
    );
    let owner = owner.clone().into_owned();
    at.help(&format!("write it in `{{ }}`: `{owner} {{ {name}: .. }}`"));
    Err(())
}

/// 呼び出すメソッドの、呼び出す場所での書き方
#[derive(Clone, Copy)]
pub(super) struct MethodName<'n> {
    pub(super) ident: &'n str,
    pub(super) generics: Option<&'n Vec<RRType>>,
    /// 呼び出す場所のモジュール
    pub(super) scope: &'n [String],
}

/// メソッドかフィールドの`name`の前にある式。`Box`か`Type::Owned`に`has_member`が成り立つものがない場合は、中身のものを使うために、
/// `derefs`の数の`*`を付けた式として扱う
pub(super) fn typing_receiver(
    expr: Node,
    st: &RefCell<SymbolTable>,
    p: &Program,
    name: &str,
    derefs: &Derefs,
    has_member: impl Fn(&RRType) -> bool,
) -> Result<RRType> {
    let ty = typing(expr, st, p, Access::Receiver)?;
    p.note_context(name, || Context::Member {
        receiver: ty.clone(),
        scope: p.current_mod.borrow().clone(),
    });
    Ok(deref_receiver(ty, st, p, derefs, has_member))
}

/// `ty`型の式に付ける`*`の数を決めて、付けた後の型を返す
fn deref_receiver(
    mut ty: RRType,
    st: &RefCell<SymbolTable>,
    p: &Program,
    derefs: &Derefs,
    has_member: impl Fn(&RRType) -> bool,
) -> RRType {
    let mut count = 0;
    let uses_content = |ty: RRType| match ty.get_type() {
        Type::Box(_) => !has_member(&ty),
        // どちらにもない場合は、変数の型と同じ名前でエラーを報告する
        Type::Owned(content) => !has_member(&ty) && has_member(&content),
        _ => false,
    };
    while uses_content(ty.clone().auto_deref()) {
        while let Type::Ptr(_, target) | Type::Box(target) | Type::Owned(target) = ty.get_type() {
            let is_box = !matches!(ty.get_type(), Type::Ptr(..));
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
    ty
}

/// `for x in &deck`の、型検査をした`&deck`の値から`iter`を呼び出す。`&`がない場合は、`into_iter`を呼び出す。
/// 結果の型を返す。引数なしで呼び出せるメソッドがない場合は`None`を返す。`is_place`は、`&deck`が場所を表す式か
pub(super) fn typing_iter_call(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    ty: &RRType,
    is_place: bool,
    call: &IterCall,
) -> Result<Option<RRType>> {
    let is_ref = match ty.get_type() {
        Type::Ptr(RefKind::Mut, _) => return Ok(None),
        ty => matches!(ty, Type::Ptr(..)),
    };
    let ident = if is_ref { ITER } else { INTO_ITER };
    let has_method = |ty: &RRType| find_iter(p, ty, ident, &call.scope);
    let mut content = ty.clone().auto_deref();
    while !has_method(&content) {
        content = match content.get_type() {
            Type::Box(target) | Type::Owned(target) => target.auto_deref(),
            _ => return Ok(None),
        };
    }
    // この後は、`(&deck).iter()`の型検査と同じになる
    let temporary = (!is_place).then(|| p.next_temporary());
    if let Some(name) = &temporary
        && Access::Receiver.needs_address(&ty.get_type())
    {
        declare_temporary(st, name.clone(), ty);
    }
    let ty = deref_receiver(ty.clone(), st, p, &call.derefs, has_method);
    let temporary = match call.derefs.get() {
        0 => temporary,
        _ => Some(p.last_temporary()),
    };
    let method = MethodName {
        ident,
        generics: None,
        scope: &call.scope,
    };
    let owner = ty.clone().auto_deref();
    let rettype = typing_method_call(token, st, p, owner, method, vec![].into(), &call.callee)?;
    declare_receiver(st, temporary, &ty, &call.callee);
    Ok(Some(rettype))
}

/// `ty`型の値から、`ident`という名前のメソッドを、引数なしで呼び出せるか
pub(super) fn find_iter(p: &Program, ty: &RRType, ident: &str, scope: &[String]) -> bool {
    p.find_methods(ty, ident, scope)
        .is_ok_and(|methods| methods.iter().any(|method| method.required() == 0))
}

#[allow(clippy::too_many_arguments)]
pub(super) fn typing_method(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Node,
    method: MethodName,
    args: Args,
    callee: &CalleeCell,
    derefs: &Derefs,
) -> Result<RRType> {
    let is_place = expr.place_test();
    let is_creating =
        matches!(&expr.kind, NodeKind::Variable { obj } if obj.borrow().is_created_object());
    // メソッドを使えない理由は、`typing_method_call`で報告する
    let has_method = |ty: &RRType| {
        p.find_methods(ty, method.ident, method.scope)
            .map_or(true, |methods| {
                // `Type::Owned`の中身の場合。所有していない値は複製できるが、所有している値を複製したことにはならない
                let is_content =
                    matches!(ty.get_type(), Type::Class(kind, ..) if kind.is_disposable());
                let clone = StdTrait::Clone.ty();
                let mut methods = methods.iter();
                methods.any(|method| !is_content || method.of_trait.as_ref() != Some(&clone))
            })
    };
    let ty = typing_receiver(expr, st, p, method.ident, derefs, has_method)?;
    // `Button { Text: "OK" }`は、`set_Text`を呼び出す
    let accessors = ["set_", "add_", "get_"].iter();
    let property = accessors
        .filter_map(|prefix| method.ident.strip_prefix(prefix))
        .next();
    for name in [method.ident].into_iter().chain(property) {
        p.note(token, name, || Symbol::Method {
            receiver: ty.clone().auto_deref(),
            name: name.to_string(),
            callee: Rc::clone(callee),
        });
    }
    let temporary = if is_place() && derefs.get() == 0 {
        None
    } else {
        Some(p.last_temporary())
    };
    let rettype = typing_method_call(token, st, p, ty.clone().auto_deref(), method, args, callee)?;
    if !is_creating {
        check_init(p.at(token), &ty.get_type().auto_deref(), callee)?;
    }
    declare_receiver(st, temporary, &ty, callee);
    Ok(rettype)
}

/// トレイトのメソッドは、`&self`の場合は、参照型の値でもアドレスを受け取るので、メソッドの前にある`ty`型の値を入れる、
/// `temporary`という名前の変数を宣言する
pub(super) fn declare_receiver(
    st: &RefCell<SymbolTable>,
    temporary: Option<String>,
    ty: &RRType,
    callee: &CalleeCell,
) {
    if let Some(name) = temporary
        && callee
            .borrow()
            .as_ref()
            .is_some_and(|callee| callee.of_trait.is_some() && callee.self_value.is_none())
        && Access::Reference.needs_address(&ty.get_type())
        && !Access::Receiver.needs_address(&ty.get_type())
    {
        declare_temporary(st, name, ty);
    }
}

/// `parent_ty`型の値の、メソッドの呼び出し
#[allow(clippy::too_many_arguments)]
pub(super) fn typing_method_call(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    parent_ty: RRType,
    method: MethodName,
    args: Args,
    callee: &CalleeCell,
) -> Result<RRType> {
    let MethodName {
        ident,
        generics,
        scope,
    } = method;
    let check_argc = |expect: usize| {
        if let Some(generics) = generics {
            wrong_arity(ident, &[0], generics.len()).report(p.at(token));
            return Err(());
        }
        if !args.names.is_empty() {
            report_names(p, ident, &args);
            return Err(());
        }
        if args.values.len() != expect {
            wrong_arg_count(p.at(token), ArgCount::Exactly(expect), args.values.len());
            return Err(());
        }
        Ok(())
    };
    if ident == DELEGATE_METHOD
        && let Type::Closure(params, rettype) | Type::Fn(_, params, rettype) = parent_ty.get_type()
    {
        let candidates = specify_type_args(
            p.at(token),
            ident,
            vec![Callee::delegate(params, rettype)],
            generics,
        )?;
        let func = callee
            .borrow_mut()
            .insert(typing_args(token, st, p, ident, candidates, args, None)?)
            .clone();
        // 仮引数の型が、引数の型から決まることもある
        infer_closures(p);
        return Ok(func.result_type());
    }
    if matches!(parent_ty.get_type(), Type::Closure(..)) {
        infer_default_delegate(p, &parent_ty, FnKind::Local)?;
    }
    check_known(p.at(token), &parent_ty.get_type())?;
    match &parent_ty.get_type() {
        // 型引数を受け取る型のメソッドは、まだ標準ライブラリに書けない
        Type::Vec(_) | Type::Array(..) if ident == "len" => {
            check_argc(0)?;
            Ok(RRType::new(Type::Numeric(Numeric::I32)))
        }
        Type::Vec(ty) if ident == "push" => {
            check_argc(1)?;
            let arg_ty = typing_into(args.values.into_iter().next().unwrap(), st, p, ty)?;
            type_inference_both(p, ty, &arg_ty);
            Ok(RRType::new(Type::Unit))
        }
        Type::Vec(ty) if VEC_METHODS.contains(&ident) => {
            let runtime = p.vec_method(ident, ty);
            let params = &runtime.params[1..];
            check_argc(params.len())?;
            for (arg, param) in args.values.into_iter().zip(params) {
                let arg_ty = typing_into(arg, st, p, param)?;
                type_inference_both(p, param, &arg_ty);
            }
            Ok(runtime.rettype)
        }
        ty => {
            let mut candidates = p
                .find_methods(&parent_ty, ident, scope)
                .map_err(|failure| failure.report(p.at(token)))?;
            if matches!(ty, Type::Class(_, None, path, ..) if is_std(path))
                && !p.is_method_visible(ty, ident)
            {
                // 標準ライブラリの中だけで使うメソッドは、ないものとして扱う
                candidates.clear();
            }
            if candidates.is_empty() {
                // 満たしていない条件は、`check_callee`で報告する
                candidates.extend(
                    p.find_unsatisfied_fn(ty, ident, scope, true)
                        .map(|(tr, func)| Callee::of_trait(tr.ty(), &func, parent_ty.clone())),
                );
            }
            if candidates.is_empty() && [INDEX_RANGE_METHOD, INDEX_FROM_METHOD].contains(&ident) {
                let ty = ty.clone().into_owned();
                report_error(
                    p.at(token),
                    Code::NotIndexable,
                    &format!("cannot use a range as the index of a value of type `{ty}`"),
                );
                return Err(());
            }
            if candidates.is_empty() {
                let help = if ident == "rev" && p.may_implement(ty, &StdTrait::Iterator.ty()) {
                    Some("it can be used only for a range, `v.iter()` and `v.into_iter()`, so call it before the other methods".into())
                } else {
                    p.suggest_trait(ty, ident, scope, true)
                };
                method_not_found(p.at(token), ident, &ty.clone().into_owned().to_string());
                if ident == "drop" && matches!(ty, Type::Owned(_)) {
                    p.at(token)
                        .help("write `drop(x)` to dispose of the value early");
                } else if let Some(help) = p.suggest_other_way(ty, ident, scope) {
                    p.at(token).help(&help);
                } else if let Some(help) = p.suggest_extension(ty, ident) {
                    p.at(token).help(&help);
                } else if let Some(help) = p.suggest_other_method(ty, ident, ident, scope).or(help)
                {
                    p.at(token).suggest(help);
                } else if p
                    .find_field(ty, ident)
                    .is_some_and(|(_, field)| is_callable(p, &field.borrow().ty.get_type()))
                {
                    p.at(token).help(&format!(
                        "to call the function in the field `{ident}`, write `(value.{ident})(..)`"
                    ));
                } else if let Some((name, value_ty)) = wrapped_value(ty)
                    && has_method(p, &value_ty, ident, scope)
                {
                    p.at(token).help(&format!(
                        "`{value_ty}` has the method, so take the value out of the `{name}` first, for example with `if let` or `unwrap()`"
                    ));
                } else if ty.is_foreign()
                    && let Err(failure) = p.library()
                {
                    p.at(token).help(&failure.message);
                } else if let Some(help) = p.suggest_member(ty, ident, NameUse::Call, scope) {
                    p.at(token).suggest(help);
                }
                return Err(());
            }
            let is_own = candidates[0].of_trait.is_none() && !candidates[0].is_foreign();
            if is_own && !p.is_method_visible(ty, ident) {
                private_item(p.at(token), &format!("method `{ident}`"));
                return Err(());
            }
            // `Stack<_>`の値で`impl Stack<i32>`のメソッドを呼び出すと、`Stack<i32>`に決まる
            if let Some(Type::Class(..)) = &candidates[0].extends
                && let Some(owner) = &candidates[0].owner
            {
                type_inference_both(p, &RRType::new(owner.clone()), &parent_ty);
            }
            let candidates = literal_methods(p, &parent_ty, ident, candidates);
            typing_candidates(token, st, p, candidates, method, args, callee)
        }
    }
}

/// `ty`が`Option<T>`か`Result<T, E>`の場合は、その名前と`T`
fn wrapped_value(ty: &Type) -> Option<(&'static str, Type)> {
    let name = match Fallible::from_type(ty)? {
        Fallible::Option => "Option",
        Fallible::Result => "Result",
    };
    let value_ty = ty.type_args().first()?.get_type().auto_deref();
    Some((name, value_ty))
}

/// `ty`型の値で、`ident`という名前のメソッドを呼び出せるか
fn has_method(p: &Program, ty: &Type, ident: &str, scope: &[String]) -> bool {
    let is_builtin = matches!(ty, Type::Vec(_) | Type::Array(..)) && ident == "len"
        || matches!(ty, Type::Vec(_)) && (ident == "push" || VEC_METHODS.contains(&ident));
    let ty = RRType::new(ty.clone());
    is_builtin
        || p.find_methods(&ty, ident, scope)
            .is_ok_and(|methods| !methods.is_empty())
}

/// `candidates`のいずれかのメソッドの呼び出し
#[allow(clippy::too_many_arguments)]
pub(super) fn typing_candidates(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    candidates: Vec<Callee>,
    method: MethodName,
    args: Args,
    callee: &CalleeCell,
) -> Result<RRType> {
    let MethodName {
        ident, generics, ..
    } = method;
    let candidates = specify_type_args(p.at(token), ident, candidates, generics)?;
    if ident.starts_with("add_")
        && let ([event], [handler]) = (&candidates[..], &args.values[..])
    {
        complete_handler(p, event, handler);
    }
    let func = callee
        .borrow_mut()
        .insert(typing_args(token, st, p, ident, candidates, args, None)?)
        .clone();
    Ok(func.result_type())
}

/// .NETのイベントに加えるクロージャは、引数を使わない場合に、`|| ..`と書ける。省略した仮引数を、`event`に合わせて加える
fn complete_handler(p: &Program, event: &Callee, handler: &Node) {
    let NodeKind::Lambda { name } = &handler.kind else {
        return;
    };
    let closure = p.find_closure(name);
    let Type::Closure(params, rettype) = closure.ty.get_type() else {
        return;
    };
    if !event.is_foreign() || !params.is_empty() {
        return;
    }
    let Some(Ok(delegate)) = (event.params.first()).map(|ty| delegate_signature(p, &ty.get_type()))
    else {
        return;
    };
    let params = (1..=delegate.params.len())
        .map(|offset| {
            let ty = RRType::new(Type::Unknown);
            let param = Object::new_param(ignored_name(), offset, ty.clone(), false);
            closure.func.symbol_table.borrow_mut().push(param);
            ty
        })
        .collect();
    closure.ty.set_type(Type::Closure(params, rettype));
}

/// 型の決まっていない数値リテラルのメソッドを呼び出す場合の、候補。
/// `i32`と`i64`に同じメソッドがある場合は、リテラルの型を決めずに、リテラルと同じ型を受け取るメソッドとして扱う
fn literal_methods(
    p: &Program,
    receiver: &RRType,
    ident: &str,
    candidates: Vec<Callee>,
) -> Vec<Callee> {
    if let [callee] = &candidates[..]
        && let Some(of_trait) = callee.actual_trait()
    {
        if let Some(ty) = p.literal_type(&receiver.get_type(), &of_trait) {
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
        && callee.is_extension()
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
