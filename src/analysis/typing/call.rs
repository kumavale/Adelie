//! 関数の呼び出しと、オーバーロードの選択

use crate::analysis::typing::argument::{arrange_only, declare_arguments, report_unknown_name};
use crate::analysis::typing::closure::infer_closures;
use crate::analysis::typing::closure::{delegate_signature, infer_closure_params};
use crate::analysis::typing::field::{find_constructor, typing_constructor};
use crate::analysis::typing::infer::{
    check_known, conversion, infer_assoc_types, infer_never, push_projection, type_inference,
    type_inference_both,
};
use crate::analysis::typing::method::{MethodName, typing_method_as_function, typing_method_call};
use crate::analysis::typing::overload::{is_ambiguous, most_derived, report_ambiguity};
use crate::analysis::typing::value::typing_lang_new;
use crate::analysis::typing::{typing, typing_into};
use crate::error::{
    Code, Fix, Help, Location, Result, function_not_found, method_not_found, report_error,
};
use crate::program::Program;
use crate::program::argument::Arrangement;
use crate::program::callee::{Callee, CalleeCell, DELEGATE_METHOD, Variadic};
use crate::program::class::Class;
use crate::program::member::all_vec_methods;
use crate::program::names::Symbol;
use crate::program::object::{Object, SymbolTable};
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::{Def, NameKind, wrong_arity};
use crate::program::traits::send::{into_sent, suggest_sent};
use crate::program::types::{RRType, Type, TypeParam};
use crate::syntax::ast::{Access, Args, Builtin, FieldName, Node, Path};
use crate::syntax::token::{Delimiter, Token};
use std::cell::RefCell;
use std::rc::Rc;

/// e.g. `(i32, string)`
pub(super) fn describe_params(params: &[RRType]) -> String {
    format!(
        "`({})`",
        params
            .iter()
            .map(|ty| ty.get_type().to_string())
            .collect::<Vec<_>>()
            .join(", ")
    )
}

/// 可変長引数よりも、引数の数が同じ関数を優先する
const EXPANDED_COST: usize = 50;

/// 引数の型検査をして、呼び出す関数を`candidates`から選ぶ。`name`は、エラーに表示する関数の名前。
/// `expect`は、戻り値を入れる場所の、`dyn Shape`を含む型
pub(super) fn typing_args(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    name: &str,
    candidates: Vec<Callee>,
    args: Args,
    expect: Option<&RRType>,
) -> Result<Callee> {
    let names = args.names.iter();
    let names = names.map(|name| (name.name.clone(), name.token.to_vec()));
    let names = names.collect::<Vec<_>>();
    p.note_candidates(token, &candidates);
    let callee = choose_callee(token, st, p, name, candidates, args, expect)?;
    for (name, token) in &names {
        let mut decls = callee.decls.iter();
        let index = decls.position(|decl| decl.name.as_ref() == Some(name));
        p.note(token, name, || match callee.function {
            Some(function) => Symbol::Param(function, name.clone()),
            None => {
                let ty = index.and_then(|index| callee.params.get(index));
                let ty = ty.cloned().unwrap_or_else(|| RRType::new(Type::Unknown));
                Symbol::Object(Object::new_param(name.clone(), 0, ty, false))
            }
        });
    }
    Ok(callee)
}

fn choose_callee(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    name: &str,
    mut candidates: Vec<Callee>,
    args: Args,
    expect: Option<&RRType>,
) -> Result<Callee> {
    let expanded = candidates
        .iter()
        .filter(|candidate| candidate.variadic == Variadic::Packed)
        .map(|candidate| Callee {
            variadic: Variadic::Expanded,
            ..candidate.clone()
        })
        .collect::<Vec<_>>();
    candidates.extend(expanded);
    // 引数に誤りがあっても、戻り値の型は分かることが多い
    let fallback = candidates.first().filter(|_| p.is_tolerant).cloned();
    let only = match &candidates[..] {
        [only] => Some((only, None)),
        // Adelieの関数は、`Vec`を渡しているのかを、引数の型で決める
        [only, expanded] if expanded.variadic_item().is_some() => Some((only, Some(expanded))),
        _ => None,
    };
    let mut only = match only {
        Some((only, expanded)) => {
            match arrange_only(token, p, name, only, expanded, &args) {
                Ok(only) => Some(only),
                // 名前を書いていない引数は、どの仮引数に渡すのかが分かるので、型も調べる
                Err(()) if args.names.is_empty() => Some(expanded.unwrap_or(only).clone()),
                Err(()) => {
                    for arg in args.values {
                        let _ = typing(arg, st, p, Access::Value);
                    }
                    return fallback.ok_or(());
                }
            }
        }
        None => None,
    };
    if let Some(only) = &only {
        push_projection(p, only);
        // `Some(circle)`や`Vec::from([circle, square])`の値を、`dyn Shape`に変換できるようにする。
        // 戻り値の型が、関数の型引数の場合は、引数から決める
        if let Some(expect) = expect.filter(|_| !only.rettype.is_type(&Type::Unknown)) {
            type_inference(p, expect, &only.rettype);
        }
    }
    let mut arguments = vec![];
    let argc = args.values.len();
    for (i, arg) in args.values.into_iter().enumerate() {
        arguments.push(
            if let Some(only) = &mut only
                && let Some(mut param) = only.param(i)
            {
                let ty = typing_into(arg, st, p, &param)?;
                let ty = only.passed_type(&param.get_type(), &ty);
                if let Type::Vec(item) = ty.get_type()
                    && only.variadic == Variadic::Expanded
                    && argc == only.params.len()
                    && i + 1 == argc
                    && let Some(expect) = only.variadic_item()
                    && (may_be_same(&expect, &item.get_type())
                        || !matches!(expect, Type::Vec(_))
                            && p.conversion(&ty.get_type(), &expect).is_none())
                {
                    only.variadic = Variadic::Packed;
                    param = only.params[i].clone();
                }
                type_inference_both(p, &param, &ty);
                // `map(items, |x| x + 1)`のように、クロージャの仮引数の型が、前の引数の関連型から決まることもある
                infer_assoc_types(p, only);
                ty
            } else {
                match typing(arg, st, p, Access::Value) {
                    Ok(ty) => ty,
                    Err(()) => {
                        p.note_fitting(token, || find_fitting(p, &candidates, &arguments));
                        return Err(());
                    }
                }
            },
        );
    }
    if let Some(mut only) = only {
        declare_arguments(st, &mut only);
        // 後ろの引数で仮引数の型が決まったクロージャ。`f(|x| .., 1).len()`のように、すぐに戻り値の型を使うこともある
        infer_closures(p);
        return Ok(only);
    }

    arguments
        .iter()
        .for_each(|argument| infer_never(p, argument));
    let arranged = candidates
        .iter()
        .filter_map(|candidate| candidate.clone().arrange(argc, &args.names).ok())
        .collect::<Vec<_>>();
    let available = loop {
        let mut available = arranged
            .iter()
            .filter_map(|candidate| infer_type_args(p, candidate, &arguments))
            .filter_map(|candidate| Some((conversion_cost(p, &candidate, &arguments)?, candidate)))
            .collect::<Vec<_>>();
        // クロージャの仮引数の型が決まると、戻り値の型も使って選べるようになる
        let all = available.iter().map(|(_, candidate)| candidate);
        if !infer_closure_params(p, all, &arguments)
            && !infer_closure_params(p, most_derived(&available), &arguments)
        {
            // 同じ場合は、ジェネリックではない関数と、値を返さない関数を受け取るものと、引数を省略しないものと、
            // 継承先の型にあるものを優先する
            let returns_unit =
                |candidate: &Callee| candidate.type_args.iter().any(|ty| ty.is_type(&Type::Unit));
            let key = |(cost, candidate): &(usize, Callee)| {
                let arrangement = candidate.arrangement.as_ref();
                (
                    *cost,
                    !candidate.type_args.is_empty(),
                    returns_unit(candidate),
                    arrangement.is_some_and(Arrangement::uses_defaults),
                )
            };
            let best = available.iter().map(key).min();
            available.retain(|candidate| Some(key(candidate)) == best);
            break available;
        }
    };
    let mut available = available.into_iter().map(|(_, candidate)| candidate);
    let Some(mut callee) = available.next() else {
        p.note_fitting(token, || find_fitting(p, &candidates, &arguments));
        report_overload(token, p, name, candidates, &arguments, &args.names);
        return fallback.ok_or(());
    };
    if let Some(other) = available.find(|other| is_ambiguous(p, &callee, other, &arguments)) {
        report_ambiguity(p.at(token), name, &callee, &other);
        return fallback.ok_or(());
    }
    for (i, argument) in arguments.iter().enumerate() {
        let param = callee.param(i).unwrap();
        type_inference_both(p, &param, &callee.passed_type(&param.get_type(), argument));
    }
    declare_arguments(st, &mut callee);
    infer_closures(p);
    Ok(callee)
}

/// 型の決まっていない部分が決まると、同じ型になる可能性があるか
fn may_be_same(l: &Type, r: &Type) -> bool {
    match (l, r) {
        (Type::Unknown, _) | (_, Type::Unknown) => true,
        (Type::Vec(l), Type::Vec(r)) => may_be_same(&l.get_type(), &r.get_type()),
        _ => l.unify(r).is_some(),
    }
}

/// `arguments`を渡せる関数が、`candidates`にないことを報告する
fn report_overload(
    token: &[Token],
    p: &Program,
    name: &str,
    mut candidates: Vec<Callee>,
    arguments: &[RRType],
    names: &[FieldName],
) {
    let has_name = |written: &&FieldName| {
        let mut decls = candidates.iter().flat_map(|callee| callee.decls.iter());
        decls.any(|decl| decl.name.as_ref() == Some(&written.name))
    };
    if let Some(unknown) = names.iter().find(|name| !has_name(name)) {
        let candidates = candidates.iter().collect::<Vec<_>>();
        return report_unknown_name(p, name, unknown, &candidates);
    }
    let at = p.at(token);
    let types = arguments
        .iter()
        .map(|argument| argument.get_type())
        .collect::<Vec<_>>();
    if let Some(i) = types
        .iter()
        .position(|ty| ty.has_unknown() && !matches!(ty, Type::Closure(..)))
    {
        report_error(
            at,
            Code::UnknownType,
            &format!("type annotations needed for argument {} of `{name}`", i + 1),
        );
        return;
    }
    let positional = types.len() - names.len();
    let written = [None].iter().cycle().take(positional).copied();
    let written = written.chain(names.iter().map(|name| Some(name.name.as_str())));
    let actual = types
        .iter()
        .zip(written)
        .map(|(ty, name)| describe_param(name, ty, false))
        .collect::<Vec<_>>()
        .join(", ");
    candidates.retain(|candidate| candidate.variadic != Variadic::Expanded);
    candidates.sort_by_key(|candidate| candidate.params.len().abs_diff(arguments.len()));
    // 決まっていない型引数は、名前で表示する
    let describe = |candidate: &Callee| {
        let describe_params = |params: &[RRType]| {
            let describe = |(i, ty): (usize, &RRType)| {
                // .NETの関数には、値を所有している場合も、していない場合も渡せる
                let ty = match ty.get_type() {
                    ty if candidate.is_foreign() => ty.into_owned(),
                    ty => ty,
                };
                let name = candidate.param_name(i).filter(|_| !names.is_empty());
                let decl = candidate.decls.get(i);
                describe_param(name, &ty, decl.is_some_and(|decl| decl.default.is_some()))
            };
            let params = params.iter().enumerate().map(describe);
            format!("`({})`", params.collect::<Vec<_>>().join(", "))
        };
        let Some(declared) = &candidate.declared else {
            return describe_params(&candidate.params);
        };
        let type_args = declared
            .generics
            .iter()
            .zip(&candidate.type_args)
            .enumerate()
            .map(|(index, (param, arg))| {
                let param = Type::Param(TypeParam {
                    name: param.name.clone(),
                    index,
                    is_method: true,
                });
                if arg.get_type() == Type::Unknown {
                    RRType::new(param)
                } else {
                    arg.clone()
                }
            });
        describe_params(&candidate.clone().instantiate(type_args.collect()).params)
    };
    let available = candidates
        .iter()
        .take(5)
        .map(describe)
        .collect::<Vec<_>>()
        .join(", ");
    report_error(
        at,
        Code::NoOverload,
        &format!("no overload of `{name}` takes `({actual})`"),
    );
    // `fn()`型の値が、`fn() + Send`型の仮引数に渡せない場合
    let needs_send = arguments.iter().enumerate().find_map(|(i, argument)| {
        let ty = argument.get_type();
        let is_sent = |candidate: &Callee| {
            (candidate.param(i)).is_some_and(|param| suggest_sent(&param.get_type(), &ty).is_some())
        };
        candidates.iter().any(is_sent).then_some(ty)
    });
    if let Some(ty) = needs_send
        && let Some(help) = suggest_sent(&into_sent(ty.clone()), &ty)
    {
        return at.help(&help);
    }
    at.help(&format!(
        "available: {available}{}",
        if candidates.len() > 5 { ", .." } else { "" }
    ));
}

/// e.g. `i32`, `width: i32 = ..`。`is_optional`は、省略できる仮引数か
fn describe_param(name: Option<&str>, ty: &Type, is_optional: bool) -> String {
    let name = name.map_or(String::new(), |name| format!("{name}: "));
    let default = if is_optional { " = .." } else { "" };
    format!("{name}{ty}{default}")
}

/// 引数を`callee`に渡すための変換の大きさ。渡せない場合は`None`
fn conversion_cost(p: &Program, callee: &Callee, arguments: &[RRType]) -> Option<usize> {
    let conversions = arguments.iter().enumerate().map(|(i, argument)| {
        let param = callee.param(i)?.get_type();
        conversion(p, &callee.passed_type(&param, argument).get_type(), &param)
    });
    let cost = conversions.sum::<Option<usize>>()?;
    Some(if callee.variadic == Variadic::Expanded {
        cost + EXPANDED_COST
    } else {
        cost
    })
}

/// 型の分かる引数だけを書いた場合に、後ろの引数を加えると呼び出せる関数
fn find_fitting(p: &Program, candidates: &[Callee], arguments: &[RRType]) -> Option<Callee> {
    let unknown = arguments.iter().position(|ty| ty.is_type(&Type::Unknown));
    let arguments = &arguments[..unknown.unwrap_or(arguments.len())];
    let costs = candidates.iter().filter_map(|candidate| {
        let callee = infer_type_args(p, candidate, arguments)?;
        Some((conversion_cost(p, &callee, arguments)?, candidate))
    });
    costs
        .min_by_key(|(cost, _)| *cost)
        .map(|(_, candidate)| candidate.clone())
}

/// ジェネリックな関数の、省略した型引数を、引数の型から決める。決められないものは`Type::Unknown`のままになる。
/// 候補を選ぶ前に使うので、引数の型は変えない。型引数にできない型の場合は`None`を返す
fn infer_type_args(p: &Program, callee: &Callee, arguments: &[RRType]) -> Option<Callee> {
    if callee.type_args.is_empty() {
        return Some(callee.clone());
    }
    let mut type_args = callee.type_args.clone();
    for (i, argument) in arguments.iter().enumerate() {
        let param = callee.declared_param(i)?.get_type();
        bind_type_args(
            p,
            &param,
            &callee.passed_type(&param, argument),
            &mut type_args,
        )?;
    }
    Some(callee.clone().instantiate(type_args))
}

/// `param`型の仮引数に`argument`型の値を渡せるように、`param`に含まれる、関数の型引数を決める
fn bind_type_args(
    p: &Program,
    param: &Type,
    argument: &RRType,
    type_args: &mut Vec<RRType>,
) -> Option<()> {
    let ty = argument.get_type();
    let mut bind_all = |params: &[RRType], arguments: &[RRType]| {
        params
            .iter()
            .zip(arguments)
            .try_for_each(|(param, argument)| {
                bind_type_args(p, &param.get_type(), argument, type_args)
            })
    };
    match (param, &ty) {
        (_, Type::Never) => Some(()),
        // 参照は、型引数にできない
        (
            Type::Param(TypeParam {
                is_method: true, ..
            }),
            Type::Ptr(..),
        ) => None,
        (
            Type::Param(TypeParam {
                is_method: true,
                index,
                ..
            }),
            _,
        ) => {
            let bound = type_args[*index].get_type();
            // 複数の引数から決まる場合は、全ての引数を渡せる型にする
            let is_wider = !bound.accepts(&ty)
                && (ty.accepts(&bound)
                    || ty != Type::Unknown && p.conversion(&bound, &ty).is_some());
            if bound == Type::Unknown || is_wider {
                type_args[*index] = argument.clone();
            }
            Some(())
        }
        (Type::ForeignArray(_) | Type::Class(..), Type::Ptr(_, ty))
            if ty.get_type().element().is_some() =>
        {
            bind_type_args(p, param, ty, type_args)
        }
        (Type::Ptr(_, param), Type::Ptr(_, argument))
        | (Type::Box(param), Type::Box(argument))
        | (Type::Owned(param), Type::Owned(argument))
        | (Type::Vec(param), Type::Vec(argument))
        | (Type::Array(param, _), Type::Array(argument, _))
        | (
            Type::ForeignArray(param),
            Type::Vec(argument) | Type::Array(argument, _) | Type::ForeignArray(argument),
        ) => bind_type_args(p, &param.get_type(), argument, type_args),
        (Type::Fn(..) | Type::Action(..) | Type::Class(..), Type::Closure(params, rettype))
        | (Type::Fn(..) | Type::Action(..), Type::Fn(_, params, rettype)) => {
            match delegate_signature(p, param) {
                Ok(expect) if expect.params.len() == params.len() => {
                    bind_all(&expect.params, params)?;
                    bind_all(&[expect.rettype], std::slice::from_ref(rettype))
                }
                _ => Some(()),
            }
        }
        (Type::Tuple(params), Type::Tuple(types)) if params.len() == types.len() => {
            bind_all(params, types)
        }
        (Type::Class(.., args), _) if !args.is_empty() => bind_all(
            args,
            &p.library().ok()?.args_as(&ty, param).unwrap_or_default(),
        ),
        _ => Some(()),
    }
}

/// `f::<i32>(..)`のように、呼び出す場所に書いた、関数の型引数を使う
pub(super) fn specify_type_args(
    at: Location,
    name: &str,
    mut candidates: Vec<Callee>,
    generics: Option<&Vec<RRType>>,
) -> Result<Vec<Callee>> {
    let Some(args) = generics else {
        return Ok(candidates);
    };
    let mut expect = candidates.iter().map(Callee::arity).collect::<Vec<_>>();
    expect.sort();
    expect.dedup();
    if !expect.contains(&args.len()) {
        wrong_arity(name, &expect, args.len()).report(at);
        return Err(());
    }
    candidates.retain(|candidate| candidate.arity() == args.len());
    Ok(candidates
        .into_iter()
        .map(|candidate| {
            if candidate.is_foreign() {
                candidate.specify(&args.iter().map(RRType::to_foreign_arg).collect::<Vec<_>>())
            } else {
                candidate.specify(args)
            }
        })
        .collect())
}

/// `path`が、`Vec::len`のように、`impl`にはない`Vec`のメソッドを指す場合は、エラーを報告する
pub(super) fn report_vec_method(at: Location, path: &Path) -> bool {
    let [ty, name] = &path.segments[..] else {
        return false;
    };
    let is_found = ty == "Vec" && all_vec_methods().any(|method| method == name);
    if is_found {
        report_method_as_fn(at, path);
    }
    is_found
}

/// `Vec::get`のように、値の型によって違う結果になるメソッドは、値が分からないと選べないので、関数として使うとエラーになる
pub(super) fn check_as_fn(at: Location, path: &Path, def: &Def) -> Result<()> {
    if !def.function().is_some_and(|func| func.has_copying) {
        return Ok(());
    }
    report_method_as_fn(at, path);
    Err(())
}

fn report_method_as_fn(at: Location, path: &Path) {
    let name = path.name();
    let ty = path.segments.iter().rev().nth(1);
    let ty = ty.map_or_else(String::new, |ty| format!("{ty}::"));
    report_error(
        at,
        Code::NotCallable,
        &format!("cannot use `{ty}{name}` as a function"),
    );
    at.help(&format!("call it as a method, such as `v.{name}(..)`"));
}

/// `P(..)`のように、関数ではない構造体`cl`を呼び出した場合の、値を作る方法。`name`は、書いた名前
fn how_to_create(p: &Program, name: &str, cl: &Class) -> Option<String> {
    let is_visible =
        |field: &Rc<RefCell<Object>>| field.borrow().vis.is_visible_from(&p.current_mod.borrow());
    if cl.lang.is_some() || cl.find_fn("new").is_some() {
        Some(format!("call its function `new`: `{name}::new(..)`"))
    } else if cl.newtype.is_some() {
        Some(format!("write its value in `( )`: `{name}(..)`"))
    } else if cl.variants.is_none() && cl.fields().iter().all(is_visible) {
        Some(format!("write the names of its fields: `{name} {{ .. }}`"))
    } else {
        None
    }
}

/// Rustのように`T::new(..)`と書いた場合に、値を作る方法を案内する。`argc`は、引数の数
fn suggest_constructor(p: &Program, path: &Path, argc: usize) -> Option<String> {
    let mut owner = path.clone();
    if path.base.is_some() || owner.segments.pop()? != "new" || owner.segments.is_empty() {
        return None;
    }
    owner
        .generics
        .retain(|(index, _)| *index < owner.segments.len());
    let name = owner.segments.join("::");
    if let Ok(Def::Class(cl)) = p.find_def(&owner, NameKind::Type)
        && cl.borrow().reference.is_none()
    {
        return how_to_create(p, &name, &cl.borrow());
    }
    let constructor = p.constructor_path(&owner)?;
    let def = p.find_def(&constructor, NameKind::Value).ok()?;
    let mut constructors = p.callees(&constructor, &def)?.into_iter();
    constructors.find(|func| func.params.len() == argc)?;
    let args = if argc == 0 { "" } else { ".." };
    Some(format!("write `{name}({args})` to create the object"))
}

/// 関数や、型に属する関数の呼び出し
pub(super) fn typing_call(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    path: &Path,
    args: Args,
    callee: &CalleeCell,
    expect: Option<&RRType>,
) -> Result<RRType> {
    let mut candidates = match p.resolve(path, NameKind::Value) {
        Ok(Def::LangFn(lang)) => {
            return typing_lang_new(token, st, p, lang, path, args, callee, expect);
        }
        Ok(def @ (Def::Constructor(..) | Def::Variant(..))) => {
            let constructor =
                find_constructor(p.at(token), p, path, &def, Some(Delimiter::Parenthesis))?;
            return typing_constructor(token, st, p, path, constructor, args, callee, expect);
        }
        Ok(Def::Fn(func) | Def::AssociatedFn(_, func)) if func.is_const => {
            let (at, name) = (p.at(token), path.name());
            report_error(
                at,
                Code::NotCallable,
                &format!("`{name}` is a constant, not a function"),
            );
            at.help(&format!("remove the parentheses: `{name}`"));
            if path.base.is_none() && path.generics.is_empty() {
                at.fix(Fix::Replace(path.segments.join("::")));
            }
            return Err(());
        }
        Ok(def) => {
            check_as_fn(p.at(token), path, &def)?;
            p.callees(path, &def)
                .ok_or_else(|| function_not_found(p.at(token), path.name()))?
        }
        Err(_) if report_vec_method(p.at(token), path) => return Err(()),
        Err(e) => {
            let ty = p.find_def(path, NameKind::Type);
            // 型を呼び出していて、その型が使えないか、取り込んでいない場合は、型について報告する
            let e = match &ty {
                Err(of_type) if e.is_unknown_name() && of_type.is_helpful() => of_type.clone(),
                _ => e,
            };
            let not_found = |at: Location, class: Option<String>| match class {
                Some(class) if path.is_constructor() => {
                    report_error(
                        at,
                        Code::NoConstructor,
                        &format!("`{class}` has no public constructor"),
                    );
                }
                Some(class) => method_not_found(at, path.name(), &class),
                None => function_not_found(at, path.name()),
            };
            let e = e.with_help(p.explain_value(path, NameUse::Call));
            e.report(p.at(token), not_found, || {
                suggest_constructor(p, path, args.values.len())
                    .map(Help::from)
                    .or_else(|| p.suggest_name(path, NameUse::Call))
                    .or_else(|| p.suggest_name(path, NameUse::Type))
            });
            if let [name] = &path.segments[..]
                && Builtin::from_name(name).is_some()
            {
                p.at(token).suggest(Help::new(
                    format!("use `!` to call the macro: `{name}!(..)`"),
                    Fix::rename(name, format!("{name}!")),
                ));
            }
            if let Ok(Def::Class(cl)) = ty
                && let Some(help) = how_to_create(p, &path.segments.join("::"), &cl.borrow())
            {
                p.at(token).help(&help);
            }
            return Err(());
        }
    };
    if candidates.iter().all(|candidate| !candidate.is_static) {
        return typing_method_as_function(token, st, p, candidates, path, args, callee);
    }
    candidates.retain(|candidate| candidate.is_static);
    let name = path.shown_name();
    let candidates = specify_type_args(p.at(token), name, candidates, path.generics_from_end(0))?;
    let func = callee
        .borrow_mut()
        .insert(typing_args(token, st, p, name, candidates, args, expect)?)
        .clone();
    Ok(func.result_type())
}

pub(super) fn typing_call_value(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Node,
    path: Option<Path>,
    args: Args,
    callee: &CalleeCell,
) -> Result<RRType> {
    let ty = typing(expr, st, p, Access::Receiver)?.auto_deref();
    if is_callable(p, &ty.get_type()) {
        return typing_method_call(
            token,
            st,
            p,
            ty,
            MethodName {
                ident: DELEGATE_METHOD,
                generics: None,
                scope: &[],
            },
            args,
            callee,
        );
    }
    if let Some(path) = path
        && p.resolve(&path, NameKind::Value).is_ok()
    {
        // 変数ではなく、同じ名前の関数を指す
        p.note(token, path.name(), || Symbol::Call(Rc::clone(callee)));
        return typing_call(token, st, p, &path, args, callee, None);
    }
    check_known(p.at(token), &ty.get_type())?;
    report_error(
        p.at(token),
        Code::NotCallable,
        &format!("expected a function, found `{}`", ty.get_type()),
    );
    Err(())
}

/// `f(..)`の形で呼び出せる値の型か
pub(super) fn is_callable(p: &Program, ty: &Type) -> bool {
    // よく使うものは、ライブラリを読み込まなくても分かる
    matches!(ty, Type::Closure(..) | Type::Fn(..))
        || *ty == Type::system_class("EventHandler")
        || matches!(ty, Type::Class(_, Some(_), ..))
            && p.library()
                .is_ok_and(|library| library.delegate(ty).is_some())
}
