//! リテラル、変数、パスが指す値

use crate::analysis::typing::argument::report_names;
use crate::analysis::typing::call::{
    check_as_fn, report_vec_method, specify_type_args, typing_args,
};
use crate::analysis::typing::field::find_constructor;
use crate::analysis::typing::infer::{check_known, push_projection, type_inference_both};
use crate::analysis::typing::{typing, typing_into};
use crate::error::{
    ArgCount, Code, Result, mismatched_types, report_error, value_not_found, wrong_arg_count,
};
use crate::program::callee::{Callee, CalleeCell};
use crate::program::class::LangType;
use crate::program::member::Callable;
use crate::program::object::{Object, SymbolTable};
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::{Def, NameKind, wrong_arity};
use crate::program::types::{ArrayLen, MAX_FN_PARAMS, RRType, Type};
use crate::program::{Declaration, Program};
use crate::syntax::ast::{Access, Args, Node, Path, PathValue};
use crate::syntax::token::{Delimiter, Token};
use std::cell::RefCell;
use std::rc::Rc;

/// `Shared::new(&x)`と`Shared::leak(x)`。`explicit`は、`Shared::<T>`の`T`
fn typing_shared(
    st: &RefCell<SymbolTable>,
    p: &Program,
    path: &Path,
    explicit: Option<RRType>,
    arg: Node,
) -> Result<Type> {
    let at = p.at(arg.token);
    let is_leak = path.name() == "leak";
    let arg_ty = typing(arg, st, p, Access::Value)?.get_type();
    check_known(at, &arg_ty)?;
    if let Some(explicit) = &explicit {
        p.check_shared(at, &explicit.get_type());
    }
    if arg_ty == Type::Never {
        return Ok(arg_ty);
    }
    let owner = arg_ty.clone().auto_deref();
    let is_valid = matches!(owner, Type::Owned(_)) && is_leak != matches!(arg_ty, Type::Ptr(..));
    if !is_valid {
        let name = if is_leak { "leak" } else { "new" };
        let expect = if is_leak {
            "a value"
        } else {
            "a reference to a value"
        };
        report_error(
            at,
            Code::InvalidShared,
            &format!(
                "`Shared::{name}` takes {expect} of a .NET class that implements `IDisposable`, found `{arg_ty}`"
            ),
        );
        if matches!(owner, Type::Owned(_)) {
            at.help(if is_leak {
                "it takes the ownership of the value"
            } else {
                "write `Shared::new(&x)`, or `Shared::leak(x)` to give up the ownership"
            });
        } else if matches!(&owner, Type::Class(kind, ..) if kind.is_disposable()) {
            at.help(&format!(
                "the type is already `{owner}`, so use the value as it is"
            ));
        }
        return Err(());
    }
    if let Some(explicit) = explicit
        && explicit.get_type() != Type::Unknown
    {
        type_inference_both(p, &explicit, &RRType::new(owner.clone()));
        if explicit.get_type() != owner {
            mismatched_types(at, &explicit.get_type(), &owner);
            return Err(());
        }
    }
    Ok(owner.into_shared())
}

/// `Box::new(..)`、`Vec::new()`、`Shared::new(..)`
#[allow(clippy::too_many_arguments)]
pub(super) fn typing_lang_new(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    lang: LangType,
    path: &Path,
    args: Args,
    callee: &CalleeCell,
    expect: Option<&RRType>,
) -> Result<RRType> {
    if let Some(generics) = path.generics_from_end(0) {
        wrong_arity(path.name(), &[0], generics.len()).report(p.at(token));
        return Err(());
    }
    let argc = match lang {
        LangType::Box | LangType::Shared => 1,
        LangType::Vec => 0,
    };
    if !args.names.is_empty() {
        report_names(p, path.shown_name(), &args);
        return Err(());
    }
    let args = args.values;
    if args.len() != argc {
        wrong_arg_count(p.at(token), ArgCount::Exactly(argc), args.len());
        return Err(());
    }
    let explicit = p
        .written_owner_args(path)
        .and_then(|args| args.into_iter().next());
    if lang == LangType::Shared {
        let arg = args.into_iter().next().unwrap();
        let ty = typing_shared(st, p, path, explicit, arg)?;
        return Ok(callee
            .borrow_mut()
            .insert(Callee::lang(lang, path.name(), ty))
            .result_type());
    }
    let mut ty = explicit
        .clone()
        .unwrap_or_else(|| RRType::new(Type::Unknown));
    if let Some(arg) = args.into_iter().next() {
        let token = arg.token;
        let content = match expect.map(RRType::get_type) {
            Some(Type::Box(content)) if explicit.is_none() => content,
            _ => ty.clone(),
        };
        let arg_ty = typing_into(arg, st, p, &content)?;
        if explicit.is_none() {
            ty = arg_ty;
        } else {
            type_inference_both(p, &ty, &arg_ty);
            if !ty.get_type().accepts(&arg_ty.get_type()) {
                mismatched_types(p.at(token), &ty.get_type(), &arg_ty.get_type());
                return Err(());
            }
        }
    }
    Ok(callee
        .borrow_mut()
        .insert(Callee::lang(lang, "new", lang.ty(ty)))
        .result_type())
}

pub(super) fn typing_let(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    obj: Rc<RefCell<Object>>,
    init: Option<Box<Node>>,
) -> Result<RRType> {
    let index = p.declared.borrow().len();
    p.declared.borrow_mut().push(Declaration {
        obj: Rc::clone(&obj),
        token: token.to_vec(),
        diverges: false,
    });
    let mut ty = Type::Unit;
    if let Some(init) = init {
        let expect = obj.borrow().ty.get_type();
        let var_ty = obj.borrow().ty.clone();
        // 型を書いた場合は、変換した値を入れることがあるので、参照先のアドレスは使えない
        let is_address = expect == Type::Unknown
            && init.is_place_reference()
            && !obj.borrow().is_mutable()
            && !obj.borrow().is_ignored()
            && obj.borrow().cell.is_none();
        obj.borrow_mut().is_address = is_address;
        let rty = if is_address {
            typing(*init, st, p, Access::Reference)?
        } else {
            typing_into(*init, st, p, &var_ty)?
        };
        ty = rty.get_type();
        // 後で別の値を入れることもあるので、型は決めない
        p.declared.borrow_mut()[index].diverges = ty == Type::Never;
        type_inference_both(p, &var_ty, &rty);
        let (var_ty, rty) = (var_ty.get_type(), rty.get_type());
        if expect != Type::Unknown && var_ty.has_unknown() && !var_ty.accepts_erased(&rty) {
            mismatched_types(p.at(token), &var_ty, &rty);
            return Err(());
        }
    }
    st.borrow_mut().push(obj);
    Ok(ty.without_value())
}

/// `std::ops`の`Range`か`RangeInclusive`の値になる、`a..<b`と`a..<=b`
pub(super) fn typing_range(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    begin: Node,
    end: Node,
    is_inclusive: bool,
    callee: &CalleeCell,
) -> Result<RRType> {
    let candidate = range_callee(p, RRType::new(Type::Unknown), is_inclusive);
    let func = callee
        .borrow_mut()
        .insert(typing_args(
            token,
            st,
            p,
            if is_inclusive { "..<=" } else { "..<" },
            vec![candidate],
            vec![begin, end].into(),
            None,
        )?)
        .clone();
    Ok(func.result_type())
}

/// `ty`型の値の範囲を作る関数
pub(super) fn range_callee(p: &Program, ty: RRType, is_inclusive: bool) -> Callee {
    let name = if is_inclusive {
        "range::inclusive"
    } else {
        "range::exclusive"
    };
    p.runtime_callee(name, vec![ty])
}

pub(super) fn typing_variable(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    obj: &RefCell<Object>,
) -> Result<RRType> {
    // クロージャが参照する変数は、シンボルテーブルにはない
    if obj.borrow().cell.is_none() && !st.borrow().contains(&obj.borrow().name) && !p.is_tolerant {
        value_not_found(p.at(token), &obj.borrow().name);
        return Err(());
    }
    Ok(obj.borrow().ty.clone())
}

/// `[a, b, c]`。`ty`は、要素の型
pub(super) fn typing_array(
    st: &RefCell<SymbolTable>,
    p: &Program,
    ty: RRType,
    items: Vec<Node>,
) -> Result<RRType> {
    let len = items.len();
    for item in items {
        let token = item.token;
        let item_ty = typing_into(item, st, p, &ty)?;
        type_inference_both(p, &ty, &item_ty);
        // 型が決まっていない部分は、後で決まってから調べる
        let (expect, actual) = (ty.get_type(), item_ty.get_type());
        if !expect.accepts_erased(&actual) && !expect.may_equal(&actual) {
            mismatched_types(p.at(token), &expect, &actual);
            return Err(());
        }
    }
    Ok(RRType::new(Type::Array(ty, Some(ArrayLen::new(len)))))
}

/// `(a, b)`
pub(super) fn typing_tuple(
    st: &RefCell<SymbolTable>,
    p: &Program,
    items: Vec<Node>,
) -> Result<RRType> {
    let types = items
        .into_iter()
        .map(|item| typing(item, st, p, Access::Value))
        .collect::<Result<Vec<_>>>()?;
    // `return`などを含む場合は、タプルを作らない
    let never = types.iter().find(|ty| ty.is_type(&Type::Never)).cloned();
    Ok(never.unwrap_or_else(|| RRType::new(Type::Tuple(types))))
}

/// `[value; len]`。`ty`は、要素の型
pub(super) fn typing_repeat(
    st: &RefCell<SymbolTable>,
    p: &Program,
    ty: RRType,
    value: Node,
    len: ArrayLen,
) -> Result<RRType> {
    let value_ty = typing_into(value, st, p, &ty)?;
    type_inference_both(p, &ty, &value_ty);
    Ok(RRType::new(Type::Array(ty, Some(len))))
}

pub(super) fn typing_path(
    token: &[Token],
    p: &Program,
    path: &Path,
    value: &RefCell<Option<PathValue>>,
    usage: NameUse,
) -> Result<RRType> {
    let at = p.at(token);
    let def = p.resolve(path, NameKind::Value).map_err(|e| {
        if !report_vec_method(at, path) {
            e.with_help(p.explain_value(path, usage)).report(
                at,
                |at, _| value_not_found(at, path.name()),
                || {
                    // `x = 3;`で変数を宣言する言語もある
                    let is_undeclared = usage == NameUse::Target && path.segments.len() == 1;
                    let declaration = || {
                        format!("to declare a variable, write `let {} = ..`", path.name()).into()
                    };
                    p.suggest_name(path, usage)
                        .or_else(|| is_undeclared.then(declaration))
                },
            );
        }
    })?;
    check_as_fn(at, path, &def)?;
    if matches!(def, Def::Variant(..) | Def::StaticField(_))
        && let Some(generics) = path.generics_from_end(0)
    {
        wrong_arity(path.name(), &[0], generics.len()).report(at);
        return Err(());
    }
    let (found, ty) = match def {
        Def::Variant(ed, field) => {
            let ty = RRType::new(ed.ty());
            (PathValue::Variant(ed, field), ty)
        }
        Def::Constructor(cl, index)
            if cl.borrow().variant(index).delimiter != Some(Delimiter::Parenthesis) =>
        {
            let constructor = find_constructor(at, p, path, &Def::Constructor(cl, index), None)?;
            let ty = constructor.rettype.clone();
            (PathValue::Constructor(constructor), ty)
        }
        Def::StaticField(field) => {
            let args = p.owner_args(path, &field.owner);
            let field = field.instantiate(&args);
            let ty = field.ty.clone();
            (PathValue::StaticField(field), ty)
        }
        Def::Fn(func) | Def::AssociatedFn(_, func) if func.is_const => {
            if let Some(generics) = path.generics_from_end(0) {
                wrong_arity(path.name(), &[0], generics.len()).report(at);
                return Err(());
            }
            let Some(constant) = p.constant(&func) else {
                // 誤りがあると、定数の値は計算しない
                return if p.is_tolerant {
                    Ok(func.rettype.clone())
                } else {
                    Err(())
                };
            };
            let ty = RRType::new(constant.ty.clone());
            (PathValue::Constant(constant), ty)
        }
        def => {
            if let Def::Constructor(..) = def {
                find_constructor(at, p, path, &def, Some(Delimiter::Parenthesis))?;
            }
            let segments = match &path.segments[..] {
                [ty @ .., _] if path.is_constructor() => ty,
                segments => segments,
            };
            let func = function_value(p, path, &def)
                .ok_or_else(|| value_not_found(at, path.name()))?
                .map_err(|kind| {
                    report_error(
                        at,
                        Code::WrongKindOfName,
                        &format!("cannot use the {kind} `{}` as a value", path.shown_name()),
                    );
                    let params = match &def {
                        Def::LangFn(LangType::Vec) => "",
                        _ => "x",
                    };
                    at.help(&format!(
                        "call it in a closure, such as `|{params}| {}({params})`",
                        segments.join("::")
                    ));
                })?;
            // 値を作る関数の後ろに書いた型引数は、型のものなので、`function_value`で使っている
            let generics = path
                .generics_from_end(0)
                .filter(|_| !matches!(def, Def::Constructor(..)));
            let func = specify_type_args(at, path.name(), vec![func], generics)?.remove(0);
            push_projection(p, &func);
            // 推論した結果で、関数の宣言を変えないようにする。ジェネリックな関数の場合は、宣言とは別の型になっている
            let copy = |ty: &RRType| {
                if func.declared.is_some() {
                    ty.clone()
                } else {
                    RRType::new(ty.get_type())
                }
            };
            let rettype = copy(&func.rettype);
            let ty = RRType::new(Type::Closure(
                func.params.iter().map(copy).collect(),
                rettype.clone(),
            ));
            p.callables.borrow_mut().push(Callable {
                ty: ty.clone(),
                is_function: true,
                token: token.to_vec(),
                result: Some(rettype),
            });
            (PathValue::Function(func, ty.clone()), ty)
        }
    };
    value.replace(Some(found));
    Ok(ty)
}

/// 値として使う関数。関数ではない場合は`None`、値として使えない場合は、関数の種類を返す
fn function_value(
    p: &Program,
    path: &Path,
    def: &Def,
) -> Option<std::result::Result<Callee, &'static str>> {
    if matches!(def, Def::LangFn(_)) {
        return Some(Err("generic function"));
    }
    let mut candidates = p.callees(path, def)?;
    let is_static = |callee: &Callee| callee.is_static && !callee.is_ctor;
    Some(if candidates.iter().any(|callee| callee.is_ctor) {
        Err("constructor")
    } else if !candidates.iter().any(is_static) {
        Err("method")
    } else if candidates.len() > 1 {
        Err("overloaded function")
    } else if candidates[0]
        .params
        .iter()
        .chain([&candidates[0].rettype])
        .any(|ty| matches!(ty.get_type(), Type::ForeignArray(_)))
    {
        Err("function with an array")
    } else if candidates[0]
        .params
        .iter()
        .chain([&candidates[0].rettype])
        .any(|ty| matches!(ty.get_type(), Type::Action(..)))
    {
        Err("function with `System.Action`")
    } else if candidates[0].params.len() > MAX_FN_PARAMS {
        Err("function with too many parameters")
    } else {
        Ok(candidates.remove(0))
    })
}
