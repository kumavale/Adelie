//! リテラル、変数、パスが指す値

use crate::analysis::typing::call::{specify_type_args, typing_args};
use crate::analysis::typing::field::find_constructor;
use crate::analysis::typing::infer::{
    check_known, push_projection, type_inference, type_inference_both,
};
use crate::analysis::typing::typing;
use crate::error::{Result, e0000, e0007, e0012, e0029};
use crate::program::callee::{Callee, CalleeCell};
use crate::program::class::LangType;
use crate::program::member::Callable;
use crate::program::object::{Object, SymbolTable};
use crate::program::resolve::{Def, NameKind, wrong_arity};
use crate::program::types::{MAX_FN_PARAMS, Numeric, RRType, Type};
use crate::program::{Declaration, Program};
use crate::syntax::ast::{Access, Node, Path, PathValue};
use crate::syntax::token::{Delimiter, Token};
use std::cell::RefCell;
use std::rc::Rc;

/// `Box::new(..)`と`Vec::new()`
pub(super) fn typing_lang_new(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    lang: LangType,
    path: &Path,
    args: Vec<Node>,
    callee: &CalleeCell,
) -> Result<RRType> {
    if let Some(generics) = path.generics_from_end(0) {
        e0000(p.at(token), &wrong_arity(path.name(), &[0], generics.len()));
        return Err(());
    }
    let argc = match lang {
        LangType::Box => 1,
        LangType::Vec => 0,
    };
    if args.len() != argc {
        e0029(p.at(token), argc, args.len());
        return Err(());
    }
    let explicit = path
        .generics_from_end(1)
        .map(|generics| generics[0].clone());
    let mut ty = explicit
        .clone()
        .unwrap_or_else(|| RRType::new(Type::Unknown));
    if let Some(arg) = args.into_iter().next() {
        let token = arg.token;
        let arg_ty = typing(arg, st, p, Access::Value)?;
        if explicit.is_none() {
            ty = arg_ty;
        } else {
            type_inference_both(p, &ty, &arg_ty);
            if !ty.get_type().accepts(&arg_ty.get_type()) {
                e0012(p.at(token), &ty.get_type(), &arg_ty.get_type());
                return Err(());
            }
        }
    }
    Ok(callee
        .borrow_mut()
        .insert(Callee::lang(lang, lang.ty(ty)))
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
        let rty = typing(*init, st, p, Access::Value)?;
        ty = rty.get_type();
        // 後で別の値を入れることもあるので、型は決めない
        p.declared.borrow_mut()[index].diverges = ty == Type::Never;
        type_inference_both(p, &obj.borrow().ty, &rty);
        let (var_ty, rty) = (obj.borrow().ty.get_type(), rty.get_type());
        if expect != Type::Unknown && var_ty.has_unknown() && !var_ty.accepts(&rty) {
            e0012(p.at(token), &var_ty, &rty);
            return Err(());
        }
    }
    st.borrow_mut().push(obj);
    Ok(ty.without_value())
}

/// `std::ops`の`Range`か`RangeInclusive`の値になる、`a..b`と`a..=b`
pub(super) fn typing_range(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    begin: Node,
    end: Node,
    is_inclusive: bool,
    callee: &CalleeCell,
) -> Result<RRType> {
    let name = if is_inclusive {
        "range::inclusive"
    } else {
        "range::exclusive"
    };
    let candidate = p.runtime_callee(name, vec![RRType::new(Type::Unknown)]);
    let func = callee
        .borrow_mut()
        .insert(typing_args(
            token,
            st,
            p,
            "..",
            vec![candidate],
            vec![begin, end],
        )?)
        .clone();
    Ok(func.result_type())
}

pub(super) fn typing_variable(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    obj: &RefCell<Object>,
) -> Result<RRType> {
    // クロージャが参照する変数は、シンボルテーブルにはない
    if obj.borrow().cell.is_none() && !st.borrow().contains(&obj.borrow().name) {
        e0007(p.at(token), &obj.borrow().name);
        return Err(());
    }
    Ok(obj.borrow().ty.clone())
}

/// `Vec`の要素の型を返す
pub(super) fn typing_array_ref(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    expr: Node,
    idx: Node,
) -> Result<RRType> {
    let ty = typing(expr, st, p, Access::Receiver)?
        .get_type()
        .auto_deref();

    let idx_token = idx.token;
    let idx_ty = typing(idx, st, p, Access::Value)?;
    type_inference(p, &RRType::new(Type::Numeric(Numeric::I32)), &idx_ty);
    if !Type::Numeric(Numeric::I32).accepts(&idx_ty.get_type()) {
        e0012(
            p.at(idx_token),
            &Type::Numeric(Numeric::I32),
            &idx_ty.get_type(),
        );
        return Err(());
    }

    match ty {
        Type::Vec(ty) => Ok(ty),
        ty => {
            check_known(p.at(token), &ty)?;
            e0000(
                p.at(token),
                &format!("cannot index into a value of type `{ty}`"),
            );
            Err(())
        }
    }
}

pub(super) fn typing_path(
    token: &[Token],
    p: &Program,
    path: &Path,
    value: &RefCell<Option<PathValue>>,
) -> Result<RRType> {
    let at = p.at(token);
    let def = p
        .resolve(path, NameKind::Value)
        .map_err(|e| e.report(at, |at, _| e0007(at, path.name())))?;
    if matches!(def, Def::Variant(..) | Def::StaticField(_))
        && let Some(generics) = path.generics_from_end(0)
    {
        e0000(at, &wrong_arity(path.name(), &[0], generics.len()));
        return Err(());
    }
    let (found, ty) = match def {
        Def::Variant(ed, field) => {
            let ty = RRType::new(ed.ty());
            (PathValue::Variant(ed, field), ty)
        }
        Def::Constructor(cl, index)
            if cl.borrow().variants.as_ref().unwrap()[index].delimiter
                != Some(Delimiter::Parenthesis) =>
        {
            let constructor = find_constructor(at, path, &Def::Constructor(cl, index), None)?;
            let ty = constructor.rettype.clone();
            (PathValue::Constructor(constructor), ty)
        }
        Def::StaticField(field) => {
            let args = Program::owner_args(path, &field.owner);
            let field = field.instantiate(&args);
            let ty = field.ty.clone();
            (PathValue::StaticField(field), ty)
        }
        def => {
            if let Def::Constructor(..) = def {
                find_constructor(at, path, &def, Some(Delimiter::Parenthesis))?;
            }
            let func = function_value(p, path, &def)
                .ok_or_else(|| e0007(at, path.name()))?
                .map_err(|kind| {
                    e0000(
                        at,
                        &format!("cannot use the {kind} `{}` as a value", path.name()),
                    );
                    at.help(&format!(
                        "call it in a closure, such as `|x| {}(x)`",
                        path.segments.join("::")
                    ));
                })?;
            // `enum`の値の後ろに書いた型引数は、型のものなので、`function_value`で使っている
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
            let ty = RRType::new(Type::Closure(
                func.params.iter().map(copy).collect(),
                copy(&func.rettype),
            ));
            p.callables.borrow_mut().push(Callable {
                ty: ty.clone(),
                is_function: true,
                token: token.to_vec(),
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
        .any(|ty| matches!(ty.get_type(), Type::Array(_)))
    {
        Err("function with an array")
    } else if candidates[0]
        .params
        .iter()
        .chain([&candidates[0].rettype])
        .any(|ty| matches!(ty.get_type(), Type::Action(_)))
    {
        Err("function with `System.Action`")
    } else if candidates[0].params.len() > MAX_FN_PARAMS {
        Err("function with too many parameters")
    } else {
        Ok(candidates.remove(0))
    })
}
