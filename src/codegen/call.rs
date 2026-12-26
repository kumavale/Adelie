//! 関数の呼び出しとクロージャ

use crate::analysis::typing::closure::{
    closure_returns_unit, delegate_returns_value, delegate_signature,
};
use crate::analysis::typing::infer::is_same_in_il;
use crate::codegen::builtin::push_il_location;
use crate::codegen::check::{check_callee, check_type};
use crate::codegen::literal::{gen_il_box, gen_il_vec};
use crate::codegen::unit::{push_il_adapt, push_il_drop_unit, void_or_unit_fn};
use crate::codegen::variable::{il_captured, push_il_load_cell, push_il_load_indirect};
use crate::codegen::{gen_il_operand, gen_il_receiver, gen_il_reference};
use crate::error::{Location, Result, e0000, e0012};
use crate::program::Program;
use crate::program::callee::{Callee, DELEGATE_METHOD, Variadic};
use crate::program::class::{ClassKind, LangType};
use crate::program::il_types::{il_type_args, il_types};
use crate::program::traits::{interface_args, to_il_trait_type};
use crate::program::types::{Numeric, RRType, Type};
use crate::syntax::ast::{Access, Node};
use crate::syntax::token::Token;

/// `param_ty`型の引数を1つ積む。`stacked`は、それより前に積んだ値の数
pub(super) fn gen_il_arg(p: &Program, arg: Node, param_ty: &Type, stacked: usize) -> Result<()> {
    let token = arg.token;
    let arg_ty = gen_il_operand(arg, p, stacked)?.get_type();
    if p.conversion(&arg_ty, param_ty).is_some() {
        push_il_conversion(p, &arg_ty, param_ty);
    } else {
        e0012(p.at(token), param_ty, &arg_ty);
        if matches!(arg_ty, Type::Fn(..)) && delegate_signature(p, param_ty).is_ok() {
            p.at(token).help("call it in a closure, such as `|x| f(x)`");
        }
    }
    Ok(())
}

/// 引数を積む。`token`は呼び出す場所で、`stacked`は、引数より前に積んだ値の数
fn gen_il_args(
    token: &[Token],
    p: &Program,
    callee: &Callee,
    args: Vec<Node>,
    stacked: usize,
) -> Result<()> {
    let (begin, elem_ty) = callee
        .expanded()
        .unwrap_or((args.len(), RRType::new(Type::Unit)));
    let mut args = args.into_iter();
    for (i, (arg, param)) in args.by_ref().take(begin).zip(&callee.params).enumerate() {
        gen_il_arg(p, arg, &param.get_type(), stacked + i)?;
    }
    if callee.variadic == Variadic::Expanded {
        let elem_il = elem_ty.to_ilstr();
        p.push_il_text(format!("ldc.i4 {}", args.len()));
        p.push_il_text(format!("newarr {elem_il}"));
        for (i, arg) in args.enumerate() {
            p.push_il_text("dup");
            p.push_il_text(format!("ldc.i4 {i}"));
            // 配列、`dup`した配列、添字
            gen_il_arg(p, arg, &elem_ty.get_type(), stacked + begin + 3)?;
            p.push_il_text(format!("stelem {elem_il}"));
        }
    }
    if callee.takes_location {
        push_il_location(p, token);
    }
    Ok(())
}

/// スタックにある`from`型の値を、`to`型に変換する。`Program::conversion`で、変換できることを確認しておく必要がある
fn push_il_conversion(p: &Program, from: &Type, to: &Type) {
    match (from, to) {
        (Type::Ptr(from), Type::Class(..) | Type::Array(_)) => {
            push_il_load_indirect(p, &from.get_type());
            push_il_conversion(p, &from.get_type(), to);
        }
        (Type::Vec(_), Type::Array(_)) => p.push_il_text(format!(
            "callvirt instance !0[] {}::ToArray()",
            from.to_ilstr()
        )),
        (_, Type::Action(params)) => push_il_adapt(p, false, params, to),
        (_, Type::Class(kind, Some(_), ..))
            if *kind != ClassKind::Struct && from.may_be_valuetype() =>
        {
            p.push_il_text(format!("box {}", from.to_ilstr()));
        }
        _ => (),
    }
}

/// 戻らない関数を呼び出した後で、後ろに進まないことをILでも表す
pub fn push_il_unreachable(p: &Program) {
    p.push_il_insts(&["ldnull", "throw"]);
}

/// 呼び出した関数の戻り値を、`Callee::result_type`に変換する。`returns_value`は、スタックに戻り値が残っているか
pub fn gen_il_result(p: &Program, callee: &Callee, returns_value: bool) -> RRType {
    let ty = callee.result_type();
    if ty.get_type() == Type::Never {
        push_il_unreachable(p);
    }
    if matches!(callee.rettype.get_type(), Type::Array(_)) {
        let params = "class [System.Runtime]System.Collections.Generic.IEnumerable`1<!0>";
        p.push_il_text(format!(
            "newobj instance void {}::.ctor({params})",
            ty.to_ilstr()
        ));
    }
    if let Type::Action(params) = callee.rettype.get_type() {
        push_il_adapt(p, true, &params, &ty.get_type());
    }
    if returns_value {
        push_il_drop_unit(p, &ty);
    }
    ty
}

/// 関数や、型に属する関数の呼び出し
pub(super) fn gen_il_call(
    token: &[Token],
    p: &Program,
    mut callee: Callee,
    mut args: Vec<Node>,
) -> Result<RRType> {
    match callee.lang {
        Some(LangType::Box) => return gen_il_box(p, args.remove(0)),
        Some(LangType::Vec) => return gen_il_vec(token, p, callee.rettype),
        None => (),
    }
    if !callee.is_static {
        // `A::f(&a, ..)`は`a.f(..)`と同じ
        let receiver = args.remove(0);
        let name = callee.name.clone();
        return gen_il_method(token, p, receiver, &name, Some(callee), args);
    }
    check_callee(p.at(token), p, &mut callee)?;
    gen_il_args(token, p, &callee, args, 0)?;
    if callee.is_ctor {
        let owner = callee.owner.as_ref().unwrap().to_il_owner();
        p.push_il_text(format!(
            "newobj instance void {owner}::'{}'({})",
            callee.name,
            callee.to_il_params()
        ));
    } else {
        push_il_static(p, "call", &callee);
    }
    Ok(gen_il_result(p, &callee, callee.returns_value()))
}

/// 標準ライブラリの`rt`にある関数を呼び出す。`type_args`は、関数の型引数
pub fn push_il_call_runtime(
    at: Location,
    p: &Program,
    name: &str,
    type_args: &[&Type],
) -> Result<()> {
    let type_args = type_args
        .iter()
        .map(|ty| RRType::new((*ty).clone()))
        .collect();
    let mut callee = p.runtime_callee(name, type_args);
    check_callee(at, p, &mut callee)?;
    push_il_static(p, "call", &callee);
    Ok(())
}

/// スタックにあるフィールドの値から、`enum`の`ty`型の、`name`という名前の値を作る
pub fn push_il_constructor(at: Location, p: &Program, ty: &Type, name: &str) -> Result<()> {
    let mut callee = p.variant_constructor(ty, name);
    check_callee(at, p, &mut callee)?;
    push_il_static(p, "call", &callee);
    Ok(())
}

/// スタックにある引数で、トレイトの関数を呼び出す。戻り値の型を返す
pub fn push_il_trait_fn(at: Location, p: &Program, mut callee: Callee) -> Result<RRType> {
    check_callee(at, p, &mut callee)?;
    push_il_static(p, "call", &callee);
    Ok(callee.result_type())
}

/// 型に属さない関数か、`self`を参照で受け取らない関数か、トレイトの関数を指定する、`call`か`ldftn`
pub(super) fn push_il_static(p: &Program, inst: &str, callee: &Callee) {
    let type_args = callee.to_il_type_args();
    if let Some(of_trait) = &callee.of_trait {
        let declared = callee.declared.as_ref().unwrap();
        let trait_args = callee.trait_args();
        let tr = p.find_trait(of_trait).unwrap();
        if let Some(func) = tr.find_fn(&callee.name).filter(|func| func.is_final) {
            // 本体を、インターフェイスを通さずに、直接呼び出す
            p.reach_final(&tr, &func);
            let self_ty = RRType::new(Type::Param(func.generics[0].clone())).to_declared();
            let receiver = (!callee.is_static).then(|| {
                if callee.self_value.is_some() {
                    self_ty.clone()
                } else {
                    RRType::new(Type::Ptr(self_ty))
                }
            });
            let location = callee.takes_location.then(|| RRType::new(Type::String));
            let params = receiver
                .into_iter()
                .chain(declared.params.iter().cloned())
                .chain(location)
                .collect::<Vec<_>>();
            let type_args = il_type_args(&[&callee.type_args[..], &callee.witnesses].concat());
            let name = tr.il_default_name(&callee.name);
            return p.push_il_text(format!(
                "{inst} {} '{}'::'{name}'{type_args}({})",
                callee.to_il_rettype(),
                p.name,
                il_types(&params)
            ));
        }
        let interface_args = interface_args(trait_args.len());
        let convert = |ty: &RRType| to_il_trait_type(ty, &interface_args);
        let receiver = (!callee.is_static).then(|| match callee.self_value {
            Some(_) => interface_args[0].clone(),
            None => RRType::new(Type::Ptr(interface_args[0].clone())),
        });
        let params = receiver
            .into_iter()
            .chain(declared.params.iter().map(convert))
            .collect::<Vec<_>>();
        let rettype = convert(&declared.rettype).get_type().to_il_rettype();
        let owner = p.il_interface(&RRType::new(of_trait.clone()), trait_args);
        p.push_il_text(format!("constrained. {}", callee.witnesses[0].to_ilstr()));
        p.push_il_text(format!(
            "{inst} {rettype} {owner}::'{}'{type_args}({})",
            callee.name,
            il_types(&params)
        ));
        return;
    }
    let owner = callee.owner.as_ref().filter(|_| !callee.is_extension);
    let owner = owner.map_or_else(|| format!("'{}'", p.name), |owner| owner.to_il_owner());
    p.push_il_text(format!(
        "{inst} {} {owner}::'{}'{type_args}({})",
        callee.to_il_rettype(),
        callee.name,
        callee.to_il_params()
    ));
}

/// `receiver`型の値で呼び出すメソッド。
/// リテラルの型は、メソッドを探した後で決まることがある。仮引数と戻り値の型は、リテラルと一緒に決まっている
fn decide_method(p: &Program, receiver: &Type, callee: Callee) -> Callee {
    if !callee.is_extension || callee.owner.as_ref() == Some(receiver) {
        return callee;
    }
    // ILでの名前は、`型の名前.メソッドの名前`になっている
    let ident = callee.name.rsplit('.').next().unwrap();
    let Callee {
        owner,
        name,
        self_value,
        ..
    } = p.find_own_method(receiver, ident).unwrap();
    Callee {
        owner,
        name,
        self_value,
        ..callee
    }
}

/// `&`のない`self`を受け取るメソッドの呼び出し
fn gen_il_value_method(
    token: &[Token],
    p: &Program,
    expr: Node,
    callee: Callee,
    args: Vec<Node>,
) -> Result<RRType> {
    let ty = gen_il_receiver(expr, p)?;
    if Access::Receiver.needs_address(&ty) {
        push_il_load_indirect(p, &ty);
    }
    if callee.borrows_self
        && let item_ty = callee.type_args[0].get_type()
        && !p.is_copy(&item_ty)
    {
        e0000(
            p.at(token),
            &format!(
                "cannot use `iter` for `{ty}`, because it copies the items, but `{item_ty}` does not implement `Copy`"
            ),
        );
        p.at(token).help("use `for x in &v` to get the references to the items, `v.into_iter()` to move them, or `v.clone().into_iter()` to clone them");
        return Err(());
    }
    let mut callee = decide_method(p, &ty, callee);
    check_callee(p.at(token), p, &mut callee)?;
    gen_il_args(token, p, &callee, args, 1)?;
    push_il_static(p, "call", &callee);
    Ok(gen_il_result(p, &callee, callee.returns_value()))
}

pub(super) fn gen_il_method(
    token: &[Token],
    p: &Program,
    expr: Node,
    ident: &str,
    callee: Option<Callee>,
    args: Vec<Node>,
) -> Result<RRType> {
    if let Some(callee) = callee.clone().filter(|callee| callee.self_value.is_some()) {
        return gen_il_value_method(token, p, expr, callee, args);
    }
    if let Some(mut callee) = callee.clone().filter(|callee| callee.of_trait.is_some()) {
        gen_il_reference(expr, p)?;
        check_callee(p.at(token), p, &mut callee)?;
        gen_il_args(token, p, &callee, args, 1)?;
        push_il_static(p, "call", &callee);
        return Ok(gen_il_result(p, &callee, callee.returns_value()));
    }
    let parent_ty = gen_il_receiver(expr, p)?;
    if let Some(callee) = callee {
        if callee.owner.is_none() {
            return gen_il_invoke(token, p, &parent_ty, &callee, args);
        }
        let mut callee = decide_method(p, &parent_ty, callee);
        check_callee(p.at(token), p, &mut callee)?;
        gen_il_args(token, p, &callee, args, 1)?;
        let owner = callee.owner.as_ref().unwrap();
        let type_args = callee.to_il_type_args();
        if callee.is_extension {
            let params = [owner.to_il_self(), callee.to_il_params()]
                .join(if callee.params.is_empty() { "" } else { ", " });
            p.push_il_text(format!(
                "call {} '{}'::'{}'{type_args}({params})",
                callee.to_il_rettype(),
                p.name,
                callee.name
            ));
            return Ok(gen_il_result(p, &callee, callee.returns_value()));
        }
        let inst = if !owner.is_foreign() || parent_ty.is_valuetype() && owner.accepts(&parent_ty) {
            "call"
        } else {
            if parent_ty.may_be_valuetype() {
                // 継承元の型にある関数を、値型の値のアドレスで呼び出す
                p.push_il_text(format!("constrained. {}", parent_ty.to_ilstr()));
            }
            "callvirt"
        };
        let (rettype, params) = (callee.to_il_rettype(), callee.to_il_params());
        p.push_il_text(format!(
            "{inst} instance {rettype} {}::'{ident}'{type_args}({params})",
            owner.to_il_owner()
        ));
        return Ok(gen_il_result(p, &callee, callee.returns_value()));
    }
    match &parent_ty {
        // 型引数を受け取る型のメソッドは、まだ標準ライブラリに書けない
        Type::Vec(_) if ident == "len" => {
            p.push_il_text(format!(
                "call instance int32 {}::get_Count()",
                parent_ty.to_ilstr()
            ));
            Ok(RRType::new(Type::Numeric(Numeric::I32)))
        }
        Type::Vec(ty) if ident == "push" => {
            let arg = args.into_iter().next().unwrap();
            let token = arg.token;
            let arg_ty = gen_il_operand(arg, p, 1)?;
            check_type(p.at(token), &ty.get_type(), &arg_ty.get_type());
            p.push_il_text(format!(
                "call instance void {}::Add(!0)",
                parent_ty.to_ilstr()
            ));
            Ok(RRType::new(Type::Unit))
        }
        Type::Vec(ty) if ident == "pop" => {
            push_il_call_runtime(p.at(token), p, "vec::pop", &[&ty.get_type()])?;
            Ok(p.runtime_callee("vec::pop", vec![ty.clone()]).rettype)
        }
        ty => {
            e0000(
                p.at(token),
                &format!("[compiler unimplemented!()] methods of type `{ty}`"),
            );
            Err(())
        }
    }
}

/// スタックにある、`delegate`型のデリゲートの呼び出し。
/// 呼び出す式の型検査をした後で、デリゲートの型が決まることもあるので、`callee`では表せない
fn gen_il_invoke(
    token: &[Token],
    p: &Program,
    delegate: &Type,
    callee: &Callee,
    args: Vec<Node>,
) -> Result<RRType> {
    gen_il_args(token, p, callee, args, 1)?;
    let (rettype, params) = delegate
        .fn_signature()
        .or_else(|| {
            let signature = delegate_signature(p, delegate).ok()?;
            Some((signature.to_il_rettype(), signature.to_il_params()))
        })
        .ok_or(())?;
    p.push_il_text(format!(
        "callvirt instance {rettype} {}::'{DELEGATE_METHOD}'({params})",
        delegate.to_il_owner()
    ));
    Ok(gen_il_result(
        p,
        callee,
        delegate_returns_value(p, delegate),
    ))
}

/// スタックにあるインスタンスと関数から、`ty`型のデリゲートを作る。
/// `rettype`は、関数の戻り値の型。`returns_value`は、関数を呼び出した後で、スタックに戻り値が残るか
pub(super) fn push_il_new_delegate(
    at: Location,
    p: &Program,
    ty: &Type,
    rettype: &Type,
    returns_value: bool,
) -> Result<()> {
    // 仮引数の型は、型検査で確認している
    let signature = delegate_signature(p, ty).map_err(|_| ())?;
    let expect = signature.rettype.get_type();
    if !is_same_in_il(&expect, rettype) && (&expect, rettype) != (&Type::Unit, &Type::Never) {
        report_result_type(at, &expect, rettype);
    }
    let is_same = returns_value == delegate_returns_value(p, ty);
    let own_ty = if is_same {
        ty.clone()
    } else {
        void_or_unit_fn(signature.params.clone(), returns_value)
    };
    p.push_il_text(format!(
        "newobj instance void {}::.ctor(object, native int)",
        own_ty.to_il_owner()
    ));
    if !is_same {
        push_il_adapt(p, !returns_value, &signature.params, ty);
    }
    Ok(())
}

/// クロージャの戻り値の型が、`expect`と違うことを報告する
pub fn report_result_type(at: Location, expect: &Type, actual: &Type) {
    e0012(at, expect, actual);
    if *expect == Type::Unit {
        at.help("add `;` to discard the value: `|x| { f(x); }`");
    }
}

/// クロージャのクラスのインスタンスを作って、参照する変数を渡す
pub(super) fn gen_il_lambda(p: &Program, name: &str) -> Result<RRType> {
    let closure = p.find_closure(name);
    p.push_il_text(format!(
        "newobj instance void {}::.ctor()",
        closure.to_il_owner()
    ));
    for capture in &closure.captures {
        let obj = capture.obj.borrow();
        p.push_il_text("dup");
        push_il_load_cell(p, &obj);
        p.push_il_text(format!("stfld {}", il_captured(&closure, &obj)));
    }
    let params = closure
        .func
        .params()
        .iter()
        .map(|param| closure.to_declared(&param.borrow().ty))
        .collect::<Vec<_>>();
    let rettype = closure.func.rettype.get_type();
    let returns_unit = closure_returns_unit(p, &closure);
    let il_rettype = if returns_unit {
        rettype.to_ilstr()
    } else {
        closure
            .to_declared(&closure.func.rettype)
            .get_type()
            .to_il_rettype()
    };
    p.push_il_text(format!(
        "ldftn instance {il_rettype} {}::'invoke'({})",
        closure.to_il_owner(),
        il_types(&params)
    ));
    push_il_new_delegate(
        p.at(closure.func.result_token()),
        p,
        &closure.ty.get_type(),
        &rettype,
        returns_unit || rettype.has_value(),
    )?;
    let ty = closure.ty.clone();
    p.created_closures.borrow_mut().push(closure);
    Ok(ty)
}
