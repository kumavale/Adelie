//! 関数の呼び出しとクロージャ

use crate::analysis::typing::closure::{
    closure_returns_unit, delegate_returns_value, delegate_signature,
};
use crate::analysis::typing::infer::returns_same;
use crate::codegen::builtin::push_il_location;
use crate::codegen::check::{
    check_callee, check_copied, check_dropped, check_duplicated, check_type,
};
use crate::codegen::drops::Operands;
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::literal::{gen_il_box, gen_il_vec};
use crate::codegen::operator::box_content;
use crate::codegen::unit::{new_delegate, push_il_adapt, push_il_drop_unit, void_or_unit_fn};
use crate::codegen::variable::{
    il_captured, push_il_len, push_il_load_cell, push_il_load_indirect,
};
use crate::codegen::{drops, gen_il_operand, gen_il_receiver, gen_il_reference};
use crate::error::{Location, Result, e0000, e0012, e0014};
use crate::program::Program;
use crate::program::callee::{Callee, DELEGATE_METHOD, Variadic};
use crate::program::class::{ClassKind, LangType};
use crate::program::il_types::{STATIC_CLASS, il_type_args, il_types};
use crate::program::member::VEC_METHODS;
use crate::program::traits::{StdTrait, interface_args, to_il_trait_type};
use crate::program::types::{FnKind, Numeric, RRType, RefKind, Type};
use crate::syntax::ast::{Access, Node};
use crate::syntax::token::Token;

/// .NETに渡した`ty`型の値は、いつ使い終わるのか分からないので、`Drop`を呼び出せない。
/// `IEnumerable<T>`などの`to`型に変換すると、中の値を何度も取り出せる
pub(super) fn check_foreign(p: &Program, token: &[Token], ty: &Type, to: &Type) {
    let checked = check_dropped(
        p.at(token),
        p,
        ty,
        &format!("pass a value of type `{ty}` to .NET"),
        |method| format!("its `{method}` would not be called"),
        "pass a reference to it, or only the values that .NET needs",
    );
    let items = match to {
        Type::Class(_, Some(_), .., args) => args.clone(),
        Type::ForeignArray(item) => vec![item.clone()],
        _ => return,
    };
    for item in items.iter().filter(|_| checked.is_ok() && ty != to) {
        let action = format!("convert `{ty}` to `{to}`");
        let help = format!(
            "use a value of the type `&Vec<{}>`, or a `for` loop",
            item.get_type()
        );
        if check_duplicated(p.at(token), p, &item.get_type(), &action, &help).is_err() {
            return;
        }
    }
}

/// `Vec`や配列の値を、`Drop`を呼び出さずに取り除いたり、複製したりする、.NETのメソッドは使えない
fn check_items(p: &Program, token: &[Token], container: &Type, ident: &str) {
    let Some(item) = container.element() else {
        return;
    };
    let is_allowed = matches!(
        ident,
        "Add"
            | "Insert"
            | "Reverse"
            | "get_Count"
            | "get_Length"
            | "get_Capacity"
            | "set_Capacity"
            | "EnsureCapacity"
            | "TrimExcess"
            | "GetHashCode"
            | "GetType"
            | "ToString"
    );
    if is_allowed {
        return;
    }
    let action = format!("call the .NET method `{ident}` of `{container}`");
    let checked = check_dropped(
        p.at(token),
        p,
        container,
        &action,
        |method| format!("it does not call `{method}` of the items"),
        "use `remove`, `truncate`, `clear` or a `for` loop",
    );
    let is_removed = matches!(ident, "Clear" | "RemoveAt" | "RemoveRange");
    if checked.is_ok() && !is_removed {
        let help = "use the methods of `Vec`, such as `retain` and `sort_by`, or a `for` loop";
        let _ = check_duplicated(p.at(token), p, &item.get_type(), &action, help);
    }
}

/// `callee`の、`param_ty`型の引数を1つ積む。`stacked`は、それより前に積んだ値の数
pub(super) fn gen_il_arg(
    p: &Program,
    callee: &Callee,
    arg: Node,
    param_ty: &Type,
    stacked: usize,
    operands: &mut Operands,
) -> Result<()> {
    let token = arg.token;
    let arg_ty = gen_il_operand(arg, p, stacked)?.get_type();
    operands.push(p, &arg_ty);
    let passed_ty = callee
        .passed_type(param_ty, &RRType::new(arg_ty.clone()))
        .get_type();
    if p.conversion(&passed_ty, param_ty).is_some() {
        let is_foreign = matches!(callee.owner, Some(Type::Class(_, Some(_), ..)));
        if is_foreign
            || matches!(
                param_ty,
                Type::Class(_, Some(_), ..) | Type::ForeignArray(_)
            )
        {
            check_foreign(p, token, &passed_ty, param_ty);
        }
        push_il_conversion(p, &arg_ty, param_ty);
    } else {
        e0012(p.at(token), param_ty, &arg_ty);
        if matches!(arg_ty, Type::Fn(..))
            && !matches!(
                param_ty,
                Type::Fn(FnKind::Send, ..) | Type::Action(FnKind::Send, _)
            )
            && delegate_signature(p, param_ty).is_ok()
        {
            p.at(token).help("call it in a closure, such as `|x| f(x)`");
        }
    }
    Ok(())
}

/// `drop`は、値を使い終わった時にだけ呼び出せる
fn check_explicit_drop(p: &Program, token: &[Token], callee: &Callee) -> Result<()> {
    if callee.of_trait != Some(StdTrait::Drop.ty()) {
        return Ok(());
    }
    e0000(
        p.at(token),
        "cannot call `drop` of the trait `Drop` directly",
    );
    p.at(token)
        .help("it is called automatically. Use the function `drop(x)` to drop the value earlier");
    Err(())
}

/// 引数を積む。`token`は呼び出す場所で、`stacked`は、引数より前に積んだ値の数
fn gen_il_args(
    token: &[Token],
    p: &Program,
    callee: &Callee,
    args: Vec<Node>,
    mut stacked: usize,
) -> Result<()> {
    if callee.takes_location {
        push_il_location(p, token);
        stacked += 1;
    }
    let (begin, elem_ty) = callee
        .expanded()
        .unwrap_or((args.len(), RRType::new(Type::Unit)));
    let mut operands = Operands::new(&args, 0);
    let mut args = args.into_iter();
    for (i, (arg, param)) in args.by_ref().take(begin).zip(&callee.params).enumerate() {
        gen_il_arg(
            p,
            callee,
            arg,
            &param.get_type(),
            stacked + i,
            &mut operands,
        )?;
    }
    if callee.variadic == Variadic::Expanded {
        p.push_il(Inst::LdcI4(args.len() as i32));
        if callee.variadic_item().is_some() {
            let vec = Type::Vec(elem_ty.clone()).to_ilstr();
            p.push_il(Inst::Newobj(IlMethod::constructor(&vec, &["int32"])));
            for arg in args {
                p.push_il(Inst::Dup);
                gen_il_arg(
                    p,
                    callee,
                    arg,
                    &elem_ty.get_type(),
                    stacked + begin + 2,
                    &mut operands,
                )?;
                p.push_il(Inst::Callvirt(IlMethod::instance(
                    "void",
                    &vec,
                    "Add",
                    &["!0"],
                )));
            }
        } else {
            let elem_il = elem_ty.to_ilstr();
            p.push_il(Inst::Newarr(elem_il.clone()));
            for (i, arg) in args.enumerate() {
                p.push_il(Inst::Dup);
                p.push_il(Inst::LdcI4(i as i32));
                // 配列、`dup`した配列、添字
                gen_il_arg(
                    p,
                    callee,
                    arg,
                    &elem_ty.get_type(),
                    stacked + begin + 3,
                    &mut operands,
                )?;
                p.push_il(Inst::Stelem(elem_il.clone()));
            }
        }
    }
    operands.finish(p);
    Ok(())
}

/// スタックにある`from`型の値を、`to`型に変換する。`Program::conversion`で、変換できることを確認しておく必要がある
pub(super) fn push_il_conversion(p: &Program, from: &Type, to: &Type) {
    match (from, to) {
        (Type::Owned(from_class), Type::Owned(to_class)) => {
            // 継承元の型の値にする
            if from_class != to_class {
                push_il_owned_content(p, from);
                push_il_new_owned(p, to);
            }
        }
        (Type::Owned(class), _) => {
            push_il_owned_content(p, from);
            push_il_conversion(p, &class.get_type(), to);
        }
        (Type::Ptr(_, from), Type::Class(..) | Type::ForeignArray(_)) => {
            push_il_load_indirect(p, &from.get_type());
            push_il_conversion(p, &from.get_type(), to);
        }
        (Type::Vec(_), Type::ForeignArray(_)) => p.push_il(Inst::Callvirt(IlMethod::instance(
            "!0[]",
            &from.to_ilstr(),
            "ToArray",
            &[],
        ))),
        (_, Type::Action(_, params)) => push_il_adapt(p, false, params, to),
        (_, Type::Class(kind, Some(_), ..))
            if *kind != ClassKind::Struct && from.may_be_valuetype() =>
        {
            p.push_il(Inst::Box(from.to_ilstr()));
        }
        _ => (),
    }
}

/// スタックにある`Type::Owned`の`ty`型の値かアドレスを、中のインスタンスに置き換える
pub(super) fn push_il_owned_content(p: &Program, ty: &Type) {
    p.push_il(Inst::Ldfld(box_content(ty)));
}

/// スタックにあるインスタンスを、それを所有する`ty`型の値にする
pub(super) fn push_il_new_owned(p: &Program, ty: &Type) {
    p.uses_drop.set(true);
    p.push_il(Inst::Newobj(IlMethod::constructor(&ty.to_ilstr(), &["!0"])));
}

/// `Shared::new(&x)`と`Shared::leak(x)`。`ty`は、所有しない型
fn gen_il_shared(p: &Program, arg: Node, ty: RRType) -> Result<RRType> {
    let arg_ty = gen_il_operand(arg, p, 0)?.get_type();
    if arg_ty == Type::Never {
        return Ok(RRType::new(Type::Never));
    }
    push_il_conversion(p, &arg_ty, &ty.get_type());
    Ok(ty)
}

/// 戻らない関数を呼び出した後で、後ろに進まないことをILでも表す
pub fn push_il_unreachable(p: &Program) {
    p.push_il_insts(&[Inst::Ldnull, Inst::Throw]);
}

/// 呼び出した関数の戻り値を、`Callee::result_type`に変換する。`returns_value`は、スタックに戻り値が残っているか
pub fn gen_il_result(p: &Program, callee: &Callee, returns_value: bool) -> RRType {
    let ty = callee.result_type();
    if ty.get_type() == Type::Never {
        push_il_unreachable(p);
    }
    if matches!(callee.rettype.get_type(), Type::ForeignArray(_)) {
        p.push_il(Inst::Newobj(IlMethod::constructor(
            &ty.to_ilstr(),
            &["class [System.Runtime]System.Collections.Generic.IEnumerable`1<!0>"],
        )));
    }
    if let Type::Action(_, params) = callee.rettype.get_type() {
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
        Some(LangType::Shared) => return gen_il_shared(p, args.remove(0), callee.rettype),
        Some(LangType::Vec) => return gen_il_vec(token, p, callee.rettype),
        None => (),
    }
    if !callee.is_static {
        // `A::f(&a, ..)`は`a.f(..)`と同じ
        let receiver = args.remove(0);
        let name = callee.name.clone();
        return gen_il_method(token, p, receiver, &name, Some(callee), args);
    }
    check_explicit_drop(p, token, &callee)?;
    check_callee(p.at(token), p, &mut callee)?;
    gen_il_args(token, p, &callee, args, 0)?;
    if let Some(ty) = zeroed_type(p, &callee) {
        push_il_call_runtime(p.at(token), p, "zeroed", &[ty])?;
    } else if callee.is_ctor {
        let owner = callee.owner.as_ref().unwrap().to_il_owner();
        p.push_il(Inst::Newobj(IlMethod {
            params: callee.to_il_params(),
            ..IlMethod::constructor(&owner, &[])
        }));
        let ty = callee.rettype.get_type();
        if matches!(ty, Type::Owned(_)) {
            push_il_new_owned(p, &ty);
        }
    } else {
        push_il_static(p, Inst::Call, &callee);
    }
    Ok(gen_il_result(p, &callee, callee.returns_value()))
}

/// `callee`が、引数のないコンストラクタを宣言していない.NETの構造体の値を、引数を書かずに作る場合は、その型
fn zeroed_type<'c>(p: &Program, callee: &'c Callee) -> Option<&'c Type> {
    let owner = callee.owner.as_ref()?;
    let is_zeroed = callee.is_ctor
        && callee.params.is_empty()
        && owner.is_valuetype()
        && callee.function.is_none()
        && !p.library().ok()?.declares_empty_constructor(owner);
    is_zeroed.then_some(owner)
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
    push_il_static(p, Inst::Call, &callee);
    Ok(())
}

/// スタックにあるフィールドの値から、`enum`の`ty`型の、`name`という名前の値を作る
pub fn push_il_constructor(at: Location, p: &Program, ty: &Type, name: &str) -> Result<()> {
    let mut callee = p.variant_constructor(ty, name);
    check_callee(at, p, &mut callee)?;
    push_il_static(p, Inst::Call, &callee);
    Ok(())
}

/// スタックにある引数で、トレイトの関数を呼び出す。戻り値の型を返す
pub fn push_il_trait_fn(at: Location, p: &Program, mut callee: Callee) -> Result<RRType> {
    check_callee(at, p, &mut callee)?;
    push_il_static(p, Inst::Call, &callee);
    Ok(callee.result_type())
}

/// 型に属さない関数か、`self`を参照で受け取らない関数か、トレイトの関数を指定する。`inst`は、`call`か`ldftn`
pub(super) fn push_il_static(p: &Program, inst: fn(IlMethod) -> Inst, callee: &Callee) {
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
                    RRType::new(Type::Ptr(RefKind::Shared, self_ty))
                }
            });
            let location = callee.takes_location.then(|| RRType::new(Type::String));
            let params = receiver
                .into_iter()
                .chain(location)
                .chain(declared.params.iter().cloned())
                .collect::<Vec<_>>();
            let type_args = il_type_args(&[&callee.type_args[..], &callee.witnesses].concat());
            return p.push_il(inst(IlMethod {
                is_instance: false,
                rettype: callee.to_il_rettype(),
                owner: format!("'{STATIC_CLASS}'"),
                name: tr.il_default_name(&callee.name),
                type_args,
                params: il_types(&params),
            }));
        }
        let interface_args = interface_args(trait_args.len());
        let convert = |ty: &RRType| to_il_trait_type(ty, &interface_args);
        let receiver = (!callee.is_static).then(|| match callee.self_value {
            Some(_) => interface_args[0].clone(),
            None => RRType::new(Type::Ptr(RefKind::Shared, interface_args[0].clone())),
        });
        let params = receiver
            .into_iter()
            .chain(declared.params.iter().map(convert))
            .collect::<Vec<_>>();
        p.push_il(Inst::Constrained(callee.witnesses[0].to_ilstr()));
        return p.push_il(inst(IlMethod {
            is_instance: false,
            rettype: convert(&declared.rettype).get_type().to_il_rettype(),
            owner: p.il_interface(&RRType::new(of_trait.clone()), trait_args),
            name: callee.name.clone(),
            type_args,
            params: il_types(&params),
        }));
    }
    let owner = callee.owner.as_ref().filter(|_| !callee.is_extension());
    let owner = match owner {
        Some(owner) => owner.to_il_owner(),
        None if callee.is_external => "[adelie_std]'std'".to_string(),
        None => format!("'{STATIC_CLASS}'"),
    };
    p.push_il(inst(IlMethod {
        is_instance: false,
        rettype: callee.to_il_rettype(),
        owner,
        name: callee.name.clone(),
        type_args,
        params: callee.to_il_params(),
    }));
}

/// `receiver`型の値で呼び出すメソッド。
/// リテラルの型は、メソッドを探した後で決まることがある。仮引数と戻り値の型は、リテラルと一緒に決まっている
fn decide_method(at: Location, p: &Program, receiver: &Type, callee: Callee) -> Result<Callee> {
    if !callee.is_extension() || callee.owner.as_ref() == Some(receiver) {
        return Ok(callee);
    }
    // ILでの名前は、`型の名前.メソッドの名前`になっている
    let ident = callee.name.rsplit('.').next().unwrap();
    // `u8`の`abs`のように、一部の型だけにないメソッドもある
    let Some(Callee {
        owner,
        name,
        self_value,
        extends,
        ..
    }) = p.find_own_method(receiver, ident)
    else {
        e0014(at, ident, &receiver.to_string());
        return Err(());
    };
    Ok(Callee {
        owner,
        name,
        self_value,
        extends,
        ..callee
    })
}

/// `&`のない`self`を受け取るメソッドの呼び出し
fn gen_il_value_method(
    token: &[Token],
    p: &Program,
    expr: Node,
    ident: &str,
    callee: Callee,
    args: Vec<Node>,
) -> Result<RRType> {
    let is_place = expr.denotes_place();
    let moved = drops::find_moved(p, &expr);
    let mut operands = Operands::new(&args, 1);
    let ty = gen_il_receiver(expr, p)?;
    if Access::Receiver.needs_address(&ty) {
        push_il_load_indirect(p, &ty);
    }
    if let Some(moved) = moved {
        drops::push_il_moved(p, moved);
        operands.push(p, &ty);
    } else if !is_place && let Some((slot, _)) = drops::take_receiver(p) {
        operands.push_owned(slot);
    }
    if callee.borrows_self
        && let item_ty = callee.type_args[0].get_type()
        && !p.is_copy(&item_ty)
    {
        let (copied, help) = match ident {
            "get" => (
                "the item",
                "check the index with `i < v.len()`, and use `&v[i]` to get the reference to the item, or `v[i].clone()` to clone it",
            ),
            _ => (
                "the items",
                "use `for x in &v` to get the references to the items, `v.into_iter()` to move them, or `v.clone().into_iter()` to clone them",
            ),
        };
        e0000(
            p.at(token),
            &format!(
                "cannot use `{ident}` for `{ty}`, because it copies {copied}, but `{item_ty}` does not implement `Copy`"
            ),
        );
        p.at(token).help(help);
        return Err(());
    }
    let mut callee = decide_method(p.at(token), p, &ty, callee)?;
    check_callee(p.at(token), p, &mut callee)?;
    gen_il_args(token, p, &callee, args, 1)?;
    operands.finish(p);
    push_il_static(p, Inst::Call, &callee);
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
        return gen_il_value_method(token, p, expr, ident, callee, args);
    }
    if let Some(mut callee) = callee.clone().filter(|callee| callee.of_trait.is_some()) {
        check_explicit_drop(p, token, &callee)?;
        gen_il_reference(expr, p)?;
        check_callee(p.at(token), p, &mut callee)?;
        gen_il_args(token, p, &callee, args, 1)?;
        push_il_static(p, Inst::Call, &callee);
        return Ok(gen_il_result(p, &callee, callee.returns_value()));
    }
    let mut parent_ty = gen_il_receiver(expr, p)?;
    if let Some(callee) = callee {
        // `Button::set_Text(&button, ..)`の場合。`button.set_Text(..)`の場合は、型検査で`*`を付けている
        if let Type::Owned(class) = &parent_ty
            && callee.is_foreign()
        {
            push_il_owned_content(p, &parent_ty);
            parent_ty = class.get_type();
        }
        if callee.owner.is_none() {
            return gen_il_invoke(token, p, &parent_ty, &callee, args);
        }
        let mut callee = decide_method(p.at(token), p, &parent_ty, callee)?;
        check_copied(p.at(token), p, &parent_ty, &callee)?;
        check_callee(p.at(token), p, &mut callee)?;
        gen_il_args(token, p, &callee, args, 1)?;
        let owner = callee.owner.as_ref().unwrap();
        if let Some(self_ty) = &callee.extends {
            p.push_il(Inst::Call(IlMethod {
                is_instance: false,
                rettype: callee.to_il_rettype(),
                owner: format!("'{STATIC_CLASS}'"),
                name: callee.name.clone(),
                type_args: callee.to_il_type_args(),
                params: [vec![self_ty.to_il_self()], callee.to_il_params()].concat(),
            }));
            return Ok(gen_il_result(p, &callee, callee.returns_value()));
        }
        check_items(p, token, &parent_ty, ident);
        let inst = if !owner.is_foreign() || parent_ty.is_valuetype() && owner.accepts(&parent_ty) {
            Inst::Call
        } else {
            if parent_ty.may_be_valuetype() {
                // 継承元の型にある関数を、値型の値のアドレスで呼び出す
                p.push_il(Inst::Constrained(parent_ty.to_ilstr()));
            }
            Inst::Callvirt
        };
        p.push_il(inst(IlMethod {
            is_instance: true,
            rettype: callee.to_il_rettype(),
            owner: owner.to_il_owner(),
            name: ident.to_string(),
            type_args: callee.to_il_type_args(),
            params: callee.to_il_params(),
        }));
        return Ok(gen_il_result(p, &callee, callee.returns_value()));
    }
    match &parent_ty {
        // 型引数を受け取る型のメソッドは、まだ標準ライブラリに書けない
        Type::Vec(_) | Type::Array(..) if ident == "len" => {
            push_il_len(p, &parent_ty);
            Ok(RRType::new(Type::Numeric(Numeric::I32)))
        }
        Type::Vec(ty) if ident == "push" => {
            let arg = args.into_iter().next().unwrap();
            let token = arg.token;
            let arg_ty = gen_il_operand(arg, p, 1)?;
            check_type(p.at(token), &ty.get_type(), &arg_ty.get_type());
            p.push_il(Inst::Call(IlMethod::instance(
                "void",
                &parent_ty.to_ilstr(),
                "Add",
                &["!0"],
            )));
            Ok(RRType::new(Type::Unit))
        }
        Type::Vec(ty) if VEC_METHODS.contains(&ident) => {
            let mut callee = p.vec_method(ident, ty);
            check_callee(p.at(token), p, &mut callee)?;
            let mut operands = Operands::new(&args, 0);
            for (i, (arg, param)) in args.into_iter().zip(&callee.params[1..]).enumerate() {
                gen_il_arg(p, &callee, arg, &param.get_type(), i + 1, &mut operands)?;
            }
            operands.finish(p);
            push_il_static(p, Inst::Call, &callee);
            Ok(gen_il_result(p, &callee, callee.returns_value()))
        }
        ty => {
            e0014(p.at(token), ident, &ty.to_string());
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
    p.push_il(Inst::Callvirt(IlMethod {
        params,
        ..IlMethod::instance(&rettype, &delegate.to_il_owner(), DELEGATE_METHOD, &[])
    }));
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
    if !returns_same(&expect, rettype) && (&expect, rettype) != (&Type::Unit, &Type::Never) {
        report_result_type(at, &expect, rettype);
    }
    let is_same = returns_value == delegate_returns_value(p, ty);
    let own_ty = if is_same {
        ty.clone()
    } else {
        void_or_unit_fn(signature.params.clone(), returns_value)
    };
    p.push_il(new_delegate(&own_ty));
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
    p.push_il(Inst::Newobj(IlMethod::constructor(
        &closure.to_il_owner(),
        &[],
    )));
    for capture in &closure.captures {
        let obj = capture.obj.borrow();
        p.push_il(Inst::Dup);
        push_il_load_cell(p, &obj);
        p.push_il(Inst::Stfld(il_captured(&closure, &obj)));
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
    p.push_il(Inst::Ldftn(IlMethod {
        params: il_types(&params),
        ..IlMethod::instance(&il_rettype, &closure.to_il_owner(), "invoke", &[])
    }));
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
