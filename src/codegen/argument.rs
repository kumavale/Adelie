//! 関数に渡す引数

use crate::analysis::typing::closure::delegate_signature;
use crate::codegen::builtin::push_il_location;
use crate::codegen::call::{check_foreign, push_il_call_runtime, push_il_conversion};
use crate::codegen::check::push_il_checked;
use crate::codegen::constant::gen_il_constant;
use crate::codegen::drops::Operands;
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::operator::{box_content, new_box};
use crate::codegen::reference::push_il_target;
use crate::codegen::variable::library_constant_inst;
use crate::codegen::{gen_il_operand, gen_il_stacked};
use crate::error::{Result, mismatched_types};
use crate::program::Program;
use crate::program::argument::{Arrangement, DefaultValue};
use crate::program::callee::{Callee, Variadic};
use crate::program::types::{FnKind, RRType, RefKind, Type};
use crate::syntax::ast::{Access, Node, NodeKind, UnaryOpKind};
use crate::syntax::token::Token;

/// 参照の式の、参照先のアドレスを積む。参照の型を返す
fn gen_il_address(arg: Node, p: &Program, stacked: usize) -> Result<Type> {
    if arg.is_place() {
        return Ok(gen_il_stacked(arg, p, stacked, Access::Reference)?.get_type());
    }
    match arg.kind {
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref(kind),
            expr,
        } if !expr.holds_address() && !expr.is_slicing() => {
            let ty = gen_il_stacked(*expr, p, stacked, Access::Address)?;
            Ok(match ty.get_type() {
                Type::Never => Type::Never,
                _ => Type::Ptr(kind, ty),
            })
        }
        _ => {
            let ty = gen_il_operand(arg, p, stacked)?.get_type();
            if let Type::Ptr(kind @ RefKind::Shared, target) = &ty {
                // 関数の戻り値などの場合。参照の値は変数に入っていないので、参照先のアドレスを得るために、`Box`に入れる
                let boxed = Type::Box(RRType::new(ty.clone()));
                p.push_il(new_box(&boxed));
                p.push_il(Inst::Ldflda(box_content(&boxed)));
                push_il_target(p, *kind, target);
            }
            Ok(ty)
        }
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
    let takes_address = callee.takes_address(param_ty);
    let mut arg_ty = if takes_address {
        gen_il_address(arg, p, stacked)?
    } else {
        gen_il_operand(arg, p, stacked)?.get_type()
    };
    if arg_ty.erased_as(param_ty).is_some() {
        arg_ty = push_il_checked(p, token, param_ty, &arg_ty);
    }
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
        if !takes_address {
            push_il_conversion(p, &arg_ty, param_ty);
        }
    } else {
        mismatched_types(p.at(token), param_ty, &arg_ty);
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

/// 引数を積む。`token`は呼び出す場所で、`stacked`は、引数より前に積んだ値の数
pub(super) fn gen_il_args(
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
    if let Some(arrangement) = &callee.arrangement {
        return gen_il_arranged(token, p, callee, arrangement, args, stacked);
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
        push_il_items(p, callee, &elem_ty, args.len());
        if callee.variadic_item().is_some() {
            let vec = Type::Vec(elem_ty.clone()).to_ilstr();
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

/// 引数に名前を書いた場合と、省略した場合の引数を積む
fn gen_il_arranged(
    token: &[Token],
    p: &Program,
    callee: &Callee,
    arrangement: &Arrangement,
    args: Vec<Node>,
    mut stacked: usize,
) -> Result<()> {
    let Arrangement {
        sources,
        temporaries,
    } = arrangement;
    let mut operands = Operands::new(&args, 0);
    let param_ty = |index: usize| callee.params[index].get_type();
    if !temporaries.is_empty() {
        // 書いた順番に計算してから、仮引数の順番に積む
        for (i, (arg, name)) in args.into_iter().zip(temporaries).enumerate() {
            let ty = param_ty(arrangement.target(i).unwrap());
            gen_il_arg(p, callee, arg, &ty, stacked, &mut operands)?;
            p.push_il(Inst::Stloc(name.clone()));
        }
        operands.finish(p);
        for (index, source) in sources.iter().enumerate() {
            match source {
                Some(i) => p.push_il(Inst::Ldloc(temporaries[*i].clone())),
                None => push_il_omitted(token, p, callee, index)?,
            }
        }
        return Ok(());
    }
    let mut args = args.into_iter();
    for (index, source) in sources.iter().enumerate() {
        if source.is_some() {
            let arg = args.next().unwrap();
            gen_il_arg(p, callee, arg, &param_ty(index), stacked, &mut operands)?;
        } else {
            push_il_omitted(token, p, callee, index)?;
        }
        stacked += 1;
    }
    operands.finish(p);
    Ok(())
}

/// 省略した、`index`番目の仮引数の引数を積む。`token`は呼び出す場所
fn push_il_omitted(token: &[Token], p: &Program, callee: &Callee, index: usize) -> Result<()> {
    if let Some((begin, item_ty)) = callee.expanded()
        && begin == index
    {
        push_il_items(p, callee, &item_ty, 0);
        return Ok(());
    }
    match callee.decls[index].default.as_ref().unwrap() {
        DefaultValue::Constant { module, name } => {
            let constant = p.default_constant(module, name).ok_or(())?;
            gen_il_constant(token, p, &constant, Access::Value, false)?;
        }
        DefaultValue::Library(constant) => p.push_il(library_constant_inst(constant)),
        DefaultValue::Zero => match callee.params[index].get_type() {
            ty if ty.may_be_valuetype() => push_il_call_runtime(p.at(token), p, "zeroed", &[&ty])?,
            _ => p.push_il(Inst::Ldnull),
        },
    }
    Ok(())
}

/// 可変長引数で受け取る、`count`個の要素を入れる配列か`Vec`を積む
fn push_il_items(p: &Program, callee: &Callee, item_ty: &RRType, count: usize) {
    p.push_il(Inst::LdcI4(count as i32));
    p.push_il(if callee.variadic_item().is_some() {
        let vec = Type::Vec(item_ty.clone()).to_ilstr();
        Inst::Newobj(IlMethod::constructor(&vec, &["int32"]))
    } else {
        Inst::Newarr(item_ty.to_ilstr())
    });
}
