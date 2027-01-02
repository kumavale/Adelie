//! 関数の本体から、ILを生成する

mod argument;
mod builtin;
mod call;
mod check;
mod concat;
pub mod constant;
mod control;
pub mod debug;
mod downcast;
pub mod drops;
mod dyn_trait;
mod equality;
mod field;
mod for_loop;
mod glue;
pub mod il;
pub mod inst;
pub mod item;
mod literal;
mod operator;
mod pattern;
mod reference;
pub mod shared;
pub mod size;
mod stack;
pub mod trait_item;
mod try_op;
pub mod unit;
mod variable;

use crate::codegen::builtin::gen_il_builtin;
use crate::codegen::call::{gen_il_call, gen_il_lambda, gen_il_method};
use crate::codegen::constant::gen_il_constant;
use crate::codegen::control::{
    break_label, continue_label, gen_il_block, gen_il_if, gen_il_jump, gen_il_let_pattern,
    gen_il_loop, gen_il_match, gen_il_return, gen_il_semi, gen_il_while,
};
use crate::codegen::field::{gen_il_field, gen_il_struct};
use crate::codegen::for_loop::gen_il_for;
use crate::codegen::inst::Inst;
use crate::codegen::literal::{
    gen_il_array, gen_il_float, gen_il_integer, gen_il_repeat, gen_il_string, gen_il_tuple,
};
use crate::codegen::operator::{
    gen_il_assign, gen_il_binaryop, gen_il_cast, gen_il_deref, gen_il_shortcircuitop,
    gen_il_unaryop,
};
use crate::codegen::reference::{push_il_innermost, push_il_target};
use crate::codegen::size::use_type;
use crate::codegen::try_op::gen_il_try;
use crate::codegen::unit::push_il_unit;
use crate::codegen::variable::{
    gen_il_array_ref, gen_il_let, gen_il_path, gen_il_variable, push_il_load_indirect,
    push_il_variable_target,
};
use crate::error::Result;
use crate::program::Program;
use crate::program::callee::DELEGATE_METHOD;
use crate::program::types::{RRType, RefKind, Type};
use crate::syntax::ast::{Access, Node, NodeKind, PathValue, UnaryOpKind};

/// 式や文のILを出力する。型検査が成功していることを前提にしている。
/// `access`によっては、値ではなくアドレスを積む。`()`型の値は積まない
pub fn gen_il(node: Node, p: &Program, access: Access) -> Result<RRType> {
    if let Some(call) = node.index_call() {
        return gen_il(call, p, access);
    }
    if let Some(slice) = node.sliced() {
        return gen_il(slice.clone(), p, access);
    }
    let is_read = access == Access::Read;
    let access = if is_read { Access::Value } else { access };
    let needs_temporary = access != Access::Value && !node.is_place();
    let is_place = node.denotes_place();
    let is_extended = drops::take_extends(p, &node);
    let moved = if access == Access::Value && !is_read {
        drops::find_moved(p, &node)
    } else {
        None
    };
    let mut is_address = false; // 既にアドレスを積んだか
    let mut is_target = false; // 参照の値の代わりに、参照先のアドレスを積んだか
    let is_compound = debug::is_compound(&node);
    let token = node.token;
    let ty = match node.kind {
        NodeKind::Integer { ty, num } => gen_il_integer(token, p, ty, num),
        NodeKind::Float { ty, num } => gen_il_float(token, p, ty, num),
        NodeKind::String { ty, str } => gen_il_string(p, ty, &str),
        NodeKind::Builtin { kind, args } => gen_il_builtin(token, p, kind, args),
        NodeKind::Let { obj, init } => gen_il_let(token, p, &obj.borrow(), init),
        NodeKind::LetPattern {
            kind,
            pattern,
            ty,
            init,
            els,
        } => {
            let els = els.map(|els| *els);
            gen_il_let_pattern(token, p, kind, *pattern, &ty.get_type(), *init, els)
        }
        NodeKind::Call { args, callee, .. } => {
            gen_il_call(token, p, p.use_callee(&callee).unwrap(), args.values)
        }
        NodeKind::Method {
            expr,
            ident,
            args,
            callee,
            derefs,
            ..
        } => gen_il_method(
            token,
            p,
            expr.into_dereferenced(&derefs),
            &ident,
            p.use_callee(&callee),
            args.values,
        ),
        NodeKind::CallValue {
            expr, args, callee, ..
        } => match p.use_callee(&callee).unwrap() {
            callee if callee.is_delegate() => {
                gen_il_method(token, p, *expr, DELEGATE_METHOD, Some(callee), args.values)
            }
            callee => gen_il_call(token, p, callee, args.values),
        },
        NodeKind::Lambda { name } => gen_il_lambda(p, &name),
        NodeKind::Struct {
            obj,
            names,
            mut values,
            base,
            constructor,
            ..
        } => match constructor.take() {
            Some(constructor) => gen_il_call(token, p, constructor, values),
            None => {
                let mut names = names
                    .into_iter()
                    .map(|field| field.name)
                    .collect::<Vec<_>>();
                if let Some(base) = base {
                    names.extend(base.rest.borrow().iter().cloned());
                    values.extend(base.values());
                }
                gen_il_struct(token, p, &obj.borrow(), &names, values)
            }
        },
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => gen_il_field(p, access, expr.into_dereferenced(&derefs), &ident),
        NodeKind::Variable { obj } if obj.borrow().holds_address() && access.uses_target() => {
            is_target = true;
            push_il_variable_target(p, &obj.borrow());
            Ok(obj.borrow().ty.clone())
        }
        NodeKind::Variable { obj } => Ok(gen_il_variable(p, access, &obj.borrow())),
        NodeKind::Array { ty, items } => gen_il_array(token, p, ty, items),
        NodeKind::Tuple { items } => gen_il_tuple(p, items),
        NodeKind::Repeat { ty, value, len } => gen_il_repeat(token, p, ty, *value, len),
        NodeKind::ArrayRef { expr, idx, .. } => gen_il_array_ref(token, p, access, *expr, *idx),
        NodeKind::Path { value, .. } => {
            // 定数の値を計算する時に、もう1度使う
            let value = value.borrow().clone().unwrap();
            match value {
                PathValue::Constant(constant) => {
                    gen_il_constant(token, p, &constant, access, is_read)
                }
                value => gen_il_path(token, p, value),
            }
        }
        NodeKind::Block { stmts } => gen_il_block(token, p, stmts),
        NodeKind::If {
            cond,
            then,
            els,
            result,
        } => gen_il_if(token, p, *cond, *then, els, &result.get_type()),
        NodeKind::Match {
            kind,
            expr,
            arms,
            result,
            ..
        } => gen_il_match(token, p, kind, *expr, arms, &result.get_type()),
        NodeKind::While {
            cond,
            then,
            loop_seq,
        } => gen_il_while(p, *cond, *then, loop_seq),
        NodeKind::Loop {
            then,
            loop_seq,
            has_break,
        } => gen_il_loop(p, *then, loop_seq, has_break),
        NodeKind::For {
            iter,
            arm,
            loop_seq,
            ..
        } => gen_il_for(p, *iter, *arm, loop_seq),
        NodeKind::Range {
            begin, end, callee, ..
        } => gen_il_call(token, p, callee.take().unwrap(), vec![*begin, *end]),
        NodeKind::Assign { lhs, rhs } => gen_il_assign(token, p, *lhs, *rhs),
        NodeKind::Return { expr, func_retty } => gen_il_return(token, p, expr, func_retty),
        NodeKind::Break { loop_seq } => gen_il_jump(p, loop_seq, &break_label(loop_seq)),
        NodeKind::Continue { loop_seq } => gen_il_jump(p, loop_seq, &continue_label(loop_seq)),
        NodeKind::Try {
            expr,
            func_retty,
            conversion,
            ..
        } => gen_il_try(token, p, *expr, &func_retty, conversion.take()),
        NodeKind::Cast { ty: new_type, expr } => gen_il_cast(token, p, new_type, *expr),
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => gen_il_deref(token, p, access, *expr).map(|(ty, pushed_address)| {
            is_address = pushed_address;
            ty
        }),
        // `(&x).f()`では、`x`をコピーしなくてよい
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref(kind),
            expr,
        } if access.uses_target() && !expr.holds_address() => {
            is_target = true;
            gen_il(*expr, p, Access::Address).map(|ty| match ty.get_type() {
                Type::Never => ty,
                _ => RRType::new(Type::Ptr(kind, ty)),
            })
        }
        NodeKind::UnaryOp { kind, expr } => gen_il_unaryop(token, p, kind, *expr),
        NodeKind::BinaryOp { kind, lhs, rhs } => gen_il_binaryop(token, p, kind, *lhs, *rhs),
        NodeKind::ShortCircuitOp { kind, lhs, rhs } => gen_il_shortcircuitop(p, kind, *lhs, *rhs),
        NodeKind::Semi { expr } => gen_il_semi(p, *expr),
        NodeKind::Empty => Ok(RRType::new(Type::Unit)),
    };
    if is_compound {
        debug::push_il_position(p);
    }
    if let Some(moved) = moved {
        drops::push_il_moved(p, moved);
    }
    if needs_temporary {
        let name = p.next_temporary();
        if let Ok(ty) = &ty
            && access.needs_address(&ty.get_type())
            && !is_address
            && !is_target
        {
            // `()`型の値はどれも同じなので、変数に入れなくてもよい
            if !ty.is_type(&Type::Unit) {
                p.push_il(Inst::Stloc(name.clone()));
            }
            if !is_place {
                let owned = drops::own_temporary(p, &name, &ty.get_type(), is_extended);
                drops::set_receiver(p, owned);
            }
            p.push_il(Inst::Ldloca(name.clone()));
        } else if let Ok(ty) = &ty
            && !is_place
        {
            let owned = drops::guard(p, &ty.get_type(), is_extended);
            drops::set_receiver(p, owned);
        }
    } else if let Ok(ty) = &ty
        && is_read
        && !is_place
    {
        drops::guard(p, &ty.get_type(), false);
    }
    if let Ok(ty) = &ty {
        use_type(p.at(token), p, ty);
        if access.uses_target()
            && !is_target
            && let Type::Ptr(kind @ RefKind::Shared, target) = ty.get_type()
        {
            push_il_target(p, kind, &target);
        }
    }
    ty
}

/// 変数や引数などに入れる値の式。`gen_il`とは違って、`()`型の値も積む。
/// `stacked`は、この式より前に積んで、スタックに残っている値の数
pub fn gen_il_operand(node: Node, p: &Program, stacked: usize) -> Result<RRType> {
    gen_il_stacked(node, p, stacked, Access::Value)
}

/// 比較や表示に使うだけで、値を移動しない式。`gen_il_operand`と同じように積む
pub fn gen_il_read(node: Node, p: &Program, stacked: usize) -> Result<RRType> {
    gen_il_stacked(node, p, stacked, Access::Read)
}

fn gen_il_stacked(node: Node, p: &Program, stacked: usize, access: Access) -> Result<RRType> {
    let outer = p.stacked.get();
    p.stacked.set(outer + stacked);
    let ty = gen_il(node, p, access);
    p.stacked.set(outer);
    let is_value = matches!(access, Access::Value | Access::Read);
    if is_value && ty.as_ref().is_ok_and(|ty| ty.is_type(&Type::Unit)) {
        push_il_unit(p);
    }
    ty
}

/// トレイトのメソッドの前にある式。値の型に関わらず、アドレスを積む
fn gen_il_reference(node: Node, p: &Program) -> Result<()> {
    let ty = gen_il(node, p, Access::Reference)?.get_type();
    push_il_innermost(p, ty);
    Ok(())
}

/// メソッドやフィールドの前にある式。値型の場合は、アドレスを積む。
/// 参照の場合は、参照先の値かアドレスを積んで、参照先の型を返す
fn gen_il_receiver(node: Node, p: &Program) -> Result<Type> {
    let ty = gen_il(node, p, Access::Receiver)?.get_type();
    let is_ref = matches!(ty, Type::Ptr(..));
    let ty = push_il_innermost(p, ty);
    if is_ref && !Access::Receiver.needs_address(&ty) {
        push_il_load_indirect(p, &ty);
    }
    Ok(ty)
}

fn label_seq() -> usize {
    crate::seq!()
}
