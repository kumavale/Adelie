//! 演算子、代入、`as`

use crate::analysis::typing::field::find_field;
use crate::analysis::typing::infer::{check_known, type_inference, type_inference_both};
use crate::analysis::typing::method::typing_receiver;
use crate::analysis::typing::typing;
use crate::analysis::typing::value::typing_array_ref;
use crate::error::{Location, Result, e0000, e0019, e0022, e0030};
use crate::program::Program;
use crate::program::object::{Object, SymbolTable};
use crate::program::types::{Float, Numeric, RRType, Type};
use crate::syntax::ast::{Access, BinaryOpKind, Node, NodeKind, UnaryOpKind};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// `variable`に`mut`が付いていない場合は、エラーを報告する。
/// 一時的な値(`None`)は、変更しても影響がない。参照は、`&self`以外は変更できる
pub(super) fn check_mutable(at: Location, variable: &Option<Rc<RefCell<Object>>>, action: &str) {
    if let Some(variable) = variable
        && !variable.borrow().is_mutable()
        && (variable.borrow().is_self() || !matches!(variable.borrow().ty.get_type(), Type::Ptr(_)))
    {
        e0030(at, action, &variable.borrow().name);
    }
}

pub(super) fn typing_assign(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    match lhs.kind {
        NodeKind::Variable { obj } => {
            let rty = typing(rhs, st, p, Access::Value)?;
            type_inference_both(p, &obj.borrow().ty, &rty);
        }
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => {
            let variable = expr.root_variable();
            let ptr_ty = typing(*expr, st, p, Access::Receiver)?.get_type();
            let lty = deref_type(p.at(token), &ptr_ty)?;
            check_mutable(p.at(token), &variable, "assign to the dereferenced value");
            let rty = typing(rhs, st, p, Access::Value)?;
            type_inference_both(p, &lty, &rty);
        }
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => {
            let variable = expr.root_variable();
            let is_element = expr.is_element();
            let parent_ty = typing_receiver(*expr, st, p, &derefs, |_| false)?.get_type();
            let is_reference = matches!(parent_ty, Type::Ptr(_));
            let parent_ty = parent_ty.auto_deref();
            let field = find_field(p.at(lhs.token), p, &parent_ty, &ident)?;
            let field_ty = field.borrow().ty.clone();
            let rty = typing(rhs, st, p, Access::Value)?;
            type_inference_both(p, &field_ty, &rty);
            if variable.is_some() || is_element || is_reference {
                check_mutable(
                    p.at(token),
                    &variable,
                    &format!("assign to field `{ident}`"),
                );
            } else {
                e0000(
                    p.at(token),
                    &format!("cannot assign to field `{ident}` of a temporary value"),
                );
            }
        }
        NodeKind::ArrayRef { expr, idx } => {
            let variable = expr.root_variable();
            let lty = typing_array_ref(lhs.token, st, p, *expr, *idx)?;
            let rty = typing(rhs, st, p, Access::Value)?;
            type_inference_both(p, &lty, &rty);
            check_mutable(p.at(token), &variable, "assign to an element of `Vec`");
        }
        _ => e0019(p.at(token)),
    }
    Ok(RRType::new(Type::Unit))
}

pub(super) fn typing_unaryop(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    kind: UnaryOpKind,
    expr: Node,
) -> Result<RRType> {
    match kind {
        UnaryOpKind::Not | UnaryOpKind::Neg => typing(expr, st, p, Access::Value),
        UnaryOpKind::Ref => {
            let ty = typing(expr, st, p, Access::Address)?;
            Ok(if ty.get_type() == Type::Never {
                ty
            } else {
                RRType::new(Type::Ptr(ty))
            })
        }
        UnaryOpKind::Deref => {
            let ptr_ty = typing(expr, st, p, Access::Receiver)?.get_type();
            deref_type(p.at(token), &ptr_ty)
        }
    }
}

fn deref_type(at: Location, ty: &Type) -> Result<RRType> {
    check_known(at, ty)?;
    match ty {
        Type::Ptr(ty) | Type::Box(ty) => Ok(ty.clone()),
        ty => {
            e0022(at, ty);
            Err(())
        }
    }
}

pub(super) fn typing_cast(
    st: &RefCell<SymbolTable>,
    p: &Program,
    new_type: RRType,
    expr: Node,
) -> Result<RRType> {
    let is_literal = is_literal(&expr);
    let ty = typing(expr, st, p, Access::Value)?;
    if is_literal || matches!(ty.get_type(), Type::Closure(..)) {
        // `3000000000 as i64`は、`i64`のリテラルになる
        type_inference(p, &new_type, &ty);
    } else if new_type.get_type() != Type::Unknown {
        // `v as IEnumerable<_>`のように、省略した型引数
        type_inference(p, &ty, &new_type);
        if !new_type.get_type().type_args().is_empty() {
            type_inference(p, &new_type, &ty);
        }
    }
    Ok(new_type)
}

/// 値が、型の指定のない数値リテラルになる式か
fn is_literal(node: &Node) -> bool {
    match &node.kind {
        NodeKind::Integer { ty, .. } | NodeKind::Float { ty, .. } => matches!(
            ty.get_type(),
            Type::Numeric(Numeric::Integer) | Type::Float(Float::F)
        ),
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Not | UnaryOpKind::Neg,
            expr,
        } => is_literal(expr),
        NodeKind::Block { stmts } => stmts.last().is_some_and(is_literal),
        NodeKind::If {
            then,
            els: Some(els),
            ..
        } => is_literal(then) && is_literal(els),
        NodeKind::Match { arms, .. } => arms.iter().all(|arm| is_literal(&arm.body)),
        _ => false,
    }
}

pub(super) fn typing_binaryop(
    st: &RefCell<SymbolTable>,
    p: &Program,
    kind: BinaryOpKind,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    let ltype = typing(lhs, st, p, Access::Value)?;
    let rtype = typing(rhs, st, p, Access::Value)?;
    if kind.is_shift() {
        // ずらす幅の型は、左辺の型と違ってもよい
        if rtype.get_type() == Type::Unknown {
            type_inference(p, &RRType::new(Type::Numeric(Numeric::I32)), &rtype);
        }
        return Ok(ltype);
    }
    type_inference_both(p, &ltype, &rtype);
    if ltype.get_type() == Type::Never {
        return Ok(ltype);
    }
    Ok(if kind.is_comparison() {
        RRType::new(Type::Bool)
    } else {
        ltype
    })
}

pub(super) fn typing_shortcircuitop(
    st: &RefCell<SymbolTable>,
    p: &Program,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    let ty = typing(lhs, st, p, Access::Value)?;
    type_inference(p, &RRType::new(Type::Bool), &ty);
    let ty = typing(rhs, st, p, Access::Value)?;
    type_inference(p, &RRType::new(Type::Bool), &ty);
    Ok(RRType::new(Type::Bool))
}
