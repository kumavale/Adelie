//! 演算子、代入、`as`

use crate::analysis::constant::report_changed;
use crate::analysis::typing::field::{find_field, is_not_container};
use crate::analysis::typing::index::{is_changeable, typing_array_ref};
use crate::analysis::typing::infer::{
    check_known, push_projection, type_inference, type_inference_both,
};
use crate::analysis::typing::method::typing_receiver;
use crate::analysis::typing::value::typing_path;
use crate::analysis::typing::{typing, typing_expected, typing_into};
use crate::error::{
    Code, Location, Result, cannot_dereference, invalid_assignment, no_operator, report_error,
};
use crate::program::Program;
use crate::program::names::Symbol;
use crate::program::object::SymbolTable;
use crate::program::resolve::suggest::NameUse;
use crate::program::traits::StdTrait;
use crate::program::types::{Float, Numeric, RRType, RefKind, Type};
use crate::syntax::ast::{Access, BinaryOpKind, Node, NodeKind, UnaryOpKind};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

pub(super) fn typing_assign(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    match lhs.kind {
        NodeKind::Variable { obj } => {
            let lty = obj.borrow().ty.clone();
            let rty = typing_into(rhs, st, p, &lty)?;
            type_inference_both(p, &lty, &rty);
            if obj.borrow().is_operand() && rty.get_type() == Type::Never {
                // `if a && let Some(x) = b { return; } else { return; }`のように、どの分岐にも値がない
                let mut declared = p.declared.borrow_mut();
                let declaration = declared
                    .iter_mut()
                    .find(|declaration| Rc::ptr_eq(&declaration.obj, &obj));
                if let Some(declaration) = declaration {
                    declaration.diverges = true;
                }
            }
        }
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => {
            let ptr_ty = typing(*expr, st, p, Access::Receiver)?.get_type();
            let lty = deref_type(p.at(token), &ptr_ty)?;
            let rty = typing_into(rhs, st, p, &lty)?;
            type_inference_both(p, &lty, &rty);
        }
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => {
            let parent = expr.clone();
            let parent_ty =
                typing_receiver(*expr, st, p, &ident, &derefs, is_not_container)?.get_type();
            let parent_ty = parent_ty.auto_deref();
            let field = find_field(p.at(lhs.token), p, &parent_ty, &ident, NameUse::Target)?;
            p.note(lhs.token, &ident, || Symbol::Object(Rc::clone(&field)));
            let field_ty = field.borrow().ty.clone();
            let rty = typing_into(rhs, st, p, &field_ty)?;
            type_inference_both(p, &field_ty, &rty);
            if parent.is_in_temporary() {
                report_error(
                    p.at(token),
                    Code::InvalidAssignment,
                    &format!("cannot assign to field `{ident}` of a temporary value"),
                );
                p.at(token).help("store the value in a variable first");
            }
        }
        NodeKind::ArrayRef { expr, idx, callee } => {
            let lty = typing_array_ref(lhs.token, st, p, *expr, *idx, &callee)?;
            let index = callee.borrow();
            if index.as_ref().is_some_and(|index| !is_changeable(p, index)) {
                let at = p.at(lhs.token);
                report_error(
                    at,
                    Code::InvalidAssignment,
                    "cannot assign to this value, because `[..]` only refers to it",
                );
                at.help("use the methods such as `insert` and `modify`");
                return Err(());
            }
            let rty = typing_into(rhs, st, p, &lty)?;
            type_inference_both(p, &lty, &rty);
        }
        NodeKind::Path { path, value } => {
            // 変数が見つからない場合は、そのエラーを報告する
            typing_path(lhs.token, p, &path, &value, NameUse::Target)?;
            invalid_assignment(p.at(lhs.token));
        }
        _ => invalid_assignment(p.at(token)),
    }
    Ok(RRType::new(Type::Unit))
}

pub(super) fn typing_unaryop(
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    kind: UnaryOpKind,
    expr: Node,
    expect: Option<&RRType>,
) -> Result<RRType> {
    match kind {
        UnaryOpKind::Not | UnaryOpKind::Neg => Ok(calculated(typing(expr, st, p, Access::Value)?)),
        UnaryOpKind::Ref(kind) => {
            let operand = (kind == RefKind::Mut && matches!(expr.kind, NodeKind::Path { .. }))
                .then(|| expr.clone());
            let is_range_index = expr.is_range_index();
            let target = expect.and_then(|expect| referred(&expect.get_type()));
            let ty = typing_expected(expr, st, p, Access::Address, target.as_ref())?;
            if is_range_index && ty.get_type().slice_item().is_some() {
                return Ok(ty);
            }
            // 数値などの定数は、借用の検査では、使うたびに作る値として扱う
            if let Some(constant) = operand.and_then(|node| node.constant()) {
                let name = &constant.name;
                report_changed(p.at(token), &format!("borrow `{name}` as mutable"), name);
                return Err(());
            }
            Ok(if ty.get_type() == Type::Never {
                ty
            } else {
                RRType::new(Type::Ptr(kind, ty))
            })
        }
        UnaryOpKind::Deref => {
            let ptr_ty = typing(expr, st, p, Access::Receiver)?.get_type();
            deref_type(p.at(token), &ptr_ty)
        }
    }
}

/// `expect`型の場所に入れる`&x`の、`x`の型。`&[T]`の場合は、`&[a, b]`の要素の型が分かるように、配列の型にする
fn referred(expect: &Type) -> Option<RRType> {
    if let Some(item) = expect.slice_item() {
        return Some(RRType::new(Type::Array(item.clone(), None)));
    }
    match expect {
        Type::Ptr(_, target) => Some(target.clone()),
        _ => None,
    }
}

/// `ty`型の値を計算した結果の型。参照のままでは計算できないが、そのエラーはILを生成する時に報告するので、参照先の
/// 値を計算したことにして、`sort_by_key(|x| -x)`のように結果を使う所で、関係のないエラーを報告しないようにする
fn calculated(ty: RRType) -> RRType {
    match ty.get_type() {
        Type::Ptr(_, ty) => ty,
        _ => ty,
    }
}

fn deref_type(at: Location, ty: &Type) -> Result<RRType> {
    check_known(at, ty)?;
    match ty {
        Type::Ptr(_, ty) | Type::Box(ty) => Ok(ty.clone()),
        ty => {
            cannot_dereference(at, ty);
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
    let ty = typing_into(expr, st, p, &new_type)?;
    // 所有していない値は、型を変えても、所有することにはならない。所有している値を他の型として使う場合は、中のインスタンスを使う
    let ty = match (ty.get_type(), new_type.get_type()) {
        (Type::Owned(_), Type::Owned(_)) => ty,
        (Type::Owned(content), _) => content,
        (_, Type::Owned(content)) => {
            new_type.set_type(content.get_type());
            ty
        }
        _ => ty,
    };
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
    token: &[Token],
    st: &RefCell<SymbolTable>,
    p: &Program,
    kind: BinaryOpKind,
    lhs: Node,
    rhs: Node,
) -> Result<RRType> {
    let ltype = typing(lhs, st, p, Access::Value)?;
    let rtype = typing(rhs, st, p, Access::Value)?;
    if let Some(of_trait) = StdTrait::from_operator(kind)
        && let Some(callee) = p.operator_fn(of_trait, &ltype, &rtype)
    {
        // 右辺の型は、`impl`から決まる。使えない場合は、ILを生成する時に報告する
        push_projection(p, &callee);
        return Ok(ltype);
    }
    if let Some(of_trait) = StdTrait::from_operator(kind)
        && ltype.get_type().has_builtin_operator(of_trait)
        && let ty = rtype.get_type()
        && p.has_operator(&ty, of_trait)
        && !p.implements(&ty, of_trait)
    {
        // `2.0 * v`
        no_operator(p.at(token), kind, &ltype.get_type(), &ty);
        p.at(token).help(&format!(
            "write the value of `{ty}` on the left, because the result of `{}` has the same type as the left operand",
            of_trait.operator()
        ));
        return Err(());
    }
    if kind.is_shift() {
        // ずらす幅の型は、左辺の型と違ってもよい
        if rtype.get_type() == Type::Unknown {
            type_inference(p, &RRType::new(Type::Numeric(Numeric::I32)), &rtype);
        }
        return Ok(calculated(ltype));
    }
    type_inference_both(p, &ltype, &rtype);
    if ltype.get_type() == Type::Never {
        return Ok(ltype);
    }
    Ok(if kind.is_comparison() {
        RRType::new(Type::Bool)
    } else {
        calculated(ltype)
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
