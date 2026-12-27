//! 型検査が終わった後の、式の型

use crate::program::Program;
use crate::program::member::VEC_METHODS;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{Node, NodeKind, UnaryOpKind};

/// 式の型。場所を表す式と、参照を返す式に使われるものだけを調べる
pub fn type_of(p: &Program, node: &Node) -> Option<Type> {
    match &node.kind {
        NodeKind::Variable { obj } | NodeKind::Struct { obj, .. } => {
            Some(obj.borrow().ty.get_type())
        }
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => {
            let ty = type_of(p, &expr.dereferenced(derefs))?.auto_deref();
            let (_, field) = p.find_field(&ty, ident)?;
            Some(field.borrow().ty.get_type())
        }
        NodeKind::ArrayRef { expr, .. } => {
            Some(type_of(p, expr)?.auto_deref().element()?.get_type())
        }
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => match type_of(p, expr)? {
            Type::Ptr(_, ty) | Type::Box(ty) | Type::Owned(ty) => Some(ty.get_type()),
            _ => None,
        },
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref(kind),
            expr,
        } => Some(Type::Ptr(*kind, RRType::new(type_of(p, expr)?))),
        NodeKind::UnaryOp { expr, .. } => type_of(p, expr),
        NodeKind::BinaryOp { kind, lhs, .. } if !kind.is_comparison() => type_of(p, lhs),
        NodeKind::Cast { ty, .. } => Some(ty.get_type()),
        NodeKind::Array { ty, items } => Some(Type::Array(ty.clone(), Some(items.len()))),
        NodeKind::Tuple { items } => {
            let types = items
                .iter()
                .map(|item| Some(RRType::new(type_of(p, item)?)));
            Some(Type::Tuple(types.collect::<Option<_>>()?))
        }
        NodeKind::Try { ty, .. } => Some(ty.get_type().type_args().first()?.get_type()),
        NodeKind::Method {
            expr,
            ident,
            callee,
            ..
        } if callee.borrow().is_none() => match type_of(p, expr)?.auto_deref() {
            Type::Vec(ty) if VEC_METHODS.contains(&ident.as_str()) => {
                Some(p.vec_method(ident, &ty).result_type().get_type())
            }
            _ => None,
        },
        NodeKind::Call { callee, .. }
        | NodeKind::CallValue { callee, .. }
        | NodeKind::Method { callee, .. } => {
            Some(callee.borrow().as_ref()?.result_type().get_type())
        }
        NodeKind::Block { stmts } => type_of(p, stmts.last()?),
        NodeKind::If { then, els, .. } => type_of(p, then).or_else(|| type_of(p, els.as_ref()?)),
        NodeKind::Match { arms, .. } => arms.iter().find_map(|arm| type_of(p, &arm.body)),
        _ => None,
    }
}
