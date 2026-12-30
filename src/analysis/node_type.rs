//! 型検査が終わった後の、式の型

use crate::program::Program;
use crate::program::member::VEC_METHODS;
use crate::program::types::{ArrayLen, RRType, Type};
use crate::syntax::ast::{Node, NodeKind, PathValue, UnaryOpKind};

/// 式の型。場所を表す式と、参照を返す式に使われるものだけを調べる
pub fn type_of(p: &Program, node: &Node) -> Option<Type> {
    match &node.kind {
        NodeKind::Integer { ty, .. } | NodeKind::Float { ty, .. } | NodeKind::String { ty, .. } => {
            Some(ty.get_type())
        }
        NodeKind::Variable { obj } | NodeKind::Struct { obj, .. } => {
            Some(obj.borrow().ty.get_type())
        }
        NodeKind::Lambda { name } => Some(p.find_closure(name).ty.get_type()),
        NodeKind::Field {
            expr,
            ident,
            derefs,
        } => {
            let ty = type_of(p, &expr.dereferenced(derefs))?.auto_deref();
            let (_, field) = p.find_field(&ty, ident)?;
            Some(field.borrow().ty.get_type())
        }
        NodeKind::ArrayRef { .. } if let Some(call) = node.index_call() => type_of(p, &call),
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
        NodeKind::UnaryOp { .. } if let Some(slice) = node.sliced() => type_of(p, slice),
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref(kind),
            expr,
        } => Some(match type_of(p, expr)? {
            Type::Never => Type::Never,
            ty => Type::Ptr(*kind, RRType::new(ty)),
        }),
        NodeKind::UnaryOp { expr, .. } => type_of(p, expr),
        NodeKind::BinaryOp { kind, .. } if kind.is_comparison() => Some(Type::Bool),
        NodeKind::BinaryOp { lhs, .. } => type_of(p, lhs),
        NodeKind::ShortCircuitOp { .. } => Some(Type::Bool),
        NodeKind::Path { value, .. } => Some(match value.borrow().as_ref()? {
            PathValue::Variant(ed, _) => ed.ty(),
            PathValue::Constructor(callee) => callee.result_type().get_type(),
            PathValue::StaticField(field) => field.ty.get_type(),
            PathValue::Constant(constant) => constant.ty.clone(),
            PathValue::Function(_, ty) => ty.get_type(),
        }),
        NodeKind::Cast { ty, .. } => Some(ty.get_type()),
        NodeKind::Array { ty, items } => {
            let len = ArrayLen::new(items.len());
            Some(Type::Array(ty.clone(), Some(len)))
        }
        NodeKind::Repeat { ty, len, .. } => Some(Type::Array(ty.clone(), Some(len.clone()))),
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
        NodeKind::If { result, .. } | NodeKind::Match { result, .. }
            if result.get_type().as_dyn().is_some() =>
        {
            Some(result.get_type())
        }
        NodeKind::If { then, els, .. } => {
            let branches = [Some(&**then), els.as_deref()].into_iter().flatten();
            type_of_branches(p, branches)
        }
        NodeKind::Match { arms, .. } => type_of_branches(p, arms.iter().map(|arm| &arm.body)),
        _ => None,
    }
}

/// 分岐の型。`std::process::exit(1)`などで終わる分岐がある場合は、他の分岐の型になる。
/// `&T`と`&mut T`の分岐がある場合は、`&T`になる
fn type_of_branches<'n, 'a: 'n>(
    p: &Program,
    branches: impl Iterator<Item = &'n Node<'a>>,
) -> Option<Type> {
    branches
        .filter_map(|branch| type_of(p, branch))
        .reduce(|l, r| l.unify(&r).unwrap_or(l))
}
