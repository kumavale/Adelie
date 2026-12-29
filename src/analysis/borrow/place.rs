//! 変数や、その一部を表す式

use crate::analysis::borrow::call::Passed;
use crate::analysis::borrow::content::{Content, carries};
use crate::analysis::borrow::lower::Lowering;
use crate::analysis::borrow::report::describe;
use crate::analysis::borrow::{Access, Local, LocalId, Place, Segment, Step};
use crate::analysis::node_type::type_of;
use crate::program::class::ClassKind;
use crate::program::types::{RefKind, Type};
use crate::syntax::ast::{Node, NodeKind, UnaryOpKind};
use crate::syntax::token::Token;

impl<'t> Lowering<'_, '_, 't> {
    /// 比べるか、表示する`nodes`。構造体などの場合は、値の参照を渡してメソッドを呼び出すので、
    /// 全ての値を計算するまでは、計算した値を変更できない
    pub(super) fn inspect(&mut self, nodes: &[&Node<'t>], token: &'t [Token]) {
        let held = self.new_value();
        let mut passed = vec![];
        for node in nodes {
            let ty = type_of(self.p, node);
            let value = if node.denotes_place() {
                let place = self.receiver(node);
                self.access(&place, Access::Read, node.token);
                let local = place.local;
                let ty = ty.clone().map(Type::auto_deref);
                if !ty.as_ref().is_some_and(is_primitive) {
                    self.add_loan(place, None, RefKind::Shared, node.token, held);
                }
                ty.is_some_and(|ty| carries(self.p, &ty)).then_some(local)
            } else {
                self.value(node, None)
            };
            passed.push(Passed::new(node, value, ty));
        }
        self.release(held);
        self.finish_call(token, passed, None, None);
    }

    /// 比べたり表示したりするだけで、値を移動しない式
    pub(super) fn read(&mut self, node: &Node<'t>) -> Option<LocalId> {
        if !node.denotes_place() {
            return self.value(node, None);
        }
        let place = self.receiver(node);
        self.access(&place, Access::Read, node.token);
        type_of(self.p, node)
            .is_some_and(|ty| carries(self.p, &ty))
            .then_some(place.local)
    }

    /// 場所を表す式の値を使う
    pub(super) fn place_value(
        &mut self,
        node: &Node<'t>,
        expect: Option<&Type>,
    ) -> Option<LocalId> {
        let place = self.place(node);
        let ty = type_of(self.p, node)?;
        if let Some((kind, target)) = ty.referred() {
            let place = place.then(Segment::Target(kind));
            // `&mut T`を渡しても、渡した先で使い終わった後は、元の参照を使える
            let kind = match expect {
                Some(Type::Ptr(RefKind::Shared, _)) => RefKind::Shared,
                _ => kind,
            };
            if kind == RefKind::Mut {
                let action = format!("borrow `{}` as mutable", describe(&self.body, &place));
                self.check_mutable(&place, &action, node.token);
            }
            return Some(self.borrow(place, Some(&target), kind, node.token));
        }
        let is_variable = matches!(node.kind, NodeKind::Variable { .. });
        let access = if self.is_moved(&ty, is_variable) {
            Access::Move
        } else {
            Access::Read
        };
        let content = Content::new(self.p, &ty);
        let value = content.can_hold_any().then(|| {
            let to = self.new_value();
            let from = place.local;
            self.emit(Step::Take {
                from,
                to,
                content,
                is_borrowed: false,
            });
            to
        });
        self.access(&place, access, node.token);
        value
    }

    /// 式が表す場所。場所を表さない式の場合は、値を入れた一時的な変数
    pub(super) fn place(&mut self, node: &Node<'t>) -> Place {
        match &node.kind {
            NodeKind::Variable { obj } => {
                self.take_extends();
                Place::new(self.variable(obj))
            }
            NodeKind::Field {
                expr,
                ident,
                derefs,
            } => {
                let expr = expr.dereferenced(derefs);
                let mut place = self.receiver(&expr);
                let ty = type_of(self.p, &expr).map(Type::auto_deref);
                let is_readonly = matches!(ty, Some(Type::Class(_, Some(_), ..)))
                    && (ty.as_ref())
                        .and_then(|ty| self.p.find_field(ty, ident))
                        .is_some_and(|(_, field)| field.borrow().is_readonly);
                if matches!(ty, Some(Type::Class(kind, ..)) if kind != ClassKind::Struct) {
                    place.path.push(Segment::Object);
                }
                place.path.push(Segment::Field(ident.clone()));
                place.path.extend(is_readonly.then_some(Segment::ReadOnly));
                place
            }
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => {
                let place = self.place(expr);
                place.then(match type_of(self.p, expr) {
                    Some(Type::Ptr(kind, _)) => Segment::Target(kind),
                    _ => Segment::Content,
                })
            }
            NodeKind::ArrayRef { .. } if let Some(call) = node.index_call() => {
                let place = self.place(&call);
                if let Local::Temporary { is_index } = &mut self.body.locals[place.local] {
                    *is_index = true;
                }
                place
            }
            NodeKind::ArrayRef { expr, idx, .. } => {
                let place = self.receiver(expr);
                // 添字を計算している間に、`Vec`が別のものになってはいけない
                let held =
                    has_effect(idx).then(|| self.reserve(&place, RefKind::Shared, node.token));
                self.value(idx, None);
                if let Some(held) = held {
                    self.release(held);
                }
                place.then(Segment::Element)
            }
            NodeKind::Path { .. }
                if let Some(constant) =
                    node.constant().filter(|constant| constant.is_aggregate()) =>
            {
                self.take_extends();
                Place::new(self.new_local(Local::Constant(constant.name.clone())))
            }
            _ => {
                // `&f()[1..<3]`の場合は、`f()`の値を残す
                let is_extended = !node.is_slicing() && self.take_extends();
                let value = self.value(node, None);
                Place::new(self.new_temporary(value, node, is_extended))
            }
        }
    }

    /// メソッドやフィールドの前にある式が表す場所。参照の場合は、参照の先になる
    pub(super) fn receiver(&mut self, node: &Node<'t>) -> Place {
        let mut place = self.place(node);
        let mut ty = type_of(self.p, node);
        while let Some(Type::Ptr(kind, target)) = ty {
            place.path.push(Segment::Target(kind));
            ty = Some(target.get_type());
        }
        place
    }
}

/// 計算している間に、変数などの値を変更する可能性があるか
fn has_effect(node: &Node) -> bool {
    match &node.kind {
        NodeKind::Integer { .. } | NodeKind::Path { .. } | NodeKind::Variable { .. } => false,
        NodeKind::Field { expr, .. }
        | NodeKind::UnaryOp { expr, .. }
        | NodeKind::Cast { expr, .. } => has_effect(expr),
        NodeKind::BinaryOp { lhs, rhs, .. }
        | NodeKind::ArrayRef {
            expr: lhs,
            idx: rhs,
            ..
        } => has_effect(lhs) || has_effect(rhs),
        _ => true,
    }
}

/// 計算した値を取っておくだけで、後から変わらない型か
fn is_primitive(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Numeric(_)
            | Type::Float(_)
            | Type::Bool
            | Type::Char
            | Type::String
            | Type::Unit
            | Type::Never
            | Type::Unknown
            | Type::Fn(..)
            | Type::Closure(..)
    )
}
