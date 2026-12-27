//! 変数や、その一部を表す式

use crate::analysis::borrow::lower::Lowering;
use crate::analysis::borrow::report::describe;
use crate::analysis::borrow::{Access, LocalId, Place, Segment, Step, carries};
use crate::analysis::node_type::type_of;
use crate::program::class::ClassKind;
use crate::program::types::{RefKind, Type};
use crate::syntax::ast::{Node, NodeKind, UnaryOpKind};

impl<'t> Lowering<'_, '_, 't> {
    /// 構造体などを比べる場合は、値の参照を渡してメソッドを呼び出す
    pub(super) fn compare(&mut self, lhs: &Node<'t>, rhs: &Node<'t>) {
        let is_ref = matches!(
            type_of(self.p, lhs),
            Some(
                Type::Class(..) | Type::Enum(..) | Type::Tuple(_) | Type::Array(..) | Type::Vec(_)
            )
        );
        self.read(lhs);
        let held = (is_ref && lhs.denotes_place()).then(|| {
            let place = self.place(lhs);
            let held = self.new_value();
            self.add_loan(place, None, RefKind::Shared, lhs.token, held);
            held
        });
        self.read(rhs);
        if let Some(held) = held {
            self.emit(Step::Use(held));
        }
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
        if let Type::Ptr(kind, target) = ty {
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
            return Some(self.borrow(place, Some(&target.get_type()), kind, node.token));
        }
        let is_variable = matches!(node.kind, NodeKind::Variable { .. });
        let access = if self.is_moved(&ty, is_variable) {
            Access::Move
        } else {
            Access::Read
        };
        self.access(&place, access, node.token);
        carries(self.p, &ty).then(|| {
            let value = self.new_value();
            self.flow(Some(place.local), value);
            value
        })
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
                if let Some(Type::Class(
                    ClassKind::Class | ClassKind::Disposable | ClassKind::NestedClass(_),
                    ..,
                )) = ty
                {
                    place.path.push(Segment::Object);
                }
                place.then(Segment::Field(ident.clone()))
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
            NodeKind::ArrayRef { expr, idx } => {
                let place = self.receiver(expr);
                // 添字を計算している間に、`Vec`が別のものになってはいけない
                let held = self.new_value();
                self.add_loan(place.clone(), None, RefKind::Shared, expr.token, held);
                self.value(idx, None);
                self.emit(Step::Use(held));
                place.then(Segment::Element)
            }
            _ => {
                let is_extended = self.take_extends();
                let value = self.value(node, None);
                let ty = type_of(self.p, node);
                Place::new(self.new_temporary(value, ty.as_ref(), is_extended))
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
