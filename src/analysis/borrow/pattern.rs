//! パターンと、`for`

use crate::analysis::borrow::lower::Lowering;
use crate::analysis::borrow::{Access, LocalId, Place, Segment, Step, carries};
use crate::analysis::node_type::type_of;
use crate::program::types::Type;
use crate::syntax::ast::{Node, NodeKind};
use crate::syntax::pattern::{Arm, Constructor, Pattern, PatternKind};
use crate::syntax::token::Token;

/// パターンで調べる値
enum Scrutinee {
    /// 参照の先にある値。変数にも、参照が入る
    Ref(Option<LocalId>),
    /// 変数には、値を移動するかコピーする
    Value(Place, bool),
}

impl<'t> Lowering<'_, '_, 't> {
    /// `ty`型の`node`の値を、パターンで調べる
    fn scrutinee(&mut self, node: &Node<'t>, ty: &Type) -> Scrutinee {
        if matches!(ty, Type::Ptr(..)) {
            return Scrutinee::Ref(self.value(node, Some(ty)));
        }
        let place = self.place(node);
        self.access(&place, Access::Read, node.token);
        Scrutinee::Value(place, matches!(node.kind, NodeKind::Variable { .. }))
    }

    pub(super) fn let_pattern(&mut self, pattern: &Pattern<'t>, ty: &Type, init: &Node<'t>) {
        self.extend_temporary(init);
        let scrutinee = self.scrutinee(init, ty);
        self.bind(&scrutinee, pattern, ty, init.token);
    }

    pub(super) fn match_arms(
        &mut self,
        expr: &Node<'t>,
        ty: &Type,
        arms: &[Arm<'t>],
        expect: Option<&Type>,
    ) -> Option<LocalId> {
        // 調べる値が一時的な値の場合は、全ての分岐が終わるまで残る
        self.enter_scope();
        let scrutinee = self.scrutinee(expr, ty);
        let result = self.new_value();
        let after = self.new_block();
        let mut has_result = false;
        for Arm {
            pattern,
            guard,
            body,
        } in arms
        {
            if let Scrutinee::Ref(Some(value)) = &scrutinee {
                self.emit(Step::Use(*value));
            }
            let next = self.new_block();
            self.goto(next);
            self.enter_block();
            self.enter_scope();
            self.bind(&scrutinee, pattern, ty, expr.token);
            if let Some(guard) = guard {
                self.value(guard, None);
                self.goto(next);
                self.enter_block();
            }
            let value = self.value(body, expect);
            has_result |= value.is_some();
            self.flow(value, result);
            self.leave_scope();
            self.goto(after);
            self.set_current(next);
        }
        // 全ての値に当てはまる分岐があるので、最後の分岐の後ろには到達しない
        self.set_current(after);
        self.leave_scope();
        has_result.then_some(result)
    }

    /// パターンの変数を宣言して、値を入れる。`token`は、調べる値の式
    fn bind(
        &mut self,
        scrutinee: &Scrutinee,
        pattern: &Pattern<'t>,
        ty: &Type,
        token: &'t [Token],
    ) {
        let from = match scrutinee {
            Scrutinee::Ref(value) => *value,
            Scrutinee::Value(place, is_variable) => {
                self.move_into_pattern(place, *is_variable, pattern, ty, token);
                Some(place.local)
            }
        };
        self.bind_variables(pattern, from);
    }

    fn bind_variables(&mut self, pattern: &Pattern<'t>, from: Option<LocalId>) {
        for obj in pattern.variables() {
            let to = self.declare(obj);
            let from = from.filter(|_| carries(self.p, &obj.borrow().ty.get_type()));
            self.emit(Step::Assign { from, to });
        }
    }

    /// `place`にある`ty`型の値のうち、パターンの変数に入れる部分を使う
    fn move_into_pattern(
        &mut self,
        place: &Place,
        is_variable: bool,
        pattern: &Pattern<'t>,
        ty: &Type,
        token: &'t [Token],
    ) {
        match &pattern.kind {
            PatternKind::Variable(_) if self.is_moved(ty, is_variable) => {
                self.access(place, Access::Move, token);
            }
            PatternKind::Constructor {
                fields: Some(fields),
                found,
                ..
            } => {
                let found = found.borrow();
                let Some(constructor) = found.as_ref() else {
                    return;
                };
                for (field, pattern) in fields.zip(&constructor.fields(self.p, ty)) {
                    let mut place = place.clone();
                    if *constructor == Constructor::Struct {
                        place = place.then(Segment::Field(field.borrow().name.clone()));
                    }
                    let ty = field.borrow().ty.get_type();
                    self.move_into_pattern(&place, false, pattern, &ty, token);
                }
            }
            PatternKind::Or(patterns) => patterns.iter().for_each(|pattern| {
                self.move_into_pattern(place, is_variable, pattern, ty, token);
            }),
            _ => (),
        }
    }

    pub(super) fn for_loop(&mut self, iter: &Node<'t>, arm: &Arm<'t>, loop_seq: usize) {
        self.enter_scope();
        // 繰り返している間は、値が持つ参照を使い続ける
        let items = self.value(iter, None).map(|value| self.new_iterated(value));
        self.enter_block();
        let (head, after) = (self.current(), self.new_block());
        if let Some(items) = items {
            // イテレータは、値を取り出す時にクロージャを呼び出すことがある
            if !matches!(
                type_of(self.p, iter),
                Some(Type::Vec(_) | Type::Array(..) | Type::Ptr(..))
            ) {
                self.emit(Step::Run {
                    value: items,
                    token: iter.token,
                });
            }
            self.emit(Step::Use(items));
        }
        self.goto(after);
        self.enter_block();
        self.enter_loop(loop_seq, head, after);
        self.enter_scope();
        self.bind_variables(&arm.pattern, items);
        self.value(&arm.body, None);
        self.leave_scope();
        self.leave_loop();
        self.goto(head);
        self.set_current(after);
        self.leave_scope();
    }
}
