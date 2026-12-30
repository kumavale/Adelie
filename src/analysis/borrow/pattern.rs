//! パターンと、`for`

use crate::analysis::borrow::call::describe;
use crate::analysis::borrow::content::Content;
use crate::analysis::borrow::lower::Lowering;
use crate::analysis::borrow::{Access, Local, LocalId, Place, Segment, Step};
use crate::analysis::node_type::type_of;
use crate::program::types::{RefKind, Type};
use crate::syntax::ast::{Node, NodeKind};
use crate::syntax::pattern::{Arm, Constructor, MatchKind, Pattern, PatternKind};
use crate::syntax::token::Token;

/// パターンで調べる値
enum Scrutinee {
    /// 参照の先にある値。変数にも、参照が入る
    Ref(Option<LocalId>),
    /// 変数には、値を移動するかコピーする
    Value(Place, bool),
}

impl Scrutinee {
    /// 値が持つ参照が入っているものと、変数に、調べる値の一部への参照が入るか
    fn holder(&self) -> Option<(LocalId, bool)> {
        match self {
            Scrutinee::Ref(value) => value.map(|value| (value, true)),
            Scrutinee::Value(place, _) => Some((place.local, false)),
        }
    }
}

impl<'t> Lowering<'_, '_, 't> {
    /// `ty`型の`node`の値を、パターンで調べる
    fn scrutinee(&mut self, node: &Node<'t>, ty: &Type) -> Scrutinee {
        if ty.referred().is_some() {
            return Scrutinee::Ref(self.value(node, Some(ty)));
        }
        let place = self.place(node);
        Scrutinee::Value(place, matches!(node.kind, NodeKind::Variable { .. }))
    }

    pub(super) fn let_pattern(
        &mut self,
        pattern: &Pattern<'t>,
        ty: &Type,
        init: &Node<'t>,
        els: Option<&Node<'t>>,
    ) {
        self.extend_temporary(init);
        let scrutinee = self.scrutinee(init, ty);
        self.read_scrutinee(&scrutinee, pattern, ty, init.token);
        if let Some(els) = els {
            // 後ろの文には続かない
            let before = self.current();
            self.enter_block();
            self.value(els, None);
            self.set_current(before);
            self.enter_block();
        }
        self.bind(&scrutinee, pattern, ty, init.token);
    }

    pub(super) fn match_arms(
        &mut self,
        kind: MatchKind,
        expr: &Node<'t>,
        ty: &Type,
        arms: &[Arm<'t>],
        expect: Option<&Type>,
    ) -> Option<LocalId> {
        // 調べる値が一時的な値の場合は、`match`を含む文の終わりまで残る。`if let`などでは、分岐の終わりまで残る
        let has_scope = kind != MatchKind::Match;
        if has_scope {
            self.enter_scope();
        }
        let scrutinee = self.scrutinee(expr, ty);
        let result = self.new_value();
        let after = self.new_block();
        let mut has_result = false;
        let else_arm = kind.is_if_let_with_else().then(|| arms.len() - 1);
        for (
            i,
            Arm {
                pattern,
                guard,
                body,
            },
        ) in arms.iter().enumerate()
        {
            if else_arm == Some(i) {
                // `else`に進む前に、調べた一時的な値を使い終わる
                self.end_scope();
            }
            if let Scrutinee::Ref(Some(value)) = &scrutinee {
                self.emit(Step::Use(*value));
            }
            self.read_scrutinee(&scrutinee, pattern, ty, expr.token);
            let next = self.new_block();
            self.goto(next);
            self.enter_block();
            self.enter_scope();
            if let Some(guard) = guard {
                self.bind_variables(pattern, Some(ty), scrutinee.holder());
                let matched = self.hold_matched(&scrutinee, pattern, expr.token);
                self.value(guard, None);
                self.release(matched);
                self.goto(next);
                self.enter_block();
                self.move_scrutinee(&scrutinee, pattern, ty, expr.token);
            } else {
                self.bind(&scrutinee, pattern, ty, expr.token);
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
        if has_scope {
            self.leave_scope();
        }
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
        self.bind_variables(pattern, Some(ty), scrutinee.holder());
        self.move_scrutinee(scrutinee, pattern, ty, token);
    }

    /// 調べる値のうち、パターンで調べる部分と、変数に入れる部分を読む
    fn read_scrutinee(
        &mut self,
        scrutinee: &Scrutinee,
        pattern: &Pattern<'t>,
        ty: &Type,
        token: &'t [Token],
    ) {
        if let Scrutinee::Value(place, _) = scrutinee {
            self.read_pattern(place, pattern, ty, token);
        }
    }

    fn read_pattern(
        &mut self,
        place: &Place,
        pattern: &Pattern<'t>,
        ty: &Type,
        token: &'t [Token],
    ) {
        match &pattern.kind {
            PatternKind::Wildcard => (),
            PatternKind::Or(patterns) => patterns
                .iter()
                .for_each(|pattern| self.read_pattern(place, pattern, ty, token)),
            PatternKind::Constructor { fields, found, .. }
                if *found.borrow() == Some(Constructor::Struct) =>
            {
                let Some(fields) = fields else { return };
                for (field, pattern) in fields.zip(&Constructor::Struct.fields(self.p, ty)) {
                    let field = field.borrow();
                    let place = place.clone().then(Segment::Field(field.name.clone()));
                    self.read_pattern(&place, pattern, &field.ty.get_type(), token);
                }
            }
            _ => self.access(place, Access::Read, token),
        }
    }

    /// 調べる値のうち、パターンの変数に移動する部分を使う
    fn move_scrutinee(
        &mut self,
        scrutinee: &Scrutinee,
        pattern: &Pattern<'t>,
        ty: &Type,
        token: &'t [Token],
    ) {
        if let Scrutinee::Value(place, is_variable) = scrutinee {
            self.move_into_pattern(place, *is_variable, pattern, ty, token);
        }
    }

    /// 条件が成り立たない場合は、次の分岐で同じ値を調べる。このため、条件の中では、調べる値と、
    /// パターンの変数の値を、読むことしかできない
    fn hold_matched(
        &mut self,
        scrutinee: &Scrutinee,
        pattern: &Pattern<'t>,
        token: &'t [Token],
    ) -> LocalId {
        let mut places = vec![];
        if let Scrutinee::Value(place, _) = scrutinee {
            places.push((place.clone(), token));
        }
        for obj in pattern.variables() {
            places.push((Place::new(self.variable(obj)), pattern.token));
        }
        let matched = self.new_local(Local::Matched);
        self.assign_new(None, matched);
        for (place, token) in places {
            self.add_loan(place, None, RefKind::Shared, token, matched);
        }
        matched
    }

    /// パターンの変数に、`ty`型の`from`か、その一部を入れる。`from`は、`Scrutinee::holder`と同じ
    fn bind_variables(
        &mut self,
        pattern: &Pattern<'t>,
        ty: Option<&Type>,
        from: Option<(LocalId, bool)>,
    ) {
        for obj in pattern.variables() {
            let to = self.declare(obj, pattern.token);
            let to_ty = obj.borrow().ty.get_type();
            if ty == Some(&to_ty) {
                self.assign_new(from.map(|(from, _)| from), to);
                continue;
            }
            self.assign_new(None, to);
            let content = Content::new(self.p, &to_ty);
            if let Some((from, is_borrowed)) = from.filter(|_| content.can_hold_any()) {
                self.emit(Step::Take {
                    from,
                    to,
                    content,
                    is_borrowed,
                });
            }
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
            PatternKind::At(variable, _) => {
                self.move_into_pattern(place, is_variable, variable, ty, token);
            }
            PatternKind::Constructor {
                fields: Some(fields),
                found,
                ..
            } if ty.referred().is_none() => {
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
            let ty = type_of(self.p, iter);
            if !ty.is_some_and(|ty| ty.element().is_some() || ty.referred().is_some()) {
                self.run(Some(items), iter.token, describe(iter), iter.token, false);
            }
            self.emit(Step::Use(items));
        }
        self.goto(after);
        self.enter_block();
        self.enter_loop(loop_seq, head, after);
        self.enter_scope();
        let is_borrowed = type_of(self.p, iter).is_some_and(|ty| ty.referred().is_some());
        let items = items.map(|items| (items, is_borrowed));
        self.bind_variables(&arm.pattern, None, items);
        self.value(&arm.body, None);
        self.leave_scope();
        self.leave_loop();
        self.goto(head);
        self.set_current(after);
        self.leave_scope();
    }
}
