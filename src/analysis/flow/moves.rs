//! 値の移動

use crate::analysis::flow::{Assigned, Check, FlowChecker, Place, describe_place};
use crate::error::{e0000, e0027};
use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::object::Object;
use crate::program::traits::StdTrait;
use crate::program::types::Type;
use crate::syntax::ast::{Node, NodeKind, UnaryOpKind};
use crate::syntax::pattern::{Constructor, Pattern, PatternKind};
use crate::syntax::token::Token;
use std::borrow::Cow;
use std::cell::RefCell;
use std::rc::Rc;

impl<'p, 'a> FlowChecker<'p, 'a> {
    /// 変数に値が入っていない場合は、エラーを報告して`true`を返す。同じ変数のエラーは繰り返さない
    pub(super) fn check_assigned(&mut self, token: &[Token], obj: &Rc<RefCell<Object>>) -> bool {
        let id = Rc::as_ptr(obj);
        let is_error = self.state.get(&id).assigned != Assigned::Yes
            && self.should_report(Check::Assignment)
            && self.reported.insert(id);
        if is_error {
            e0027(self.p.at(token), &obj.borrow().name);
        }
        is_error
    }

    /// `is_target`は、代入の左辺かどうか。その場所自体は、移動した後でもよい
    pub(super) fn use_place(&mut self, place: &Place, is_target: bool) {
        self.check_assigned(place.token, &place.obj);
        let id = Rc::as_ptr(&place.obj);
        let var = self.state.get(&id);
        let moved = var.moved.iter().find(|moved| {
            if is_target {
                moved.len() < place.path.len() && place.path.starts_with(moved)
            } else {
                moved.starts_with(&place.path) || place.path.starts_with(moved)
            }
        });
        // クロージャが参照する変数を移動した後は、そのクロージャも使えない
        let by_closure = moved.is_none() && self.check == Check::Move && !is_target;
        let moved = moved.map(|moved| place.describe(moved)).or_else(|| {
            // 自分自身を呼び出すクロージャもあるので、同じものは繰り返さない
            let is_visiting = |name: &&String| {
                self.closures
                    .iter()
                    .any(|closure| closure.func.name == **name)
            };
            let names = var
                .closures
                .iter()
                .filter(|name| by_closure && !is_visiting(name))
                .collect::<Vec<_>>();
            names
                .into_iter()
                .find_map(|name| self.visit_closure_body(self.p.find_closure(name), true))
        });
        let Some(moved) = moved else { return };
        if self.should_report(Check::Move) && self.reported.insert(id) {
            e0000(
                self.p.at(place.token),
                &format!("use of moved value: `{moved}`"),
            );
            if by_closure {
                self.p.at(place.token).help(&format!(
                    "`{moved}` is used by the closure in `{}`",
                    place.obj.borrow().name
                ));
            } else if moved == place.obj.borrow().name && self.iterated.contains(&id) {
                self.p.at(place.token).help(&format!(
                    "to use it after the loop, iterate over a reference: `for .. in &{moved}`"
                ));
            } else if moved == place.obj.borrow().name
                && let Some(help) = self.p.suggest_copy(&place.obj.borrow().ty.get_type())
            {
                self.p.at(place.token).help(&help);
            }
        }
        if self.state.is_reachable {
            self.moved_value.get_or_insert(moved);
        }
    }

    /// 場所を表す式の値を使った後の処理。必要な場合は、その場所を移動した状態にする
    pub(super) fn move_out(&mut self, node: &Node) {
        self.move_out_or(node, |_| {
            "use `.clone()` to pass a copy of the value".to_string()
        });
    }

    /// `help`は、値を移動できない場合の説明を、その場所の書き方から作る
    pub(super) fn move_out_or(&mut self, node: &Node, help: impl Fn(&str) -> String) {
        let Some(ty) = self.type_of(node) else { return };
        // 変数の一部の場合は、コピーしても問題がなければ移動しない
        let is_variable = matches!(node.kind, NodeKind::Variable { .. });
        if self.p.is_copy(&ty) || !is_variable && !has_shared_content(self.p, &ty, &mut vec![]) {
            return;
        }
        // `rt`の関数は、移動した後の場所に別の値を入れるか、その場所を使えなくする
        if !is_variable && self.p.is_in_runtime() {
            return;
        }
        if let Some(owner) = self.find_drop_owner(node) {
            return self.report_drop_owner(node.token, &ty, &owner);
        }
        if let Some(container) = self.move_from(node, node.token, &[]) {
            e0000(
                self.p.at(node.token),
                &format!("cannot move a value of type `{ty}` out of {container}"),
            );
            if self.p.implements(&ty, StdTrait::Clone) {
                self.p.at(node.token).help(&help(&describe_place(node)));
            }
        }
    }

    /// フィールドを表す式`node`を含む値のうち、`Drop`を実装しているものの型
    pub(super) fn find_drop_owner(&self, node: &Node) -> Option<Type> {
        let expr = match &node.kind {
            NodeKind::Field { expr, derefs, .. } => expr.dereferenced(derefs),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => Cow::Borrowed(&**expr),
            _ => return None,
        };
        let ty = self.type_of(&expr)?;
        if self.p.implements_drop(&ty) {
            return Some(ty);
        }
        self.find_drop_owner(&expr)
    }

    /// `Drop`を実装している値の一部を移動すると、`drop`で使えなくなる
    fn report_drop_owner(&self, token: &[Token], ty: &Type, owner: &Type) {
        if self.should_report(Check::Move) {
            e0000(
                self.p.at(token),
                &format!(
                    "cannot move a value of type `{ty}` out of `{owner}`, because `{owner}` implements `Drop`"
                ),
            );
            self.p.at(token).help(
                "use a reference to it, or `std::mem::replace` to put another value in its place",
            );
        }
    }

    /// 場所を表す式`node`の、`path`の部分を移動した状態にする。
    /// 値を移動できない場所にあり、エラーを報告する必要がある場合は、その場所の説明を返す
    fn move_from(&mut self, node: &Node, token: &[Token], path: &[String]) -> Option<&'static str> {
        if let Some(mut place) = self.place(node) {
            place.path.extend_from_slice(path);
            if self.is_captured(&place) {
                if self.should_report(Check::Move) {
                    e0000(
                        self.p.at(token),
                        &format!(
                            "cannot move `{}` out of a closure",
                            place.describe(&place.path)
                        ),
                    );
                    self.p
                        .at(token)
                        .help("the closure may be called more than once");
                }
                return None;
            }
            let action = format!("move `{}`", place.describe(&place.path));
            self.check_owned(token, &place, &action);
            if self.check == Check::Move && !place.path.is_empty() {
                let mut obj = place.obj.borrow_mut();
                obj.moved_parts.insert(place.path.clone());
            }
            let id = Rc::as_ptr(&place.obj);
            let mut var = self.state.get(&id);
            var.moved.insert(place.path);
            self.state.vars.insert(id, var);
            return None;
        }
        self.container(node)
            .filter(|_| self.should_report(Check::Move))
    }

    /// 条件が成り立たない場合は、次の分岐で値を調べるので、条件の中では、パターンの変数の値を移動できない
    pub(super) fn check_moved_in_guard(&mut self, pattern: &Pattern, token: &[Token]) {
        for obj in pattern.variables() {
            let id = Rc::as_ptr(obj);
            let mut var = self.state.get(&id);
            if !var.moved.is_empty() {
                if self.should_report(Check::Move) {
                    e0000(
                        self.p.at(token),
                        &format!(
                            "cannot move `{}` in the condition of an arm",
                            obj.borrow().name
                        ),
                    );
                    self.p.at(token).help(
                        "the value is still needed by the next arms when the condition is false",
                    );
                }
                var.moved.clear();
                self.state.vars.insert(id, var);
            }
        }
    }

    /// `expr`の値を、`pattern`の変数に移動する。`ty`は、`pattern`で調べる値の型。
    /// `path`は、`expr`の値の中での、その値の場所。全体の場合は`None`
    pub(super) fn move_into_pattern(
        &mut self,
        expr: &Node,
        pattern: &Pattern,
        ty: &Type,
        path: Option<&[String]>,
    ) {
        match &pattern.kind {
            PatternKind::Variable(_) => {
                let Some(path) = path else {
                    return self.move_out(expr);
                };
                if self.p.is_copy(ty) || !has_shared_content(self.p, ty, &mut vec![]) {
                    return;
                }
                if let Some(container) = self.move_from(expr, pattern.token, path) {
                    e0000(
                        self.p.at(pattern.token),
                        &format!("cannot move a value of type `{ty}` out of {container}"),
                    );
                    self.p
                        .at(pattern.token)
                        .help("to use it without moving, match on a reference: `match &x { .. }`");
                }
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
                let moved = pattern.variables().into_iter().find_map(|obj| {
                    let ty = obj.borrow().ty.get_type();
                    has_shared_content(self.p, &ty, &mut vec![]).then_some(ty)
                });
                if let Some(moved) = moved
                    && self.p.implements_drop(ty)
                {
                    return self.report_drop_owner(pattern.token, &moved, ty);
                }
                for (field, pattern) in fields.zip(&constructor.fields(self.p, ty)) {
                    let mut path = path.unwrap_or_default().to_vec();
                    // `enum`の値の一部を移動した場合は、全体を使えなくする
                    if *constructor == Constructor::Struct {
                        path.push(field.borrow().name.clone());
                    }
                    self.move_into_pattern(
                        expr,
                        pattern,
                        &field.borrow().ty.get_type(),
                        Some(&path),
                    );
                }
            }
            PatternKind::Or(patterns) => patterns
                .iter()
                .for_each(|pattern| self.move_into_pattern(expr, pattern, ty, path)),
            _ => (),
        }
    }

    /// 調べているクロージャが、外側から参照している変数にある場所か
    pub(super) fn is_captured(&self, place: &Place) -> bool {
        self.closures
            .last()
            .is_some_and(|closure| closure.captures(&place.obj.borrow()))
    }

    /// 値を移動できない場所にある場合は、その場所の説明を返す
    pub(super) fn container(&self, node: &Node) -> Option<&'static str> {
        let expr = match &node.kind {
            NodeKind::Field { expr, derefs, .. } => expr.dereferenced(derefs),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => Cow::Borrowed(&**expr),
            NodeKind::ArrayRef { expr, .. } => {
                return Some(match self.type_of(expr)?.auto_deref() {
                    Type::Array(..) => "an array",
                    _ => "`Vec`",
                });
            }
            _ => return None,
        };
        if matches!(self.type_of(&expr)?, Type::Ptr(..)) {
            Some("a reference")
        } else {
            self.container(&expr)
        }
    }
}

/// コピーすると、`Vec`や`Box`の中身が共有されてしまう型か。`outer`は、`ty`をフィールドに持つ型
pub fn has_shared_content(p: &Program, ty: &Type, outer: &mut Vec<Type>) -> bool {
    match ty {
        _ if p.is_copy(ty) => false,
        // 型引数は、どの型になるか分からない
        Type::Vec(_) | Type::Array(..) | Type::Box(_) | Type::Owned(_) | Type::Param(_) => true,
        Type::Class(ClassKind::Struct, None, ..) | Type::Tuple(_) if !outer.contains(ty) => {
            outer.push(ty.clone());
            let fields = p.struct_fields(ty).unwrap_or_default();
            // `Drop`を実装している値をコピーすると、後始末を2回行ってしまう
            p.has_drop(ty)
                || fields
                    .iter()
                    .any(|field| has_shared_content(p, &field.borrow().ty.get_type(), outer))
        }
        _ => false,
    }
}
