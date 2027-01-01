//! 値の移動

use crate::analysis::flow::{Assigned, Check, FlowChecker, Place, describe_place};
use crate::error::{Code, Fix, Help, report_error, uninitialized};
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

/// パターンで調べる値の中で、変数に移動する値がある場所
pub(super) enum MatchedPart {
    Whole,
    /// フィールドを順番にたどったもの
    Field(Vec<String>),
    /// `enum`の値か、配列か`Vec`の中。フィールドだけではたどれないので、一部を移動した場合は、全体を使えなくする
    Inside(Vec<String>),
}

impl MatchedPart {
    /// `constructor`で作った値の、フィールド`name`の場所
    fn field(&self, constructor: &Constructor, name: &str) -> Self {
        let mut path = match self {
            MatchedPart::Whole => vec![],
            MatchedPart::Field(path) => path.clone(),
            MatchedPart::Inside(path) => return MatchedPart::Inside(path.clone()),
        };
        if *constructor != Constructor::Struct {
            return MatchedPart::Inside(path);
        }
        path.push(name.to_string());
        MatchedPart::Field(path)
    }
}

impl<'p, 'a> FlowChecker<'p, 'a> {
    /// 変数に値が入っていない場合は、エラーを報告して`true`を返す。同じ変数のエラーは繰り返さない
    pub(super) fn check_assigned(&mut self, token: &[Token], obj: &Rc<RefCell<Object>>) -> bool {
        let id = Rc::as_ptr(obj);
        let is_error = self.state.get(&id).assigned != Assigned::Yes
            && self.should_report(Check::Assignment)
            && self.reported.insert(id);
        if is_error {
            uninitialized(self.p.at(token), &obj.borrow().name);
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
        let Some(moved) = moved.map(|moved| place.describe(moved)) else {
            return;
        };
        if self.should_report(Check::Move) && self.reported.insert(id) {
            report_error(
                self.p.at(place.token),
                Code::UseAfterMove,
                &format!("use of moved value: `{moved}`"),
            );
            if moved == place.obj.borrow().name && self.iterated.contains(&id) {
                self.p.at(place.token).help(&format!(
                    "to use it after the loop, iterate over a reference: `for .. in &{moved}`"
                ));
            } else if moved == place.obj.borrow().name
                && let Some(help) = self.p.suggest_copy(&place.obj.borrow().ty.get_type())
            {
                self.p.at(place.token).suggest(help);
            }
        }
    }

    /// 場所を表す式の値を使った後の処理。必要な場合は、その場所を移動した状態にする
    pub(super) fn move_out(&mut self, node: &Node) {
        self.move_out_or(node, |_| {
            let fix = Fix::Expr("x.clone()".to_string());
            Help::new("use `.clone()` to pass a copy of the value", fix)
        });
    }

    /// `help`は、値を移動できない場合の説明を、その場所の書き方から作る
    pub(super) fn move_out_or(&mut self, node: &Node, help: impl Fn(&str) -> Help) {
        let Some(ty) = self.type_of(node) else { return };
        let is_variable = matches!(node.kind, NodeKind::Variable { .. });
        if self.p.is_copy(&ty) || !is_variable && !moves_from_place(self.p, &ty) {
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
            report_error(
                self.p.at(node.token),
                Code::CannotMove,
                &format!("cannot move a value of type `{ty}` out of {container}"),
            );
            if self.p.implements(&ty, StdTrait::Clone) {
                self.p.at(node.token).suggest(help(&describe_place(node)));
            } else if let Some(help) = self.p.suggest_copy(&ty) {
                self.p.at(node.token).suggest(help);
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
            report_error(
                self.p.at(token),
                Code::CannotMove,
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
                    report_error(
                        self.p.at(token),
                        Code::CannotMove,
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
            self.state.set(id, var);
            return None;
        }
        self.container(node)
            .filter(|_| self.should_report(Check::Move))
    }

    /// `patterns`で調べる、`ty`型の`expr`。値の一部を移動した後でも、パターンで使わない部分であればよい
    pub(super) fn visit_matched<'n, 'b: 'n>(
        &mut self,
        expr: &Node,
        ty: &Type,
        patterns: impl IntoIterator<Item = &'n Pattern<'b>>,
    ) {
        match self.place(expr) {
            Some(mut place) if !matches!(ty, Type::Ptr(..)) => {
                self.check_assigned(place.token, &place.obj);
                for pattern in patterns {
                    self.use_pattern(&mut place, pattern, ty);
                }
            }
            _ => self.visit_place(expr),
        }
    }

    /// `let _ = a;`の`a`。値を受け取らないので移動しない。既に移動していてもよい
    pub(super) fn visit_ignored(&mut self, node: &Node) {
        match self.place(node) {
            Some(place) => {
                self.check_assigned(place.token, &place.obj);
            }
            None => self.visit_place(node),
        }
    }

    /// `ty`型の値がある`place`のうち、`pattern`で使う部分を使う
    fn use_pattern(&mut self, place: &mut Place, pattern: &Pattern, ty: &Type) {
        match &pattern.kind {
            PatternKind::Wildcard => (),
            PatternKind::Or(patterns) => patterns
                .iter()
                .for_each(|pattern| self.use_pattern(place, pattern, ty)),
            PatternKind::Constructor { fields, found, .. }
                if *found.borrow() == Some(Constructor::Struct) =>
            {
                let Some(fields) = fields else { return };
                for (field, pattern) in fields.zip(&Constructor::Struct.fields(self.p, ty)) {
                    let field = field.borrow();
                    place.path.push(field.name.clone());
                    self.use_pattern(place, pattern, &field.ty.get_type());
                    place.path.pop();
                }
            }
            _ => self.use_place(place, false),
        }
    }

    /// 分岐の条件を調べる。条件の中で、`match`で調べる`expr`か、パターンの変数の値を移動した場合は、
    /// `analysis/borrow`でエラーを報告する。後ろでも報告しないように、移動していないことにする
    pub(super) fn visit_guard(&mut self, expr: &Node, pattern: &Pattern, guard: &Node) {
        let matched = self.place(expr).map(|place| {
            let id = Rc::as_ptr(&place.obj);
            (id, place.path, self.state.get(&id).moved)
        });
        self.visit(guard);
        for obj in pattern.variables() {
            let id = Rc::as_ptr(obj);
            let mut var = self.state.get(&id);
            var.moved.clear();
            self.state.set(id, var);
        }
        if let Some((id, path, before)) = matched {
            let mut var = self.state.get(&id);
            var.moved.retain(|moved| {
                before.contains(moved) || !moved.starts_with(&path) && !path.starts_with(moved)
            });
            self.state.set(id, var);
        }
    }

    /// `expr`の値を、`pattern`の変数に移動する。`ty`は、`pattern`で調べる値の型。
    pub(super) fn move_into_pattern(
        &mut self,
        expr: &Node,
        pattern: &Pattern,
        ty: &Type,
        part: &MatchedPart,
    ) {
        match &pattern.kind {
            PatternKind::Variable(_) => {
                let path = match part {
                    MatchedPart::Whole => return self.move_out(expr),
                    MatchedPart::Field(path) | MatchedPart::Inside(path) => path,
                };
                if self.p.is_copy(ty) || !moves_from_place(self.p, ty) {
                    return;
                }
                if let Some(container) = self.move_from(expr, pattern.token, path) {
                    report_error(
                        self.p.at(pattern.token),
                        Code::CannotMove,
                        &format!("cannot move a value of type `{ty}` out of {container}"),
                    );
                    self.p
                        .at(pattern.token)
                        .help("to use it without moving, match on a reference: `match &x { .. }`");
                }
            }
            PatternKind::At(variable, _) => self.move_into_pattern(expr, variable, ty, part),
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
                    moves_from_place(self.p, &ty).then_some(ty)
                });
                if let Some(moved) = moved
                    && self.p.implements_drop(ty)
                {
                    return self.report_drop_owner(pattern.token, &moved, ty);
                }
                for (field, pattern) in fields.zip(&constructor.fields(self.p, ty)) {
                    let field = field.borrow();
                    let part = part.field(constructor, &field.name);
                    self.move_into_pattern(expr, pattern, &field.ty.get_type(), &part);
                }
            }
            PatternKind::Or(patterns) => patterns
                .iter()
                .for_each(|pattern| self.move_into_pattern(expr, pattern, ty, part)),
            _ => (),
        }
    }

    /// 調べているクロージャが、外側から参照している変数にある場所か
    pub(super) fn is_captured(&self, place: &Place) -> bool {
        self.closure
            .as_ref()
            .is_some_and(|closure| closure.captures(&place.obj.borrow()))
    }

    /// 値を移動できない場所にある場合は、その場所の説明を返す
    pub(super) fn container(&self, node: &Node) -> Option<&'static str> {
        let expr = match &node.kind {
            NodeKind::Path { .. } => return node.constant().map(|_| "a constant"),
            NodeKind::Field { expr, derefs, .. } => expr.dereferenced(derefs),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => Cow::Borrowed(&**expr),
            NodeKind::ArrayRef { .. } if node.index_call().is_some() => return Some("a reference"),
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

/// 変数の一部や参照の先にある値を使う場合に、コピーせずに移動する型か。
/// フィールドのない`enum`は、コピーしても動作が変わらないので、`Copy`を実装していなくてもよい
pub fn moves_from_place(p: &Program, ty: &Type) -> bool {
    match ty {
        _ if p.is_copy(ty) => false,
        Type::Class(ClassKind::Struct, None, ..) => true,
        // 型引数は、どの型になるか分からない
        Type::Vec(_)
        | Type::Array(..)
        | Type::Box(_)
        | Type::Owned(_)
        | Type::Dyn(_)
        | Type::Param(_) => true,
        Type::Tuple(types) => types.iter().any(|ty| moves_from_place(p, &ty.get_type())),
        _ => false,
    }
}
