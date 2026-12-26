//! 値の移動と、参照を返せるか

use crate::analysis::flow::loops::LoopExits;
use crate::analysis::flow::{
    Assigned, Check, FlowChecker, Place, describe_place, path_of, takes_self_value,
};
use crate::error::{e0000, e0027};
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

    /// `for`で繰り返している`Vec`の長さを変えた後で、ループの先頭に戻る場合は、エラーにする
    pub(super) fn check_resizing(&mut self, token: &[Token], receiver: &Node) {
        let Some(receiver) = path_of(receiver) else {
            return;
        };
        for LoopExits { loop_seq, iter, .. } in &self.loops {
            if iter.as_ref() == Some(&receiver)
                && !self.state.resized.iter().any(|(seq, _)| seq == loop_seq)
            {
                self.state.resized.push((*loop_seq, token.to_vec()));
            }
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
        if self.p.is_copy(&ty) || !is_variable && !self.has_shared_content(&ty, &mut vec![]) {
            return;
        }
        // `rt`の関数は、移動した後の場所に別の値を入れるか、その場所を使えなくする
        if !is_variable && self.p.is_in_runtime() {
            return;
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
                if self.p.is_copy(ty) || !self.has_shared_content(ty, &mut vec![]) {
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

    /// コピーすると、`Vec`や`Box`の中身が共有されてしまう型か。`outer`は、`ty`をフィールドに持つ型
    fn has_shared_content(&self, ty: &Type, outer: &mut Vec<Type>) -> bool {
        match ty {
            _ if self.p.is_copy(ty) => false,
            // 型引数は、どの型になるか分からない
            Type::Vec(_) | Type::Box(_) | Type::Param(_) => true,
            Type::Class(ClassKind::Struct, None, ..) if !outer.contains(ty) => {
                outer.push(ty.clone());
                let fields = self.p.struct_fields(ty).unwrap_or_default();
                fields
                    .iter()
                    .any(|field| self.has_shared_content(&field.borrow().ty.get_type(), outer))
            }
            _ => false,
        }
    }

    /// 値を移動できない場所にある場合は、その場所の説明を返す
    fn container(&self, node: &Node) -> Option<&'static str> {
        let expr = match &node.kind {
            NodeKind::Field { expr, derefs, .. } => expr.dereferenced(derefs),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => Cow::Borrowed(&**expr),
            NodeKind::ArrayRef { .. } => return Some("`Vec`"),
            _ => return None,
        };
        if matches!(self.type_of(&expr)?, Type::Ptr(_)) {
            Some("a reference")
        } else {
            self.container(&expr)
        }
    }

    /// 関数が返す式が、関数が終わるとなくなる値の参照の場合は、エラーを報告する
    pub(super) fn check_returned(&self, node: &Node) {
        match &node.kind {
            NodeKind::Block { stmts } => {
                if let Some(last) = stmts.last() {
                    self.check_returned(last);
                }
            }
            NodeKind::If { then, els, .. } => {
                self.check_returned(then);
                if let Some(els) = els {
                    self.check_returned(els);
                }
            }
            NodeKind::Match { arms, .. } => {
                arms.iter().for_each(|arm| self.check_returned(&arm.body))
            }
            _ => {
                if let Some(target) = self.local_target(node)
                    && self.should_report(Check::Move)
                {
                    e0000(
                        self.p.at(node.token),
                        &format!("cannot return a reference to {target}"),
                    );
                }
            }
        }
    }

    /// 参照の値が、関数が終わるとなくなる値を指している場合は、その値の説明を返す。
    /// 関数が返す参照は、引数の参照と同じ値を指している可能性がある
    pub(super) fn local_target(&self, node: &Node) -> Option<String> {
        if let NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref,
            expr,
        } = &node.kind
        {
            return self.local_owner(expr);
        }
        if !matches!(self.type_of(node)?, Type::Ptr(_)) {
            return None;
        }
        match &node.kind {
            NodeKind::Variable { obj } => self.state.get(&Rc::as_ptr(obj)).local_target,
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => self.local_target(expr),
            NodeKind::Call { args, .. } | NodeKind::CallValue { args, .. } => {
                args.iter().find_map(|arg| self.local_target(arg))
            }
            NodeKind::Method {
                expr,
                args,
                callee,
                derefs,
                ..
            } => {
                let receiver = if takes_self_value(callee) {
                    None
                } else {
                    self.local_receiver(&expr.dereferenced(derefs))
                };
                receiver.or_else(|| args.iter().find_map(|arg| self.local_target(arg)))
            }
            NodeKind::Block { stmts } => self.local_target(stmts.last()?),
            NodeKind::If { then, els, .. } => self
                .local_target(then)
                .or_else(|| self.local_target(els.as_ref()?)),
            NodeKind::Match { arms, .. } => {
                arms.iter().find_map(|arm| self.local_target(&arm.body))
            }
            _ => None,
        }
    }

    /// `&expr`が指す値が、関数が終わるとなくなる場合は、その値の説明を返す
    fn local_owner(&self, node: &Node) -> Option<String> {
        match &node.kind {
            // クロージャが参照する変数は、関数が終わっても残る
            NodeKind::Variable { obj } if obj.borrow().cell.is_some() => None,
            NodeKind::Variable { obj } => {
                Some(format!("the local variable `{}`", obj.borrow().name))
            }
            NodeKind::Field { expr, derefs, .. } => self.local_receiver(&expr.dereferenced(derefs)),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => self.local_target(expr),
            NodeKind::ArrayRef { .. } => None,
            _ => Some("a temporary value".to_string()),
        }
    }

    /// `expr.field`や`expr.method()`の`expr`が、関数が終わるとなくなる値の場合は、その値の説明を返す
    fn local_receiver(&self, node: &Node) -> Option<String> {
        match self.type_of(node) {
            Some(Type::Ptr(_)) => self.local_target(node),
            Some(Type::Class(ClassKind::Class | ClassKind::NestedClass(_), ..)) => None,
            _ => self.local_owner(node),
        }
    }
}
