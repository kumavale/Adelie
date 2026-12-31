//! .NETに渡した、`System.IDisposable`を実装しているクラスの値の所有権

use crate::analysis::flow::{Check, FlowChecker, Place, describe_place};
use crate::error::{Code, report_error};
use crate::program::callee::{Callee, CalleeCell};
use crate::program::types::Type;
use crate::syntax::ast::Node;
use crate::syntax::token::Token;
use std::collections::BTreeSet;
use std::rc::Rc;

impl<'p, 'a> FlowChecker<'p, 'a> {
    /// `callee`を呼び出す引数
    pub(super) fn visit_args(&mut self, args: &[Node], callee: &CalleeCell) {
        let callee = callee.borrow().clone();
        for (i, arg) in args.iter().enumerate() {
            let is_passed = arg.denotes_place()
                && callee.as_ref().is_some_and(|callee| {
                    self.type_of(arg)
                        .is_some_and(|ty| Callee::hands_over(callee, i, &ty))
                });
            if is_passed {
                self.visit_place(arg);
                self.hand_over(arg);
            } else {
                self.visit(arg);
            }
        }
    }

    /// 場所を表す式の値の所有権を、.NETに渡す。渡した後も、値を使うことはできる
    fn hand_over(&mut self, node: &Node) {
        let place = self.place(node);
        let reason = if let Some(owner) = self.find_drop_owner(node) {
            Some(format!("because `{owner}` implements `Drop`"))
        } else if place.as_ref().is_some_and(|place| self.is_captured(place)) {
            Some("because the closure may be called more than once".to_string())
        } else {
            self.container(node)
                .map(|container| format!("because it is in {container}"))
        };
        if let Some(reason) = reason {
            if self.should_report(Check::Move) {
                let name = describe_place(node);
                let at = self.p.at(node.token);
                report_error(
                    at,
                    Code::CannotPassToDotnet,
                    &format!("cannot pass the ownership of `{name}` to .NET, {reason}"),
                );
                at.help(&match name.strip_prefix('*') {
                    Some(reference) => {
                        format!("write `{reference}` to pass it without the ownership")
                    }
                    None => format!("write `&{name}` to pass it without the ownership"),
                });
            }
            return;
        }
        let Some(place) = place.filter(|_| self.check == Check::Move) else {
            return;
        };
        if !place.path.is_empty() {
            let mut obj = place.obj.borrow_mut();
            obj.moved_parts.insert(place.path.clone());
        }
        let id = Rc::as_ptr(&place.obj);
        let mut var = self.state.get(&id);
        var.passed.insert(place.path);
        self.state.vars.insert(id, var);

        // 既に作ったクロージャは、この後で呼び出すことがある
        let captured = self.created.iter().filter(|closure| {
            closure
                .captures
                .iter()
                .any(|capture| Rc::ptr_eq(&capture.obj, &place.obj))
        });
        for closure in captured.cloned().collect::<Vec<_>>() {
            let name = closure.func.name.clone();
            let is_silent = self.is_silent || self.reported_closures.contains(&name);
            let err_count = self.p.errors.borrow().err_count();
            let mut checker = self.closure_checker(&closure);
            checker.is_silent = is_silent;
            checker.is_repeated = true;
            checker.visit(&closure.func.statements.borrow());
            if self.p.errors.borrow().err_count() != err_count {
                self.reported_closures.insert(name);
            }
        }
    }

    /// `place`か、その一部の所有権を.NETに渡している場合は、`action`ができないので、エラーを報告する
    pub(super) fn check_owned(&mut self, token: &[Token], place: &Place, action: &str) {
        if !self.should_report(Check::Move) {
            return;
        }
        let var = self.state.get(&Rc::as_ptr(&place.obj));
        let is_passed = |passed: &&Vec<String>| {
            passed.starts_with(&place.path) || place.path.starts_with(passed)
        };
        let Some(passed) = var.passed.iter().find(is_passed) else {
            return;
        };
        let name = place.describe(passed);
        let whose = if *passed == place.path {
            "its ownership".to_string()
        } else {
            format!("the ownership of `{name}`")
        };
        let at = self.p.at(token);
        report_error(
            at,
            Code::OwnedByDotnet,
            &format!("cannot {action}, because {whose} was passed to .NET"),
        );
        at.help(&if *passed == place.path && action.starts_with("move") {
            format!("use `Shared::new(&{name})` to refer to the value without owning it")
        } else {
            format!("write `&{name}` when passing it to .NET, to keep the ownership")
        });
    }

    /// `node`を変更できるようにする。値を入れ替えると、.NETが使っている値の後始末をしてしまう
    pub(super) fn check_mutable_borrow(&mut self, node: &Node) {
        if let Some(place) = self.place(node) {
            let action = format!("borrow `{}` as mutable", place.describe(&place.path));
            self.check_owned(node.token, &place, &action);
        }
    }

    /// `place`に新しい値を入れる。クロージャの中では、入っている値の所有権があるのかが分からない
    pub(super) fn assign_owned(&mut self, token: &[Token], place: &Place) {
        if self.is_captured(place) {
            let action = format!("assign to `{}` in a closure", place.describe(&place.path));
            self.check_owned(token, place, &action);
        }
    }
}

/// `as`で`from`型の値を`to`型に変換すると、値を移動するか
pub fn is_moved_by_cast(from: &Type, to: &Type) -> bool {
    match (from, to) {
        // `enum`の値を、番号に変換するだけ
        (Type::Enum(..), Type::Numeric(_)) => false,
        // .NETのクラスの値を、所有せずに使う
        (Type::Owned(_), to) => matches!(to, Type::Owned(_)),
        _ => true,
    }
}

/// `path`の部分に新しい値を入れた後で、移動したままの部分
pub(super) fn retain_outside(parts: &mut BTreeSet<Vec<String>>, path: &[String]) {
    parts.retain(|part| !part.starts_with(path));
}
