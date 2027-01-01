//! 見つかった誤りの報告

use crate::analysis::borrow::solve::{NextUse, Problem};
use crate::analysis::borrow::{Access, Body, LoanId, Local, Place, Segment};
use crate::analysis::constant::report_changed;
use crate::error::{Code, not_mutable, report_error};
use crate::program::Program;
use crate::program::types::{RefKind, Type};
use crate::syntax::token::{Token, TokenKind};
use std::collections::HashSet;
use std::ops::Range;

/// 場所の、プログラムでの書き方
pub(super) fn describe(body: &Body, place: &Place) -> String {
    let name = match &body.locals[place.local] {
        Local::Variable(obj) | Local::Captured(obj) => {
            named(&obj.borrow().name).map(str::to_string)
        }
        Local::Constant(name) => Some(name.clone()),
        _ => None,
    };
    let mut text = name.unwrap_or("..".to_string());
    // フィールドや要素を使う時は、`*`を省略できる
    let mut derefs = 0;
    for segment in &place.path {
        match segment {
            Segment::Field(name) => text += &format!(".{name}"),
            Segment::Element => text += "[..]",
            Segment::Object | Segment::ReadOnly => (),
            Segment::Content | Segment::Target(_) => {
                derefs += 1;
                continue;
            }
        }
        derefs = 0;
    }
    "*".repeat(derefs) + &text
}

/// プログラムに書いた変数の名前。コンパイラが作った変数の場合は`None`
fn named(name: &str) -> Option<&str> {
    (!name.contains([':', '<', '$'])).then_some(name)
}

/// `place`の値を変更できない場合は、エラーを報告する。`action`は、変更する方法
pub(super) fn report_immutable(
    p: &Program,
    body: &Body,
    place: &Place,
    action: &str,
    token: &[Token],
) {
    let shared = Segment::Target(RefKind::Shared);
    let at = p.at(token);
    if place.is_readonly() {
        let name = describe(body, place);
        not_mutable(at, action, &format!("`{name}` is a `readonly` field"));
        return;
    }
    if let Some(end) = place.path.iter().rposition(|segment| *segment == shared) {
        let reference = Place {
            local: place.local,
            path: place.path[..end].to_vec(),
        };
        let name = describe(body, &reference);
        let name = if name.contains("..") && !name.contains("[..]") {
            "it".to_string()
        } else {
            format!("`{name}`")
        };
        not_mutable(at, action, &format!("{name} is a `&` reference"));
        let help = match &body.locals[place.local] {
            Local::Variable(obj) if end == 0 && obj.borrow().is_self() => {
                at.help("receive `&mut self` instead of `&self`");
                return at.fix_declaration(&obj.borrow());
            }
            Local::Variable(obj) if end == 0 && obj.borrow().is_param() => {
                match obj.borrow().ty.get_type() {
                    Type::Ptr(_, ty) => format!(
                        "receive `{}` instead of `{}`",
                        Type::Ptr(RefKind::Mut, ty.clone()),
                        obj.borrow().ty.get_type()
                    ),
                    _ => return,
                }
            }
            Local::Temporary { is_index: true } if end == 0 => {
                "`[..]` only refers to the value. Use the methods such as `modify` to change it"
                    .to_string()
            }
            _ => "create the reference with `&mut` instead of `&`".to_string(),
        };
        at.help(&help);
        return;
    }
    if place.is_target() {
        return;
    }
    if let Local::Constant(name) = &body.locals[place.local] {
        report_changed(at, action, name);
        return;
    }
    if let Local::Variable(obj) | Local::Captured(obj) = &body.locals[place.local]
        && !obj.borrow().is_mutable()
    {
        let name = &obj.borrow().name;
        not_mutable(at, action, &format!("`{name}` is not declared as mutable"));
        at.fix_declaration(&obj.borrow());
    }
}

/// `problems`を報告する
pub(super) fn report(p: &Program, body: &Body, problems: Vec<Problem>) {
    // 同じ場所の誤りは、1つだけ報告する
    let mut reported = HashSet::new();
    let mut moved = HashSet::new();
    let mut runs = vec![];
    for problem in problems {
        if !reported.insert(problem.token().as_ptr()) {
            continue;
        }
        // `functions.get_Item(1)()`のように、クロージャを取り出して呼び出す場合も、1つだけ報告する
        if let Problem::Conflict {
            access: Access::Run(_),
            token,
            loan,
            ..
        } = &problem
        {
            let is_same = |(other, range): &(LoanId, Range<*const Token>)| {
                let tokens = token.as_ptr_range();
                other == loan && tokens.start < range.end && range.start < tokens.end
            };
            if runs.iter().any(is_same) {
                continue;
            }
            runs.push((*loan, token.as_ptr_range()));
        }
        let at = p.at(problem.token());
        match problem {
            Problem::Conflict { .. } => report_conflict(p, body, problem),
            Problem::Reentry {
                loan, kind, other, ..
            } => {
                let (loan, other) = (&body.loans[loan], &body.loans[other]);
                let name = describe(body, &other.place);
                report_error(
                    at,
                    Code::BorrowConflict,
                    &conflict_message(&name, Access::Run(other.kind), kind),
                );
                at.help(&format!(
                    "the closure created at line {} uses `{}` while it calls the other closure",
                    line(loan.token),
                    describe(body, &loan.place)
                ));
            }
            Problem::Moved {
                place,
                loan,
                name,
                is_drop,
                ..
            } => {
                let place = describe(body, &place);
                if !moved.insert(place.clone()) {
                    continue;
                }
                report_error(
                    at,
                    Code::UseAfterMove,
                    &format!("use of moved value: `{place}`"),
                );
                let user = match name {
                    Some(name) => format!("the closure in `{name}`"),
                    None => format!(
                        "the closure created at line {}",
                        line(body.loans[loan].token)
                    ),
                };
                let reason = if is_drop {
                    ", which may be called when the value is dropped"
                } else {
                    ""
                };
                at.help(&format!("`{place}` is used by {user}{reason}"));
            }
            Problem::Return { loan, is_ref, .. } => {
                let borrowed = &body.loans[loan];
                let target = match &body.locals[borrowed.place.local] {
                    Local::Variable(obj) => format!("the local variable `{}`", obj.borrow().name),
                    _ => "a temporary value".to_string(),
                };
                if is_ref {
                    report_error(
                        at,
                        Code::DanglingReference,
                        &format!("cannot return a reference to {target}"),
                    );
                } else {
                    report_error(
                        at,
                        Code::DanglingReference,
                        &format!("cannot return a value that refers to {target}"),
                    );
                    let is_ref =
                        (borrowed.token.first()).is_some_and(|token| token.kind == TokenKind::And);
                    at.help(if is_ref {
                        "pass the value itself instead of a reference, or copy the items with `System::Linq::Enumerable::ToList`"
                    } else {
                        "use `.into_iter()` instead of `.iter()` to move the items"
                    });
                }
            }
            Problem::Shared { loan, .. } => {
                let name = describe(body, &body.loans[loan].place);
                report_error(
                    at,
                    Code::ThreadUnsafe,
                    &format!("the closure changes `{name}`, but it runs on another thread"),
                );
                at.help(
                    "return the result from the closure, or use the types in `std::sync`, such as `Mutex`",
                );
            }
            Problem::Changed {
                place,
                access,
                loan,
                ..
            } => {
                let name = describe(body, &place);
                let loan = &body.loans[loan];
                report_error(
                    at,
                    Code::ThreadUnsafe,
                    &match access {
                        Access::Run(_) => format!(
                            "the closure cannot change `{name}` because another thread may be using it"
                        ),
                        Access::Move => {
                            format!("cannot move `{name}` because another thread may be using it")
                        }
                        _ => {
                            format!("cannot change `{name}` because another thread may be using it")
                        }
                    },
                );
                at.help(&format!(
                    "the closure created at line {} uses `{}`. Copy the value to another variable for the closure, or use `std::sync::Mutex`",
                    line(loan.token),
                    describe(body, &loan.place)
                ));
            }
            Problem::Kept { place, loan, .. } => {
                let name = describe(body, &place);
                report_error(
                    at,
                    Code::ThreadUnsafe,
                    &format!(
                        "cannot use `{name}` on another thread, because another closure may change it at the same time"
                    ),
                );
                at.help(&format!(
                    "the closure created at line {} changes it. Copy the value to another variable first, or use `std::sync::Mutex`",
                    line(body.loans[loan].token)
                ));
            }
            Problem::Outside { is_dyn: true, .. } => {
                report_error(
                    at,
                    Code::DanglingReference,
                    "a `dyn` value that contains a reference cannot be used after the function",
                );
                at.help("store a copy of the value instead of the reference, such as `.clone()`");
            }
            Problem::Outside { .. } => {
                report_error(
                    at,
                    Code::DanglingReference,
                    "a closure that uses a reference cannot be used after the function",
                );
                at.help("clone the value before the closure, and use it instead of the reference");
            }
            Problem::Undeclared { param, .. } => {
                let name = describe(body, &Place::new(param));
                let implemented = body.implements.as_deref().unwrap_or_default();
                report_error(
                    at,
                    Code::DanglingReference,
                    &format!("cannot return a value that refers to `{name}`"),
                );
                at.help(&format!(
                    "the result of `{implemented}` does not refer to it in the declaration of the trait. Return a copy of the value instead, such as `.clone()`"
                ));
            }
            Problem::Itself { loan, .. } => {
                let place = describe(body, &body.loans[loan].place);
                let owner = describe(body, &Place::new(body.loans[loan].place.local));
                report_error(
                    at,
                    Code::DanglingReference,
                    &format!("cannot store a reference to `{place}` in `{owner}` itself"),
                );
                at.help("store a copy of the value instead, such as `.clone()`");
            }
        }
    }
}

fn line(token: &[Token]) -> usize {
    token.first().map_or(0, |token| token.line)
}

fn report_conflict(p: &Program, body: &Body, problem: Problem) {
    let Problem::Conflict {
        place,
        access,
        token,
        loan,
        holder,
        next_use,
        is_drop,
    } = problem
    else {
        return;
    };
    let loan = &body.loans[loan];
    let at = p.at(token);
    let name = describe(body, &place);
    let used_later = || {
        let created = format!("the reference created at line {}", line(loan.token));
        let reference = match &body.locals[holder] {
            Local::Variable(obj) | Local::Captured(obj) => {
                named(&obj.borrow().name).map(str::to_string)
            }
            _ => None,
        };
        match (reference, next_use) {
            (Some(name), Some(NextUse::At(next))) => {
                format!(
                    "{created} is used later through `{name}` at line {}",
                    line(next)
                )
            }
            (Some(name), Some(NextUse::Drop)) => {
                format!("{created} may be used when `{name}` is dropped")
            }
            _ => format!("{created} is still in use here"),
        }
    };
    if access == Access::End {
        match &body.locals[place.local] {
            Local::Variable(_) => {
                report_error(
                    at,
                    Code::DanglingReference,
                    &format!("`{name}` does not live long enough"),
                );
                at.help(&match next_use {
                    Some(NextUse::At(next)) => format!(
                        "the reference is used at line {}, after the block of `{name}` has ended",
                        line(next)
                    ),
                    _ => format!("the reference is used after the block of `{name}` has ended"),
                });
            }
            _ => {
                report_error(
                    at,
                    Code::DanglingReference,
                    "the temporary value does not live long enough",
                );
                at.help("store the value in a variable first: `let x = ..;`");
            }
        }
        return;
    }
    if matches!(body.locals[holder], Local::Matched) {
        let action = match access {
            Access::Move => format!("move `{name}`"),
            Access::Borrow(_) | Access::Reserve(_) => format!("borrow `{name}` as mutable"),
            Access::Run(_) => format!("change `{name}` with a closure"),
            _ => format!("assign to `{name}`"),
        };
        report_error(
            at,
            Code::BorrowConflict,
            &format!("cannot {action} in the condition of an arm"),
        );
        at.help("the value is still needed by the next arms when the condition is false");
        return;
    }
    report_error(
        at,
        Code::BorrowConflict,
        &conflict_message(&name, access, loan.kind),
    );
    let is_change = !matches!(
        access,
        Access::Read | Access::Borrow(RefKind::Shared) | Access::Reserve(RefKind::Shared)
    );
    at.help(&match &body.locals[holder] {
        Local::Iterated => format!(
            "the loop is iterating over `{}`{}",
            describe(body, &loan.place),
            if is_change {
                ". Change it after the loop, or `break` after changing it"
            } else {
                ""
            }
        ),
        _ if is_drop => format!(
            "the closure is called when the value is dropped, but {}",
            used_later()
        ),
        _ => used_later(),
    });
}

/// 種類が`kind`の参照があるために、`name`を使うことができないというエラー
fn conflict_message(name: &str, access: Access, kind: RefKind) -> String {
    let borrowed = if kind == RefKind::Mut {
        "mutably borrowed"
    } else {
        "borrowed"
    };
    match access {
        Access::Read | Access::End => {
            format!("cannot use `{name}` because it is {borrowed}")
        }
        Access::Write => format!("cannot assign to `{name}` because it is {borrowed}"),
        Access::Move => format!("cannot move `{name}` because it is {borrowed}"),
        Access::Borrow(RefKind::Shared) | Access::Reserve(RefKind::Shared) => {
            format!("cannot borrow `{name}` because it is {borrowed}")
        }
        Access::Borrow(RefKind::Mut) | Access::Reserve(RefKind::Mut) => {
            format!("cannot borrow `{name}` as mutable because it is already {borrowed}")
        }
        Access::Run(RefKind::Shared) => {
            format!("the closure cannot use `{name}` because it is {borrowed}")
        }
        Access::Run(RefKind::Mut) => {
            format!("the closure cannot change `{name}` because it is {borrowed}")
        }
    }
}
