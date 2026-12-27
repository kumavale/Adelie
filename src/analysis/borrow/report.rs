//! 見つかった誤りの報告

use crate::analysis::borrow::solve::Problem;
use crate::analysis::borrow::{Access, Body, Local, Place, Segment};
use crate::error::{e0000, e0030};
use crate::program::Program;
use crate::program::types::{RefKind, Type};
use crate::syntax::token::Token;
use std::collections::HashSet;

/// 場所の、プログラムでの書き方
pub(super) fn describe(body: &Body, place: &Place) -> String {
    let name = match &body.locals[place.local] {
        Local::Variable(obj) | Local::Captured(obj) => {
            named(&obj.borrow().name).map(str::to_string)
        }
        _ => None,
    };
    let mut text = name.unwrap_or("..".to_string());
    // フィールドや要素を使う時は、`*`を省略できる
    let mut derefs = 0;
    for segment in &place.path {
        match segment {
            Segment::Field(name) => text += &format!(".{name}"),
            Segment::Element => text += "[..]",
            Segment::Object => (),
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
        e0030(at, action, &format!("{name} is a `&` reference"));
        let help = match &body.locals[place.local] {
            Local::Variable(obj) if end == 0 && obj.borrow().is_self() => {
                "receive `&mut self` instead of `&self`".to_string()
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
            _ => "create the reference with `&mut` instead of `&`".to_string(),
        };
        at.help(&help);
        return;
    }
    if place.is_target() {
        return;
    }
    if let Local::Variable(obj) | Local::Captured(obj) = &body.locals[place.local]
        && !obj.borrow().is_mutable()
    {
        let name = &obj.borrow().name;
        e0030(at, action, &format!("`{name}` is not declared as mutable"));
    }
}

/// `problems`を報告する
pub(super) fn report(p: &Program, body: &Body, problems: Vec<Problem>) {
    // 同じ場所の誤りは、1つだけ報告する
    let mut reported = HashSet::new();
    for problem in problems {
        let (Problem::Conflict { token, .. } | Problem::Return { token, .. }) = &problem;
        if !reported.insert(token.as_ptr()) {
            continue;
        }
        match problem {
            Problem::Conflict { .. } => report_conflict(p, body, problem),
            Problem::Return {
                loan,
                is_ref,
                token,
            } => {
                let borrowed = &body.loans[loan];
                let target = match &body.locals[borrowed.place.local] {
                    Local::Variable(obj) => format!("the local variable `{}`", obj.borrow().name),
                    _ => "a temporary value".to_string(),
                };
                let at = p.at(token);
                if is_ref {
                    e0000(at, &format!("cannot return a reference to {target}"));
                } else {
                    e0000(
                        at,
                        &format!("cannot return a value that refers to {target}"),
                    );
                    at.help("use `.into_iter()` instead of `.iter()` to move the items");
                }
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
    } = problem
    else {
        return;
    };
    let loan = &body.loans[loan];
    let at = p.at(token);
    let name = describe(body, &place);
    let by_mut = loan.kind == RefKind::Mut;
    let borrowed = if by_mut {
        "mutably borrowed"
    } else {
        "borrowed"
    };
    let used_later = || {
        let created = format!("the reference created at line {}", line(loan.token));
        let reference = match &body.locals[holder] {
            Local::Variable(obj) | Local::Captured(obj) => {
                named(&obj.borrow().name).map(str::to_string)
            }
            _ => None,
        };
        match (reference, next_use) {
            (Some(name), Some(next)) => {
                format!(
                    "{created} is used later through `{name}` at line {}",
                    line(next)
                )
            }
            _ => format!("{created} is still in use here"),
        }
    };
    if access == Access::End {
        match &body.locals[place.local] {
            Local::Variable(_) => {
                e0000(at, &format!("`{name}` does not live long enough"));
                at.help(&match next_use {
                    Some(next) => format!(
                        "the reference is used at line {}, after the block of `{name}` has ended",
                        line(next)
                    ),
                    None => format!("the reference is used after the block of `{name}` has ended"),
                });
            }
            _ => {
                e0000(at, "the temporary value does not live long enough");
                at.help("store the value in a variable first: `let x = ..;`");
            }
        }
        return;
    }
    e0000(
        at,
        &match access {
            Access::Read | Access::End => {
                format!("cannot use `{name}` because it is {borrowed}")
            }
            Access::Write => format!("cannot assign to `{name}` because it is {borrowed}"),
            Access::Move => format!("cannot move `{name}` because it is {borrowed}"),
            Access::Borrow(RefKind::Shared) => {
                format!("cannot borrow `{name}` because it is {borrowed}")
            }
            Access::Borrow(RefKind::Mut) => {
                format!("cannot borrow `{name}` as mutable because it is already {borrowed}")
            }
            Access::Run(RefKind::Shared) => {
                format!("the closure cannot use `{name}` because it is {borrowed}")
            }
            Access::Run(RefKind::Mut) => {
                format!("the closure cannot change `{name}` because it is {borrowed}")
            }
        },
    );
    let is_change = !matches!(access, Access::Read | Access::Borrow(RefKind::Shared));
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
        _ => used_later(),
    });
}
