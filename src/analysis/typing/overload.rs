//! 引数の変換だけでは、呼び出す.NETの関数が1つに決まらない場合の処理

use crate::analysis::typing::call::describe_params;
use crate::error::{Code, Location, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::types::{RRType, Type};

/// クロージャの仮引数の型を決めるために使う候補。`available`のうち、引数の変換が最も小さく、最も継承先の型にあるもの。
/// 例えば`Task<T>`の`ContinueWith`は、継承元の`Task`のものよりも優先する
pub(super) fn most_derived(available: &[(usize, Callee)]) -> impl Iterator<Item = &Callee> {
    let cost = available.iter().map(|(cost, _)| *cost).min();
    let mut candidates = (available.iter())
        .filter(move |(other, _)| Some(*other) == cost)
        .map(|(_, candidate)| candidate)
        .peekable();
    let owner = candidates.peek().map(|candidate| &candidate.owner);
    candidates.filter(move |candidate| Some(&candidate.owner) == owner)
}

/// 同じ大きさの変換で引数を渡せる`l`と`r`の、どちらを呼び出すのかが決まらないか
pub(super) fn is_ambiguous(p: &Program, l: &Callee, r: &Callee, arguments: &[RRType]) -> bool {
    let (Some(l_owner), Some(r_owner)) = (&l.owner, &r.owner) else {
        return false;
    };
    if l_owner != r_owner {
        // 継承関係のないインターフェイスにある、同じ引数のメソッド
        return l.params == r.params && p.conversion(l_owner, r_owner).is_none();
    }
    let mut is_better = [false; 2];
    for (i, argument) in arguments.iter().enumerate() {
        let (Some(l), Some(r)) = (l.param(i), r.param(i)) else {
            return false;
        };
        let (l, r) = (l.get_type(), r.get_type());
        if !is_comparable(&argument.get_type()) || !is_comparable(&l) || !is_comparable(&r) {
            return false;
        }
        if l == r {
            continue;
        }
        // より具体的な型を受け取る方を優先する
        match (
            p.conversion(&l, &r).is_some(),
            p.conversion(&r, &l).is_some(),
        ) {
            (true, false) => is_better[0] = true,
            (false, true) => is_better[1] = true,
            // リテラルは、`Type::literal_distance`で決めた順に優先する
            _ if l.dotnet_name().is_some() && r.dotnet_name().is_some() => (),
            _ => return true,
        }
    }
    is_better == [true; 2]
}

/// どちらの仮引数が具体的なのかを、型だけから判断できるか
fn is_comparable(ty: &Type) -> bool {
    !ty.has_unknown()
        && !matches!(
            ty,
            Type::Closure(..)
                | Type::Fn(..)
                | Type::Action(..)
                | Type::ForeignArray(_)
                | Type::Array(..)
                | Type::Vec(_)
                | Type::Ptr(..)
                | Type::Never
        )
}

pub(super) fn report_ambiguity(at: Location, name: &str, l: &Callee, r: &Callee) {
    let report = |l: String, r: String, reason: &str| {
        report_error(
            at,
            Code::AmbiguousOverload,
            &format!("the call of `{name}` is ambiguous, because both {l} and {r} {reason}"),
        );
    };
    if let (Some(l), Some(r)) = (&l.owner, &r.owner)
        && l != r
    {
        report(format!("`{l}`"), format!("`{r}`"), "have it");
        at.help(&format!(
            "choose one of them with `as`, such as `(x as {l}).{name}(..)`"
        ));
    } else {
        let (l, r) = (describe_params(&l.params), describe_params(&r.params));
        report(l, r, "can take the arguments");
        at.help("convert an argument with `as` to choose one of them");
    }
}
