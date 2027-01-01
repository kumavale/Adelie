//! `match`の分岐が、全ての値に当てはまるかと、実行されない分岐がないかを調べる
//!
//! パターンの表を、1列目の値の種類ごとに分けていき、どの行にも当てはまらない値を探す

use crate::analysis::typing::pattern::name_without_args;
use crate::analysis::typing::try_op::Fallible;
use crate::error::{Code, Fix, report_error};
use crate::program::Program;
use crate::program::constant::ConstantValue;
use crate::program::member::list_items;
use crate::program::object::Object;
use crate::program::types::{Float, Type};
use crate::syntax::ast::{Node, NodeKind};
use crate::syntax::pattern::{Arm, Constructor, ListShape, MatchKind, Pattern, PatternKind};
use crate::syntax::token::{Delimiter, Token};
use std::cell::{Cell, OnceCell, RefCell};
use std::rc::Rc;

/// 探す値の数の上限
const LIMIT: usize = 100;

/// エラーに表示する値の数
const SHOWN: usize = 3;

/// 1つの`match`を調べる時に、表の中のパターンを見る回数の上限。
/// 組み合わせの多いパターンでは、指数的に時間がかかることがある。
/// 分岐ごとに、その上にある全ての分岐と比べるので、分岐の数の2乗を加える
const MAX_STEPS: usize = 10_000_000;

/// エラーに表示する、サロゲートの文字の先頭
const SURROGATE: &str = "U+";

/// 値のない型かを調べる時に、中を見る型の数の上限。自分自身を含む型もある
const MAX_TYPES: usize = 1000;

/// 変数の名前などを取り除いたパターン
#[derive(Clone, Debug)]
enum Pat {
    Any,
    /// 値の種類と、そのフィールド
    Kind(Kind, Vec<Pat>),
    Or(Vec<Pat>),
}

/// 値の種類
#[derive(Clone, Debug, PartialEq)]
enum Kind {
    /// 構造体か、`()`か、タプル
    Struct,
    /// フィールドのある`enum`の、値の番号
    Variant(usize),
    /// 配列か`Vec`の、長さと、パターンで調べる要素
    List(ListShape),
    /// 整数、文字、`bool`、フィールドのない`enum`の、連続した値
    Range(i128, i128),
    /// 種類を数えられない値。エラーに表示する書き方で表す
    Constant(String),
    /// 他のパターンと比べられないもの
    Opaque,
}

impl Kind {
    /// `part`の全ての値を含むか
    fn contains(&self, part: &Kind) -> bool {
        match (self, part) {
            (Kind::Range(begin, end), Kind::Range(part_begin, part_end)) => {
                begin <= part_begin && part_end <= end
            }
            // 同じ要素を調べられる場合だけ含む。`part`は、`split`によって、`self`より多くの要素を調べる
            (Kind::List(shape), Kind::List(part)) if shape.has_rest && part.has_rest => {
                shape.front <= part.front && shape.back <= part.back
            }
            (Kind::List(shape), Kind::List(part)) => !part.has_rest && shape.accepts(part.count()),
            (Kind::Opaque, _) => false,
            _ => self == part,
        }
    }
}

/// `match`の分岐を調べて、誤りがある場合はエラーを報告する。`ty`は調べる値の型、`token`はその式
pub fn check_arms(p: &Program, kind: MatchKind, token: &[Token], ty: &Type, arms: &[Arm]) {
    let ty = ty.clone().auto_deref();
    if ty == Type::Never
        || arms.is_empty() && kinds_of(p, &ty).is_some_and(|kinds| kinds.is_empty())
    {
        return;
    }
    if arms.is_empty() {
        report_error(
            p.at(token),
            Code::NonExhaustivePatterns,
            &format!("non-exhaustive patterns: there are no arms for the values of type `{ty}`"),
        );
        return p.at(token).help("add `_ => ..` for all the values");
    }
    let reachable = Search::new(p, false, arms.len());
    let mut rows = vec![];
    let mut guarded = vec![];
    for (i, arm) in arms.iter().enumerate() {
        let mut own_rows: Vec<Vec<Pat>> = vec![];
        for pattern in arm.pattern.alternatives() {
            let Some(pat) = lower(p, pattern, &ty) else {
                return;
            };
            // `(x, _) | (_, x) if x > 0`は、1つ目で条件が成り立たない場合に、2つ目も試す
            let is_retried = arm.guard.is_some() && arm.pattern.has_variable_in_alternatives();
            let own_rows_above = if is_retried { &[][..] } else { &own_rows };
            let above = [&rows[..], own_rows_above].concat();
            let rest = reachable.uncovered(
                &above,
                std::slice::from_ref(&pat),
                std::slice::from_ref(&ty),
            );
            if reachable.report_too_complex(token) {
                return;
            }
            if rest.is_empty() {
                return match kind {
                    // `&&`の後ろでは、前の条件が成り立つ場合だけ使う変数を、宣言できる
                    MatchKind::IfLet {
                        is_chained: true, ..
                    } if i > 0 => (),
                    MatchKind::IfLet { .. } | MatchKind::WhileLet | MatchKind::Matches if i > 0 => {
                        report_irrefutable(p, kind, &arms[0].pattern)
                    }
                    MatchKind::LetElse if i > 0 => {
                        let at = p.at(arms[0].pattern.token);
                        report_error(
                            at,
                            Code::UnreachablePattern,
                            "this pattern matches all of the values, so the `else` block is never used",
                        );
                        at.help("remove `else` and its block");
                    }
                    _ => report_unreachable(p, pattern, arms),
                };
            }
            own_rows.push(vec![pat]);
        }
        if arm.guard.is_some() {
            &mut guarded
        } else {
            &mut rows
        }
        .extend(own_rows);
    }
    let exhaustive = Search::new(p, true, arms.len());
    let missing = exhaustive
        .uncovered(&rows, &[Pat::Any], std::slice::from_ref(&ty))
        .into_iter()
        .map(|mut values| values.remove(0))
        .collect::<Vec<_>>();
    if exhaustive.report_too_complex(token) || missing.is_empty() {
        return;
    }
    let shown = missing
        .iter()
        .take(SHOWN)
        .map(|value| format!("`{value}`"))
        .collect::<Vec<_>>();
    let list = match (&shown[..], missing.len()) {
        ([value], _) => format!("{value} is"),
        ([values @ .., last], count) if count <= SHOWN => {
            format!("{} and {last} are", values.join(", "))
        }
        (values, count) => {
            // 上限まで見つかった場合は、他にもある
            let or_more = if count >= LIMIT { " or" } else { "" };
            format!(
                "{} and {}{or_more} more are",
                values.join(", "),
                count - SHOWN
            )
        }
    };
    let irrefutable = match kind {
        MatchKind::For => Some((
            "`for`",
            "use a variable, and `if let` in the body of the loop",
        )),
        MatchKind::Let => Some((
            "`let`",
            "write what to do with the other values after `else`: `let .. = .. else { return };`",
        )),
        MatchKind::Assign => Some((
            "an assignment",
            "assign the variables in the body of `if let`",
        )),
        MatchKind::Param => Some((
            "a parameter",
            "use a variable, and `match` in the body of the function",
        )),
        _ => None,
    };
    if let Some((name, help)) = irrefutable {
        let at = p.at(arms[0].pattern.token);
        report_error(
            at,
            Code::NonExhaustivePatterns,
            &format!("the pattern of {name} must match all of the values, but {list} not covered"),
        );
        return at.help(help);
    }
    report_error(
        p.at(token),
        Code::NonExhaustivePatterns,
        &format!("non-exhaustive patterns: {list} not covered"),
    );
    rows.extend(guarded);
    let can_show = |value: &String| !value.contains(SURROGATE);
    let patterns = (missing.len() < LIMIT && missing.iter().all(can_show)).then(|| missing.clone());
    p.at(token).help(
        &if exhaustive.uncovered(&rows, &[Pat::Any], &[ty]).is_empty() {
            "the arms with `if` do not cover any values, because the condition may be false"
                .to_string()
        } else if missing[0] == "_" || missing[0].contains(SURROGATE) {
            "add `_ => ..` for all the other values".to_string()
        } else {
            format!(
                "add the arm `{} => ..`, or `_ => ..` for all the other values",
                missing[0]
            )
        },
    );
    let patterns = patterns.unwrap_or_else(|| vec!["_".to_string()]);
    p.at(token).fix(Fix::Arms(patterns));
}

/// `if let`か`while let`のパターンが、全ての値に当てはまることを報告する
fn report_irrefutable(p: &Program, kind: MatchKind, pattern: &Pattern) {
    let (name, help) = match kind {
        MatchKind::Matches => (
            "matches!",
            "use a pattern that does not match some of the values",
        ),
        MatchKind::WhileLet => (
            "while let",
            "use `loop { .. }`, or a pattern that does not match some of the values",
        ),
        _ if matches!(pattern.kind, PatternKind::Variable(_)) => (
            "if let",
            "declare the variable with `let`, or use a pattern that does not match some of the values",
        ),
        _ => (
            "if let",
            "use `match`, or a pattern that does not match some of the values",
        ),
    };
    let condition = if kind == MatchKind::Matches {
        "`matches!`".to_string()
    } else {
        format!("the condition of `{name}`")
    };
    report_error(
        p.at(pattern.token),
        Code::UnreachablePattern,
        &format!("{condition} is always true: this pattern matches all of the values"),
    );
    p.at(pattern.token).help(help);
}

/// 前の分岐が全ての値に当てはまるので、`pattern`を使わないことを報告する
fn report_unreachable(p: &Program, pattern: &Pattern, arms: &[Arm]) {
    report_error(
        p.at(pattern.token),
        Code::UnreachablePattern,
        "unreachable pattern: the patterns above match all of its values",
    );
    let is_above = |arm: &&Arm| {
        !arm.pattern
            .alternatives()
            .iter()
            .any(|other| std::ptr::eq(other, pattern))
    };
    let variable = arms
        .iter()
        .take_while(is_above)
        .filter(|arm| arm.guard.is_none())
        .find_map(|arm| match &arm.pattern.kind {
            PatternKind::Variable(obj) => Some(obj.borrow().name.clone()),
            _ => None,
        });
    if let Some(variable) = variable {
        p.at(pattern.token).help(&format!(
            "`{variable}` in the arm above is a variable, which matches all values"
        ));
    }
}

/// `ty`型の値を調べるパターンを、比べやすい形にする。誤りがある場合は、エラーを報告する
fn lower(p: &Program, pattern: &Pattern, ty: &Type) -> Option<Pat> {
    let ty = &ty.clone().auto_deref();
    let at = p.at(pattern.token);
    Some(match &pattern.kind {
        PatternKind::Wildcard => Pat::Any,
        PatternKind::Unit => Pat::Kind(Kind::Struct, vec![]),
        PatternKind::Variable(obj) => {
            let name = &obj.borrow().name;
            if p.variant_names(ty).contains(name) {
                let ty = name_without_args(ty);
                report_error(
                    at,
                    Code::AmbiguousName,
                    &format!(
                        "the variable `{name}` has the same name as a value of the enum `{ty}`"
                    ),
                );
                at.help(&format!("to match the value, write `{ty}::{name}`"));
                return None;
            }
            Pat::Any
        }
        PatternKind::At(variable, content) => {
            lower(p, variable, ty)?;
            lower(p, content, ty)?
        }
        PatternKind::Literal(node) => Pat::Kind(
            match &node.kind {
                NodeKind::Integer { num, .. } => Kind::Range(*num, *num),
                NodeKind::Float { ty, num } => Kind::Constant(normalize_float(num, &ty.get_type())),
                NodeKind::String { str, .. } => Kind::Constant(format!("{str:?}")),
                _ => unreachable!(),
            },
            vec![],
        ),
        PatternKind::Range {
            begin,
            end,
            is_inclusive,
        } => {
            let value = |node: &Node| match &node.kind {
                NodeKind::Integer { num, .. } => Some(*num),
                _ => match node.constant()?.value {
                    ConstantValue::Integer(num) => Some(num),
                    _ => None,
                },
            };
            let Some((min, max)) = bounds(ty) else {
                return Some(Pat::Kind(Kind::Opaque, vec![]));
            };
            let begin = begin.as_ref().and_then(|node| value(node)).unwrap_or(min);
            let end = end
                .as_ref()
                .and_then(|node| value(node))
                .map_or(max, |end| if *is_inclusive { end } else { end - 1 });
            if begin > end {
                report_error(
                    at,
                    Code::UnreachablePattern,
                    "this range contains no values",
                );
                return None;
            }
            Pat::Kind(Kind::Range(begin, end), vec![])
        }
        PatternKind::Constructor { fields, found, .. } => {
            let found = found.borrow();
            let constructor = found.as_ref()?;
            let kind = match constructor {
                Constructor::Value(_, field) => {
                    Kind::Range(field.value as i128, field.value as i128)
                }
                Constructor::Struct => Kind::Struct,
                Constructor::Variant(index) => Kind::Variant(*index),
                Constructor::List(shape) => match ty {
                    // 長さが決まっている場合は、全ての要素を調べるパターンと同じになる
                    Type::Array(_, Some(len)) if len.get() == shape.count() => {
                        Kind::List(ListShape::exact(shape.count()))
                    }
                    _ => Kind::List(*shape),
                },
                Constructor::Constant(constant) => match &constant.value {
                    ConstantValue::Integer(num) => Kind::Range(*num, *num),
                    ConstantValue::Float(num) => {
                        Kind::Constant(normalize_float(&format!("{num:?}"), &constant.ty))
                    }
                    ConstantValue::String(str) => Kind::Constant(format!("{str:?}")),
                    ConstantValue::Aggregate => unreachable!(),
                },
            };
            let types = constructor
                .fields(p, ty)
                .iter()
                .map(|field| field.borrow().ty.get_type())
                .collect::<Vec<_>>();
            let mut pats = vec![Pat::Any; types.len()];
            let indexes = (0..types.len()).collect::<Vec<_>>();
            for (i, pattern) in fields.iter().flat_map(|fields| fields.zip(&indexes)) {
                pats[i] = lower(p, pattern, &types[i])?;
            }
            Pat::Kind(kind, pats)
        }
        PatternKind::Or(patterns) => Pat::Or(
            patterns
                .iter()
                .map(|pattern| lower(p, pattern, ty))
                .collect::<Option<_>>()?,
        ),
    })
}

/// 整数か文字の型の、最小値と最大値
fn bounds(ty: &Type) -> Option<(i128, i128)> {
    match ty {
        Type::Numeric(ty) => Some(ty.range()),
        Type::Char => Some((0, u16::MAX as i128)),
        _ => None,
    }
}

/// `ty`型の値の種類。数えられない場合は`None`
fn kinds_of(p: &Program, ty: &Type) -> Option<Vec<Kind>> {
    if let Some((min, max)) = bounds(ty) {
        return Some(vec![Kind::Range(min, max)]);
    }
    let list = || {
        Some(vec![Kind::List(ListShape {
            front: 0,
            back: 0,
            has_rest: true,
        })])
    };
    match ty {
        Type::Unit => Some(vec![Kind::Struct]),
        Type::Bool => Some(vec![Kind::Range(0, 0), Kind::Range(1, 1)]),
        Type::Vec(_) | Type::Array(..) => list(),
        ty if ty.slice_item().is_some() => list(),
        // .NETの`enum`は、宣言していない値になることもある
        Type::Enum(None, ..) => {
            let mut kinds = vec![];
            for field in &p.find_enum(ty)?.fields {
                let kind = Kind::Range(field.value as i128, field.value as i128);
                if !kinds.contains(&kind) {
                    kinds.push(kind);
                }
            }
            Some(kinds)
        }
        _ => match p
            .find_class(ty)
            .and_then(|cl| cl.borrow().variants.as_ref().map(Vec::len))
        {
            Some(count) => Some((0..count).map(Kind::Variant).collect()),
            None => p.struct_fields(ty).map(|_| vec![Kind::Struct]),
        },
    }
}

/// `kind`のフィールドの型。参照の場合は、参照先の値を調べる
fn field_types(p: &Program, kind: &Kind, ty: &Type) -> Vec<Type> {
    let fields = match kind {
        Kind::Struct => Constructor::Struct.fields(p, ty),
        Kind::Variant(index) => p.variant_fields(ty, *index),
        Kind::List(shape) => list_items(ty, shape.count()),
        _ => vec![],
    };
    fields
        .iter()
        .map(|field| field.borrow().ty.get_type().auto_deref())
        .collect()
}

/// `kind`を、`used`のそれぞれに全体が含まれるか、全く含まれない部分に分ける。`ty`は、`kind`の値の型
fn split(kind: &Kind, used: &[Kind], ty: &Type) -> Vec<Kind> {
    let (begin, end) = match kind {
        Kind::Range(begin, end) => (begin, end),
        Kind::List(shape) if shape.has_rest => return split_list(*shape, used, ty),
        _ => return vec![kind.clone()],
    };
    let mut begins = vec![*begin];
    for kind in used {
        if let Kind::Range(used_begin, used_end) = kind {
            begins.extend(
                [*used_begin, used_end + 1]
                    .into_iter()
                    .filter(|value| begin < value && value <= end),
            );
        }
    }
    begins.sort();
    begins.dedup();
    let ends = begins.iter().skip(1).map(|begin| begin - 1).chain([*end]);
    begins
        .iter()
        .zip(ends)
        .map(|(begin, end)| Kind::Range(*begin, end))
        .collect()
}

/// `..`のある`shape`を、`used`のどのパターンにも書いていない長さになるまで、長さごとに分ける。
/// それより長い値では、`used`のどのパターンも、間にある要素を調べない
fn split_list(shape: ListShape, used: &[Kind], ty: &Type) -> Vec<Kind> {
    let (mut front, mut back, mut min) = (shape.front, shape.back, 0);
    for kind in used {
        if let Kind::List(used) = kind {
            if used.has_rest {
                front = front.max(used.front);
                back = back.max(used.back);
            } else {
                min = min.max(used.count() + 1);
            }
        }
    }
    let exact = |len: usize| Kind::List(ListShape::exact(len));
    let rest = |front: usize| {
        Kind::List(ListShape {
            front,
            back,
            has_rest: true,
        })
    };
    if let Type::Array(_, Some(len)) = ty {
        // 配列の長さは、1通りしかない
        let len = len.get();
        return if len < min || len <= front + back {
            vec![exact(len)]
        } else {
            vec![rest(front)]
        };
    }
    front = front.max(min.saturating_sub(back));
    let lens = shape.count()..front + back;
    lens.map(exact).chain([rest(front)]).collect()
}

/// `pat`のフィールドのパターン。`count`は、調べる値の種類のフィールドの数
fn fields_of(pat: &Pat, count: usize) -> Vec<Pat> {
    match pat {
        // `..`で省略した要素は、何にでも当てはまる
        Pat::Kind(Kind::List(shape), fields) => {
            let (front, back) = fields.split_at(shape.front);
            let skipped = vec![Pat::Any; count - fields.len()];
            [front, &skipped, back].concat()
        }
        Pat::Kind(_, fields) => fields.clone(),
        _ => vec![Pat::Any; count],
    }
}

/// `row`の1列目が`kind`の値に当てはまる場合は、1列目を、そのフィールドに置き換える
fn specialize(row: &[Pat], kind: &Kind, count: usize) -> Option<Vec<Pat>> {
    let is_matched = match &row[0] {
        Pat::Any => true,
        Pat::Kind(own, _) => own.contains(kind),
        Pat::Or(_) => false,
    };
    is_matched.then(|| [&fields_of(&row[0], count), &row[1..]].concat())
}

/// 1列目の`|`を、別々の行に分ける
fn expand(row: &[Pat]) -> Vec<Vec<Pat>> {
    match &row[0] {
        Pat::Or(pats) => pats
            .iter()
            .flat_map(|pat| expand(&[std::slice::from_ref(pat), &row[1..]].concat()))
            .collect(),
        _ => vec![row.to_vec()],
    }
}

/// パターンの表から、どの行にも当てはまらない値を探す
struct Search<'p, 'a> {
    p: &'p Program<'a>,
    /// これまでに表の中のパターンを見た回数
    steps: Cell<usize>,
    max_steps: usize,
    /// 値のない型を含む種類を除くか。`enum Never {}`の場合の`Some(_)`は、書かなくてもよいし、書いてもよい
    skips_empty: bool,
}

impl<'p, 'a> Search<'p, 'a> {
    fn new(p: &'p Program<'a>, skips_empty: bool, arms: usize) -> Self {
        Search {
            p,
            steps: Cell::new(0),
            max_steps: MAX_STEPS.saturating_add(arms.saturating_mul(arms)),
            skips_empty,
        }
    }

    /// 上限まで調べても終わらなかった場合は、エラーを報告する
    fn report_too_complex(&self, token: &[Token]) -> bool {
        let is_too_complex = self.steps.get() > self.max_steps;
        if is_too_complex {
            let at = self.p.at(token);
            report_error(
                at,
                Code::LimitExceeded,
                "the patterns for this value are too complex to check",
            );
            at.help("split the value into variables, and use a `match` for each of them");
        }
        is_too_complex
    }

    /// `ty`型の値の種類。値のない種類は、`skips_empty`の場合は含まない
    fn kinds_of(&self, ty: &Type) -> Option<Vec<Kind>> {
        let p = self.p;
        let mut kinds = kinds_of(p, ty)?;
        if self.skips_empty {
            kinds.retain(|kind| {
                !field_types(p, kind, ty)
                    .iter()
                    .any(|ty| is_empty(p, ty, &mut 0))
            });
        }
        Some(kinds)
    }

    /// `query`に当てはまり、`rows`のどれにも当てはまらない値の、エラーに表示する書き方。`types`は、それぞれの列の値の型
    fn uncovered(&self, rows: &[Vec<Pat>], query: &[Pat], types: &[Type]) -> Vec<Vec<String>> {
        let p = self.p;
        let Some((ty, rest_types)) = types.split_first() else {
            return if rows.is_empty() {
                vec![vec![]]
            } else {
                vec![]
            };
        };
        self.steps
            .set(self.steps.get() + (rows.len() + 1) * types.len());
        let is_any = |pat: &Pat| matches!(pat, Pat::Any);
        if self.steps.get() > self.max_steps || rows.iter().any(|row| row.iter().all(is_any)) {
            return vec![];
        }
        if let Pat::Or(_) = query[0] {
            return expand(query)
                .iter()
                .flat_map(|query| self.uncovered(rows, query, types))
                .take(LIMIT)
                .collect();
        }
        let rows = rows.iter().flat_map(|row| expand(row)).collect::<Vec<_>>();
        let used = rows
            .iter()
            .filter_map(|row| {
                if let Pat::Kind(kind, _) = &row[0] {
                    Some(kind.clone())
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();
        // 数えられない値の場合は、パターンに書いたもの以外にも値がある
        let kinds = if let Pat::Kind(kind, _) = &query[0] {
            Some(vec![kind.clone()])
        } else {
            self.kinds_of(ty)
        };
        let is_countable = kinds.is_some();
        let kinds = kinds.unwrap_or_else(|| {
            used.iter()
                .filter(|kind| **kind != Kind::Opaque)
                .cloned()
                .collect()
        });

        // どの行のパターンにも書いていない種類の値は、1列目が何にでも当てはまる行だけで決まる
        let others = OnceCell::new();
        let find_others = || {
            others
                .get_or_init(|| {
                    let rows = rows
                        .iter()
                        .filter(|row| matches!(row[0], Pat::Any))
                        .map(|row| row[1..].to_vec())
                        .collect::<Vec<_>>();
                    self.uncovered(&rows, &query[1..], rest_types)
                })
                .iter()
        };
        let mut found = vec![];
        if is_countable && used.is_empty() && matches!(query[0], Pat::Any) {
            return if kinds.is_empty() && self.skips_empty {
                found
            } else {
                find_others()
                    .map(|rest| [&["_".to_string()], &rest[..]].concat())
                    .collect()
            };
        }
        for kind in kinds.iter().flat_map(|kind| split(kind, &used, ty)) {
            if let Kind::List(_) = kind {
                // 長さの数だけ、全ての行と比べる
                self.steps.set(self.steps.get() + used.len());
            }
            let types = field_types(p, &kind, ty);
            if matches!(query[0], Pat::Any) && !used.iter().any(|used| used.contains(&kind)) {
                let value = describe(p, &kind, ty, vec!["_".to_string(); types.len()]);
                found.extend(
                    find_others().map(|rest| [std::slice::from_ref(&value), rest].concat()),
                );
                if found.len() >= LIMIT {
                    break;
                }
                continue;
            }
            let rows = rows
                .iter()
                .filter_map(|row| specialize(row, &kind, types.len()))
                .collect::<Vec<_>>();
            let query = [&fields_of(&query[0], types.len()), &query[1..]].concat();
            for mut values in self.uncovered(&rows, &query, &[&types[..], rest_types].concat()) {
                let rest = values.split_off(types.len());
                found.push([vec![describe(p, &kind, ty, values)], rest].concat());
            }
            if found.len() >= LIMIT {
                break;
            }
        }
        if !is_countable {
            found.extend(find_others().map(|rest| [&["_".to_string()], &rest[..]].concat()));
        }
        found.truncate(LIMIT);
        found
    }
}

/// 値が1つもない型か。調べた型の数を、`count`に加える
fn is_empty(p: &Program, ty: &Type, count: &mut usize) -> bool {
    *count += 1;
    if *count > MAX_TYPES {
        return false;
    }
    // 基本型やライブラリの型には、必ず値がある
    if !matches!(
        ty,
        Type::Never | Type::Enum(None, ..) | Type::Class(_, None, ..) | Type::Tuple(_)
    ) {
        return false;
    }
    let mut has_empty_field = |kind: &Kind| {
        field_types(p, kind, ty)
            .iter()
            .any(|ty| is_empty(p, ty, count))
    };
    *ty == Type::Never
        || kinds_of(p, ty).is_some_and(|kinds| kinds.iter().all(&mut has_empty_field))
}

/// `ty`型の値のうち、`kind`のものを表すパターン。`fields`は、フィールドのパターン
fn describe(p: &Program, kind: &Kind, ty: &Type, fields: Vec<String>) -> String {
    let describe_value = |value: i128| match ty {
        // サロゲートは、文字のリテラルでは書けない
        Type::Char => char::from_u32(value as u32)
            .map_or_else(|| format!("{SURROGATE}{value:X}"), |c| format!("{c:?}")),
        Type::Bool => (value == 1).to_string(),
        Type::Enum(..) => {
            let name = p.find_enum(ty).and_then(|ed| {
                ed.fields
                    .iter()
                    .find(|field| field.value as i128 == value)
                    .map(|field| field.name.clone())
            });
            format!("{ty}::{}", name.unwrap_or_default())
        }
        _ => value.to_string(),
    };
    let name = name_without_args(ty);
    // どの値でも良いフィールドは、`..`で省略する
    let braces = |fields: Vec<String>, declared: Vec<Rc<RefCell<Object>>>| {
        let is_any = |field: &String| field == "_";
        let rest = fields.iter().any(is_any).then(|| "..".to_string());
        let fields = fields
            .iter()
            .zip(declared)
            .filter(|(field, _)| !is_any(field))
            .map(|(field, declared)| format!("{}: {field}", declared.borrow().name))
            .chain(rest)
            .collect::<Vec<_>>();
        format!("{{ {} }}", fields.join(", "))
    };
    match kind {
        Kind::Struct if *ty == Type::Unit => name,
        Kind::Struct if matches!(ty, Type::Tuple(_)) => {
            let comma = if fields.len() == 1 { "," } else { "" };
            format!("({}{comma})", fields.join(", "))
        }
        Kind::Struct if (p.find_class(ty)).is_some_and(|cl| cl.borrow().newtype.is_some()) => {
            format!("{name}({})", fields.join(", "))
        }
        Kind::Struct => {
            let declared = p.struct_fields(ty).unwrap_or_default();
            format!("{name} {}", braces(fields, declared))
        }
        Kind::Variant(index) => {
            let cl = p.find_class(ty).unwrap();
            let cl = cl.borrow();
            let variant = cl.variant(*index);
            // `None`や`Ok(..)`は、型の名前を書かなくてもよい
            let name = match Fallible::from_type(ty) {
                Some(_) => variant.name.clone(),
                None => format!("{name}::{}", variant.name),
            };
            match variant.delimiter {
                None => name,
                Some(Delimiter::Brace) => {
                    format!("{name} {}", braces(fields, variant.fields.clone()))
                }
                Some(_) => format!("{name}({})", fields.join(", ")),
            }
        }
        Kind::List(shape) => {
            let (front, back) = fields.split_at(shape.front);
            let rest = shape.has_rest.then(|| "..".to_string());
            let items = front
                .iter()
                .cloned()
                .chain(rest)
                .chain(back.iter().cloned());
            format!("[{}]", items.collect::<Vec<_>>().join(", "))
        }
        Kind::Range(begin, end) if begin == end => describe_value(*begin),
        Kind::Range(begin, end) => match bounds(ty) {
            Some((min, max)) if *begin == min && *end == max => "_".to_string(),
            Some((min, _)) if *begin == min => format!("..<={}", describe_value(*end)),
            Some((_, max)) if *end == max => format!("{}..", describe_value(*begin)),
            _ => format!("{}..<={}", describe_value(*begin), describe_value(*end)),
        },
        Kind::Constant(value) => value.clone(),
        Kind::Opaque => "_".to_string(),
    }
}

/// 小数のリテラルを、値で比べられるようにする
pub fn normalize_float(num: &str, ty: &Type) -> String {
    let num = match ty {
        Type::Float(Float::F32) => num.parse::<f32>().map(f64::from),
        _ => num.parse::<f64>(),
    }
    .unwrap_or_default();
    // `-0.0`は`0.0`と等しい
    format!("{:?}", if num == 0.0 { 0.0 } else { num })
}
