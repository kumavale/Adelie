//! 参照を使っている間に、参照の先にある値が変わったり、なくなったりしないかを調べる。
//! `&T`がある間は値を変更できず、`&mut T`がある間は、その参照を通してしか値を使えない。
//!
//! 1. `lower`は、関数の本体を、変数と参照の使い方だけを順番に並べた`Body`に変換する。
//!    `&T`の先にある値や、`mut`のない変数を変更する誤りは、この時に報告する
//! 2. `solve`は、それぞれの場所で、後で使う変数と、変数に入っている可能性がある参照を求めて、誤りを探す
//! 3. `report`は、見つかった誤りを報告する

mod alias;
mod call;
mod content;
mod effect;
mod lower;
mod pattern;
mod place;
mod reach;
mod report;
mod solve;
mod state;

pub use content::may_hold_reference;

use crate::analysis::borrow::content::Content;
use crate::analysis::borrow::effect::{Effect, Flow};
use crate::analysis::borrow::lower::lower;
use crate::analysis::borrow::reach::Given;
use crate::analysis::borrow::report::report;
use crate::analysis::borrow::solve::{Solution, solve};
use crate::program::Program;
use crate::program::function::Function;
use crate::program::object::Object;
use crate::program::types::RefKind;
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// 変数か、一時的な値の番号
type LocalId = usize;
type BlockId = usize;
type LoanId = usize;

#[derive(Clone, Debug)]
enum Local {
    Variable(Rc<RefCell<Object>>),
    /// クロージャの外側にある変数
    Captured(Rc<RefCell<Object>>),
    /// `f().x`の`f()`のように、変数に入れずに場所として使う値。変数と同じように、ブロックが終わるとなくなる
    Temporary {
        /// `map[&key]`が指す値への参照か
        is_index: bool,
    },
    /// 値を共有している定数。なくなることはない
    Constant(String),
    /// `for`で繰り返す値
    Iterated,
    /// 分岐の条件を調べている間の、`match`で調べる値の参照
    Matched,
    /// 途中の計算の結果が持つ参照
    Value,
    /// 仮引数か、クロージャの外側の変数`of`に、最初から入っている値が指すもの
    Outside {
        of: LocalId,
        kind: OutsideKind,
    },
}

/// 関数の外側にあるものが、変数に入っている方法
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum OutsideKind {
    /// 値が参照の場合に、その先にあるもの。関数が終わると、変更できるようになる
    Target,
    /// `&&T`の、内側の参照の先にあるもの
    InnerTarget,
    /// 値の中に入っている参照かクロージャ
    Content,
    /// 値が参照の場合に、その先にあるもの。トレイトの宣言では、結果に入らないことになっている
    Undeclared,
}

/// 変数の中の場所をたどる方法
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Segment {
    Field(String),
    /// `Vec`か配列の要素。どの要素なのかは区別しない
    Element,
    /// `Box`の中身
    Content,
    /// .NETのクラスの値。変数には、値がある場所だけが入っている
    Object,
    /// 参照の先
    Target(RefKind),
    /// .NETの`readonly`のフィールドの値。フィールドの後ろに付ける
    ReadOnly,
}

/// 変数か、その一部
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Place {
    local: LocalId,
    path: Vec<Segment>,
}

/// 作った参照
#[derive(Debug)]
struct Loan<'t> {
    /// 参照の先にある場所
    place: Place,
    kind: RefKind,
    /// `place`にある値が持つもの
    content: Content,
    token: &'t [Token],
    /// クロージャが、外側の変数を使うことを表す場合は、呼び出した時に、変数の参照などが入る場所
    flow: Option<Flow<LocalId>>,
}

/// 参照の持ち方
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Hold {
    /// `&T`か`&mut T`。値は、`T`が何重の参照か。`&&i32`型の値は、`&i32`型の場所を1、
    /// その場所が指す`i32`型の場所を0で持っている
    Reference(usize),
    /// `Vec<&T>`のように、値の中に参照が入っている。`Vec`を参照しているイテレータも含む
    Inner,
    /// クロージャが使う変数に入っている参照
    Captured,
    /// クロージャが、外側の変数を使う。クロージャと外側の関数は変数を共有するので、
    /// クロージャがあるだけでは誤りにならず、呼び出す時に調べる
    Closure,
}

impl Hold {
    const MIN: Hold = Hold::Reference(0);
    const MAX: Hold = Hold::Closure;

    /// 参照の先にある値を、変更できなくするか
    fn is_reference(self) -> bool {
        self != Hold::Closure
    }
}

/// 場所の使い方
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Access {
    Read,
    /// 新しい値を入れる
    Write,
    Move,
    Borrow(RefKind),
    /// 引数などを計算した後で、`Borrow`になる。計算している間は、値を読むことができる
    Reserve(RefKind),
    /// クロージャが使う
    Run(RefKind),
    /// 変数がなくなる
    End,
}

/// 呼び出す関数に渡す値
#[derive(Debug)]
struct Argument {
    value: LocalId,
    content: Content,
    /// 呼び出すクロージャか
    is_callee: bool,
    /// 宣言での仮引数の型が、参照か。`T`型の仮引数に、参照を渡した場合は含まない
    is_reference: bool,
    /// 結果に入る可能性があるもの
    given: Given,
    /// `&mut T`の引数の場合に、参照の先に入る可能性があるもの。他の引数と同じ順番に並ぶ
    stored: Vec<Given>,
    /// 他の引数を入れて、後で取り出すことがある、.NETのオブジェクトの場合は、入れることができるもの
    store: Option<Content>,
}

/// 変数と参照の使い方。`Vec`を持つものは、入っている変数の全てを表す
#[derive(Debug)]
enum Step<'t> {
    Access {
        place: Place,
        access: Access,
        token: &'t [Token],
    },
    /// `dest`に、参照`loan`と、`loan`の場所が持つ参照を加える
    Borrow { loan: LoanId, dest: LocalId },
    /// `from`が持つ参照を、`to`にも加える
    Flow { from: LocalId, to: LocalId },
    /// `from`の一部の、`content`の値を取り出して、`to`に加える。`is_borrowed`は、`from`が参照で、
    /// 取り出した値の代わりに、値がある場所の参照を加えるか
    Take {
        from: LocalId,
        to: LocalId,
        content: Content,
        is_borrowed: bool,
    },
    /// `from`を中に入れた値が持つ参照を、`to`に加える
    Wrap { from: LocalId, to: LocalId },
    /// `to`に新しい値を入れる。`is_new`は、変数の宣言かどうか
    Assign {
        from: Option<LocalId>,
        to: LocalId,
        is_new: bool,
    },
    /// 変数の一部か、参照の先にある`place`に、`from`を入れる。`content`は、`place`にある値が持つもの
    Write {
        from: Option<LocalId>,
        place: Place,
        content: Content,
    },
    /// ここまで使う
    Use(LocalId),
    /// 値が持つクロージャを呼び出すかもしれない
    Run {
        value: LocalId,
        /// 値の式と、変数などに入っている場合は、その書き方
        token: &'t [Token],
        name: Option<String>,
        /// 呼び出す式
        call: &'t [Token],
        /// `Drop`が呼び出すのか
        is_drop: bool,
        /// 呼び出した関数が終わった後も、クロージャを使うことがあるか
        is_kept: bool,
    },
    /// 別のスレッドで呼び出すことがあるクロージャを作った
    Share { value: LocalId, token: &'t [Token] },
    /// `args`を渡して、関数を呼び出す
    Call {
        args: Vec<Argument>,
        /// 結果と、その値が持つもの
        result: Option<(LocalId, Content)>,
        token: &'t [Token],
    },
    /// 変数がなくなる
    End(LocalId),
    /// 関数の結果
    Return {
        value: LocalId,
        content: Content,
        token: &'t [Token],
    },
    /// 関数が終わった後も使える、`&mut T`の引数の先か、クロージャの外側の変数。
    /// `content`は、そこにある値が持つもの。`token`は、関数の名前
    Leave {
        local: LocalId,
        content: Content,
        token: &'t [Token],
    },
}

#[derive(Debug, Default)]
struct Block<'t> {
    steps: Vec<Step<'t>>,
    next: Vec<BlockId>,
}

/// 関数の本体での、変数と参照の使い方。最初のブロックから実行する
#[derive(Debug, Default)]
struct Body<'t> {
    locals: Vec<Local>,
    loans: Vec<Loan<'t>>,
    blocks: Vec<Block<'t>>,
    /// 最初から変数に入っているもの
    outside: Vec<(LocalId, LoanId, Hold)>,
    /// 仮引数
    params: Vec<LocalId>,
    /// トレイトの関数を実装する場合は、`Named::name`のような、トレイトの関数の名前
    implements: Option<String>,
}

impl Place {
    fn new(local: LocalId) -> Self {
        Place {
            local,
            path: vec![],
        }
    }

    fn then(mut self, segment: Segment) -> Self {
        self.path.push(segment);
        self
    }

    /// .NETの`readonly`のフィールドか、その値の一部か。フィールドに入っているオブジェクトの中身は含まない
    fn is_readonly(&self) -> bool {
        let is_part = |segment: &&Segment| matches!(segment, Segment::Field(_) | Segment::ReadOnly);
        (self.path.iter().rev().take_while(is_part)).any(|segment| *segment == Segment::ReadOnly)
    }

    /// 参照の先にあるか
    fn is_target(&self) -> bool {
        self.path
            .iter()
            .any(|segment| matches!(segment, Segment::Target(_)))
    }

    /// 変数がなくなっても、残る場所か。`depth`は、残るかどうかを調べる変数か、その一部の深さ
    fn outlives(&self, depth: usize) -> bool {
        let path = self.path.get(depth..).unwrap_or_default();
        path.iter()
            .any(|segment| matches!(segment, Segment::Target(_) | Segment::Object))
    }

    /// `&T`の先にあるか。`&T`の先にある値は、どの参照を通しても変更できない
    fn is_shared(&self) -> bool {
        self.path.contains(&Segment::Target(RefKind::Shared))
    }

    /// 変数に入っている参照をたどる部分と、その先にある値の中をたどる部分
    fn split(&self) -> (&[Segment], &[Segment]) {
        let mut path = self.path.iter();
        let count = path.position(|segment| !matches!(segment, Segment::Target(_)));
        self.path.split_at(count.unwrap_or(self.path.len()))
    }

    /// フィールドなど、値の中にある場所か。変数に入っている参照の先の、値の全体は含まない
    fn is_part(&self) -> bool {
        !self.split().1.is_empty()
    }
}

impl Body<'_> {
    /// 関数が終わるとなくなる値か
    fn is_owned(&self, local: LocalId) -> bool {
        matches!(
            self.locals[local],
            Local::Variable(_) | Local::Temporary { .. } | Local::Iterated
        )
    }
}

/// 関数の本体を調べる。中にあるクロージャも調べる
pub fn check_borrows(p: &Program, func: &Function) {
    check_body(p, func, false);
}

/// クロージャの本体を調べて分かったこと
#[derive(Clone, Debug, Default)]
struct Checked {
    /// 外側の変数の使い方
    effects: Vec<Effect<Rc<RefCell<Object>>>>,
    /// 参照の先にある場所への参照を返す、仮引数の番号
    returned: Vec<usize>,
}

/// 関数かクロージャの本体を調べる
fn check_body(p: &Program, func: &Function, is_closure: bool) -> Checked {
    let body = lower(p, func, is_closure);
    let Solution {
        problems,
        effects,
        returned,
    } = solve(&body);
    report(p, &body, problems);
    let variable = |local: &LocalId| match &body.locals[*local] {
        Local::Captured(obj) => Rc::clone(obj),
        _ => unreachable!("not a captured variable"),
    };
    let params = body.params.iter().enumerate();
    let returned = params.filter(|(_, param)| returned.contains(param));
    Checked {
        effects: effects.iter().map(|effect| effect.map(variable)).collect(),
        returned: returned.map(|(i, _)| i).collect(),
    }
}
