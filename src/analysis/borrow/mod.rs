//! 参照を使っている間に、参照の先にある値が変わったり、なくなったりしないかを調べる。
//! `&T`がある間は値を変更できず、`&mut T`がある間は、その参照を通してしか値を使えない。
//!
//! 1. `lower`は、関数の本体を、変数と参照の使い方だけを順番に並べた`Body`に変換する。
//!    `&T`の先にある値や、`mut`のない変数を変更する誤りは、この時に報告する
//! 2. `solve`は、それぞれの場所で、後で使う変数と、変数に入っている可能性がある参照を求めて、誤りを探す
//! 3. `report`は、見つかった誤りを報告する

mod call;
mod lower;
mod pattern;
mod place;
mod report;
mod solve;

use crate::analysis::borrow::lower::lower;
use crate::analysis::borrow::report::report;
use crate::analysis::borrow::solve::solve;
use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::function::Function;
use crate::program::object::Object;
use crate::program::types::{RefKind, Type};
use crate::standard::is_std;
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
    Temporary,
    /// `for`で繰り返す値
    Iterated,
    /// 途中の計算の結果が持つ参照
    Value,
}

/// 変数の中の場所をたどる方法
#[derive(Clone, Debug, PartialEq, Eq)]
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
}

/// 変数か、その一部
#[derive(Clone, Debug)]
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
    /// `place`にある値の型が、何重の参照か。`&i32`型の値は、`i32`型の場所だけを指していて、
    /// `&&i32`型の値は、`&i32`型の場所と、その場所が指す`i32`型の場所を指している
    depth: usize,
    /// `place`に、参照やクロージャを入れられるか
    is_holder: bool,
    token: &'t [Token],
    /// クロージャが、外側の変数を使うことを表すものか。クロージャと外側の関数は変数を共有するので、
    /// クロージャがあるだけでは誤りにならず、呼び出す時に調べる
    is_closure: bool,
}

/// 場所の使い方
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Access {
    Read,
    /// 新しい値を入れる
    Write,
    Move,
    Borrow(RefKind),
    /// クロージャが使う
    Run(RefKind),
    /// 変数がなくなる
    End,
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
    /// `from`を渡して呼び出した関数の結果`to`に、`from`が持つ参照のうち、`depth`より浅いものを加える。
    /// `to`は参照なので、クロージャが使う変数を指している可能性もある
    Yield {
        from: LocalId,
        to: LocalId,
        depth: usize,
    },
    /// `to`に新しい値を入れる
    Assign { from: Option<LocalId>, to: LocalId },
    /// `from`が持つ参照が、参照`to`の先に入る可能性がある
    Store { from: LocalId, to: LocalId },
    /// ここまで使う
    Use(LocalId),
    /// クロージャかもしれない値を呼び出す
    Run { value: LocalId, token: &'t [Token] },
    /// 変数がなくなる
    End(LocalId),
    /// 関数の結果。`is_ref`は、結果が参照かどうか
    Return {
        value: LocalId,
        is_ref: bool,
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
}

/// クロージャが使う外側の変数と、変更するかどうか
type Effect = (Rc<RefCell<Object>>, RefKind);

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
}

impl Body<'_> {
    /// 関数が終わるとなくなる値か。クロージャと共有する変数は、クロージャがある間は残る
    fn is_owned(&self, local: LocalId) -> bool {
        match &self.locals[local] {
            Local::Variable(obj) => obj.borrow().cell.is_none(),
            Local::Temporary => true,
            _ => false,
        }
    }

    /// 本体が使う、クロージャの外側の変数
    fn effects(&self) -> Vec<Effect> {
        let mut effects: Vec<Effect> = vec![];
        let accesses = self.blocks.iter().flat_map(|block| &block.steps);
        let accesses = accesses.filter_map(|step| match step {
            Step::Access { place, access, .. } => {
                let kind = match access {
                    Access::Read | Access::Borrow(RefKind::Shared) => RefKind::Shared,
                    _ => RefKind::Mut,
                };
                Some((place, kind))
            }
            _ => None,
        });
        let closures = self.loans.iter().filter(|loan| loan.is_closure);
        for (place, kind) in accesses.chain(closures.map(|loan| (&loan.place, loan.kind))) {
            let Local::Captured(obj) = &self.locals[place.local] else {
                continue;
            };
            match effects.iter_mut().find(|(other, _)| Rc::ptr_eq(other, obj)) {
                Some((_, other)) if kind == RefKind::Mut => *other = kind,
                Some(_) => (),
                None => effects.push((Rc::clone(obj), kind)),
            }
        }
        effects
    }
}

/// 関数の本体を調べる。中にあるクロージャも調べる
pub fn check_borrows(p: &Program, func: &Function) {
    check_body(p, func);
}

/// 関数かクロージャの本体を調べて、使っている外側の変数を返す
fn check_body(p: &Program, func: &Function) -> Vec<Effect> {
    let body = lower(p, func);
    report(p, &body, solve(&body));
    body.effects()
}

/// `ty`型が、何重の参照か
fn depth(ty: &Type) -> usize {
    match ty {
        Type::Ptr(_, ty) => 1 + depth(&ty.get_type()),
        _ => 0,
    }
}

/// `ty`型の値が、参照かクロージャを持つ可能性があるか
fn carries(p: &Program, ty: &Type) -> bool {
    carries_in(p, ty, &mut vec![])
}

/// `outer`は、調べている途中の型の名前。型引数は別に調べるので、同じ定義を繰り返し調べなくてもよい
fn carries_in(p: &Program, ty: &Type, outer: &mut Vec<(Vec<String>, String)>) -> bool {
    if matches!(
        ty,
        Type::Ptr(..) | Type::Fn(..) | Type::Closure(..) | Type::Action(_)
    ) {
        return true;
    }
    if ty
        .contents()
        .into_iter()
        .any(|ty| carries_in(p, &ty.get_type(), outer))
    {
        return true;
    }
    let Type::Class(kind, dll, path, name, ..) = ty else {
        return false;
    };
    if dll.is_some() {
        // 既に読み込んだライブラリだけを調べて、ライブラリを使わないプログラムのコンパイルを遅くしない
        return *kind == ClassKind::Class
            && (*ty == Type::system_class("EventHandler")
                || p.loaded_library()
                    .is_some_and(|library| library.delegate(ty).is_some()));
    }
    let definition = (path.clone(), name.clone());
    if outer.contains(&definition) {
        return false;
    }
    // `Vec`の値を1つずつ取り出すイテレータは、元の`Vec`を参照している
    if is_std(path) && path[1..] == ["vec"] && name == "IntoIter" {
        return true;
    }
    outer.push(definition);
    let Some(class) = p.find_class(ty) else {
        return false;
    };
    let fields = class.borrow().fields();
    fields
        .iter()
        .any(|field| carries_in(p, &field.borrow().ty.get_type(), outer))
}
