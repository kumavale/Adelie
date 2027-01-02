//! 実行の流れに沿って、変数を正しく使っているかを調べる。
//! 値が入っていない変数や、移動した値の使用と、`mut`のない変数への2回目の代入をエラーにする。

mod loops;
pub mod moves;
pub mod ownership;

use crate::analysis::flow::loops::{LoopExits, LoopHead};
use crate::analysis::flow::moves::MatchedPart;
use crate::analysis::flow::ownership::{is_moved_by_cast, retain_outside};
use crate::analysis::node_type::type_of;
use crate::error::assigned_twice;
use crate::program::Program;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::drops::NeedsDrop;
use crate::program::function::{Capture, Closure, Function};
use crate::program::object::Object;
use crate::program::traits::StdTrait;
use crate::program::types::{RefKind, Type};
use crate::syntax::ast::{BinaryOpKind, Builtin, Node, NodeKind, UnaryOpKind};
use crate::syntax::builder::new_unary_op_node;
use crate::syntax::pattern::{Arm, Pattern};
use crate::syntax::token::Token;
use std::borrow::Cow;
use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::rc::Rc;

/// 調べる内容
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Check {
    /// 変数への代入。型が決まっていなくても調べられる
    Assignment,
    /// 値の移動。移動するかどうかは型によって決まるので、型検査の後で調べる
    Move,
}

/// 変数に値が入っているか
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Assigned {
    No,
    /// 途中の分岐によっては入っている
    Maybe,
    Yes,
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct VarState {
    assigned: Assigned,
    /// 移動した部分のパス。変数の全体を移動した場合は、空のパスになる。途中の分岐によって移動する場合も含む
    moved: BTreeSet<Vec<String>>,
    /// 所有権を.NETに渡した部分のパス。値を使うことはできるが、移動することはできない
    passed: BTreeSet<Vec<String>>,
}

impl VarState {
    /// 引数のように、最初から値が入っている変数の状態
    const INITIALIZED: VarState = VarState {
        assigned: Assigned::Yes,
        moved: BTreeSet::new(),
        passed: BTreeSet::new(),
    };
    const UNINITIALIZED: VarState = VarState {
        assigned: Assigned::No,
        moved: BTreeSet::new(),
        passed: BTreeSet::new(),
    };
}

/// 変数を区別するための値
type VarId = *const RefCell<Object>;

/// ある場所での、変数の状態。分岐するたびに複製するので、変数が多くても、すぐに複製できるようにする
#[derive(Clone, PartialEq, Eq)]
struct State {
    /// この場所に到達するか。`return`などの後は`false`になる
    is_reachable: bool,
    /// `VarState::INITIALIZED`ではない変数
    vars: Rc<HashMap<VarId, VarState>>,
}

impl State {
    /// 到達しない場所の状態
    fn unreachable() -> Self {
        State {
            is_reachable: false,
            vars: Rc::default(),
        }
    }

    fn get(&self, id: &VarId) -> VarState {
        self.vars.get(id).cloned().unwrap_or(VarState::INITIALIZED)
    }

    fn set(&mut self, id: VarId, var: VarState) {
        if var != VarState::INITIALIZED {
            Rc::make_mut(&mut self.vars).insert(id, var);
        } else if self.vars.contains_key(&id) {
            Rc::make_mut(&mut self.vars).remove(&id);
        }
    }

    /// 別の場所から合流する
    fn join(&mut self, other: State) {
        if !other.is_reachable {
            return;
        }
        if !self.is_reachable {
            *self = other;
            return;
        }
        if self.vars == other.vars {
            return;
        }
        let vars = Rc::make_mut(&mut self.vars);
        for id in other.vars.keys() {
            vars.entry(*id).or_insert(VarState::INITIALIZED);
        }
        for (id, var) in vars {
            let other = other.get(id);
            if var.assigned != other.assigned {
                var.assigned = Assigned::Maybe;
            }
            var.moved.extend(other.moved);
            var.passed.extend(other.passed);
        }
    }
}

/// 変数か、その一部。`a.b`の場合、パスは`["b"]`になる。`Box`の中身は`"*"`で表す
struct Place<'n> {
    /// 変数のトークン
    token: &'n [Token],
    obj: Rc<RefCell<Object>>,
    path: Vec<String>,
}

impl Place<'_> {
    /// `path`の部分を表す式
    fn describe(&self, path: &[String]) -> String {
        let place = path.iter().fold(
            self.obj.borrow().name.clone(),
            |place, segment| match segment.as_str() {
                "*" => format!("(*{place})"),
                field => format!("{place}.{field}"),
            },
        );
        // 一番外側の括弧は不要
        place
            .strip_prefix('(')
            .and_then(|place| place.strip_suffix(')'))
            .unwrap_or(&place)
            .to_string()
    }
}

/// `&`のない`self`を受け取るメソッドか
fn takes_self_value(callee: &CalleeCell) -> bool {
    callee
        .borrow()
        .as_ref()
        .is_some_and(|callee| callee.self_value.is_some())
}

struct FlowChecker<'p, 'a> {
    p: &'p Program<'a>,
    check: Check,
    /// 調べているクロージャ
    closure: Option<Rc<Closure<'a>>>,
    state: State,
    /// 外側から順番に並べたもの
    loops: Vec<LoopExits>,
    /// 前に調べた時の、ループの先頭の状態。クロージャの本体を調べる時も共有する
    loop_heads: Rc<RefCell<HashMap<usize, State>>>,
    /// ループの先頭の状態が決まるまでは、エラーを報告しない
    is_silent: bool,
    /// 既に作ったクロージャ。クロージャの本体をもう一度調べている場合は、加えない
    created: Vec<Rc<Closure<'a>>>,
    /// 作ったクロージャの本体を、もう一度調べているか
    is_repeated: bool,
    /// 所有権を.NETに渡した後で使えないことを、報告したクロージャ
    reported_closures: HashSet<String>,
    /// 誤った使い方を報告した変数
    reported: HashSet<VarId>,
    /// `for`で繰り返すために移動した変数
    iterated: HashSet<VarId>,
}

/// 関数の本体を調べる
pub fn check_flow(p: &Program, func: &Function, check: Check) {
    let mut checker = FlowChecker::new(
        p,
        check,
        State {
            is_reachable: true,
            vars: Rc::default(),
        },
    );
    checker.visit(&func.statements.borrow());
}

impl<'p, 'a> FlowChecker<'p, 'a> {
    fn new(p: &'p Program<'a>, check: Check, state: State) -> Self {
        FlowChecker {
            p,
            check,
            closure: None,
            state,
            loops: vec![],
            loop_heads: Rc::default(),
            is_silent: false,
            created: vec![],
            is_repeated: false,
            reported_closures: HashSet::new(),
            reported: HashSet::new(),
            iterated: HashSet::new(),
        }
    }

    fn should_report(&self, check: Check) -> bool {
        self.check == check && !self.is_silent && self.state.is_reachable
    }

    /// 後ろには到達しない
    fn diverge(&mut self) {
        self.state.is_reachable = false;
    }

    fn visit_all(&mut self, nodes: &[Node]) {
        for node in nodes {
            self.visit(node);
        }
    }

    fn visit_callee(&mut self, callee: &CalleeCell) {
        if callee
            .borrow()
            .as_ref()
            .is_some_and(|callee| callee.rettype.get_type() == Type::Never)
        {
            self.diverge();
        }
    }

    fn visit_lambda(&mut self, name: &str) {
        let closure = self.p.find_closure(name);
        // クロージャがいつ呼ばれるかは分からないので、作る時に、全ての変数に値が入っていなければならない
        for Capture { obj, token } in &closure.captures {
            if self.check_assigned(token, obj) {
                let help = format!(
                    "assign a value to `{}` before creating the closure",
                    obj.borrow().name
                );
                self.p.at(token).help(&help);
            }
        }
        // もう一度調べる時は、本体の変数の誤りを報告し終わっている
        if !self.is_repeated && !self.created.iter().any(|other| Rc::ptr_eq(other, &closure)) {
            self.created.push(Rc::clone(&closure));
        }
        let mut checker = self.closure_checker(&closure);
        checker.is_silent = self.is_silent;
        checker.is_repeated = self.is_repeated;
        checker.loop_heads = Rc::clone(&self.loop_heads);
        checker.visit(&closure.func.statements.borrow());
    }

    /// `closure`の本体を、外側の変数の今の状態で調べるもの
    fn closure_checker(&self, closure: &Rc<Closure<'a>>) -> Self {
        let state = match self.check {
            // 値が入っていない変数は、クロージャを作る場所で報告している
            Check::Assignment => State {
                vars: Rc::default(),
                ..self.state.clone()
            },
            Check::Move => self.state.clone(),
        };
        let mut checker = FlowChecker::new(self.p, self.check, state);
        checker.closure = Some(Rc::clone(closure));
        checker
    }

    /// 式の値を使う。変数の場合は、値を移動する
    fn visit(&mut self, node: &Node) {
        match &node.kind {
            NodeKind::Integer { .. }
            | NodeKind::Float { .. }
            | NodeKind::String { .. }
            | NodeKind::Path { .. }
            | NodeKind::Empty => (),
            NodeKind::Semi { expr } => self.visit(expr),
            NodeKind::Builtin { kind, args } => {
                // 比較や表示に使うだけなので、値を移動しない
                args.iter().for_each(|arg| self.visit_place(arg));
                if *kind == Builtin::Panic {
                    self.diverge();
                }
            }
            NodeKind::Lambda { name } => self.visit_lambda(name),
            NodeKind::Let { obj, init } => self.visit_let(node.token, obj, init.as_deref()),
            NodeKind::LetPattern {
                pattern,
                ty,
                init,
                els,
                ..
            } => self.visit_let_pattern(pattern, &ty.get_type(), init, els.as_deref()),
            NodeKind::Call {
                path, args, callee, ..
            } => {
                self.visit_args(&args.values, callee);
                if self.p.is_diverging(path) {
                    self.diverge();
                }
            }
            NodeKind::Struct { values, base, .. } => {
                self.visit_all(values);
                if let Some(base) = base {
                    // 残りのフィールドは、型検査で決まる
                    if self.check == Check::Assignment {
                        self.visit_place(&base.expr);
                    }
                    self.visit_all(&base.values());
                }
            }
            NodeKind::Array { items: values, .. } | NodeKind::Tuple { items: values } => {
                self.visit_all(values)
            }
            NodeKind::Repeat { value, .. } => self.visit(value),
            NodeKind::Method {
                expr,
                args,
                callee,
                derefs,
                ..
            } => {
                let expr = expr.dereferenced(derefs);
                if takes_self_value(callee) {
                    self.visit_self_value(&expr);
                } else {
                    self.visit_place(&expr);
                    if callee
                        .borrow()
                        .as_ref()
                        .is_some_and(|callee| callee.takes_mut_self)
                    {
                        self.check_mutable_borrow(&expr);
                    }
                }
                self.visit_args(&args.values, callee);
                // どのメソッドなのかは、型検査の後で分かる
                self.visit_callee(callee);
            }
            NodeKind::CallValue {
                expr, args, callee, ..
            } => {
                // 変数と同じ名前の関数を呼び出す場合は、変数を使わない
                if callee.borrow().as_ref().is_none_or(Callee::is_delegate) {
                    self.visit_place(expr);
                }
                self.visit_all(&args.values);
                self.visit_callee(callee);
            }
            NodeKind::Variable { .. }
            | NodeKind::Field { .. }
            | NodeKind::ArrayRef { .. }
            | NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                ..
            } => {
                self.visit_place(node);
                self.move_out(node);
            }
            NodeKind::Block { stmts } => {
                for stmt in stmts {
                    self.visit(stmt);
                    if matches!(stmt.kind, NodeKind::Return { .. }) {
                        break;
                    }
                }
            }
            NodeKind::If {
                cond, then, els, ..
            } => {
                self.visit(cond);
                let after_cond = self.state.clone();
                self.visit(then);
                let after_then = std::mem::replace(&mut self.state, after_cond);
                if let Some(els) = els {
                    self.visit(els);
                }
                self.state.join(after_then);
            }
            NodeKind::Match { expr, ty, arms, .. } => self.visit_match(expr, &ty.get_type(), arms),
            NodeKind::While {
                cond,
                then,
                loop_seq,
            } => self.visit_loop(*loop_seq, LoopHead::Condition(cond), then),
            NodeKind::Loop { then, loop_seq, .. } => {
                self.visit_loop(*loop_seq, LoopHead::Endless, then)
            }
            NodeKind::For {
                iter,
                arm,
                loop_seq,
                ..
            } => {
                self.visit_iter(iter);
                self.visit_loop(*loop_seq, LoopHead::Pattern(&arm.pattern), &arm.body);
            }
            NodeKind::Range { begin, end, .. } => {
                self.visit(begin);
                self.visit(end);
            }
            NodeKind::Assign { lhs, rhs } => self.visit_assign(node.token, lhs, rhs),
            NodeKind::Return { expr, .. } => {
                if let Some(expr) = expr {
                    self.visit(expr);
                }
                self.diverge();
            }
            NodeKind::Break { loop_seq } => {
                let state = self.state.clone();
                self.exits(*loop_seq).breaks.join(state);
                self.diverge();
            }
            NodeKind::Continue { loop_seq } => {
                let state = self.state.clone();
                self.exits(*loop_seq).continues.join(state);
                self.diverge();
            }
            // 関数から戻る場合の状態は、後ろには影響しない
            NodeKind::Try { expr, .. } => self.visit(expr),
            NodeKind::Cast { expr, ty } => {
                let from = self.type_of(expr);
                if from.is_none_or(|from| is_moved_by_cast(&from, &ty.get_type())) {
                    self.visit(expr);
                } else {
                    self.visit_place(expr);
                }
            }
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref(kind),
                expr,
            } => {
                self.visit_place(expr);
                if *kind == RefKind::Mut {
                    self.check_mutable_borrow(expr);
                }
            }
            NodeKind::UnaryOp { expr, .. } => self.visit(expr),
            NodeKind::BinaryOp { kind, lhs, rhs } if kind.is_comparison() => {
                self.visit_place(lhs);
                self.visit_place(rhs);
            }
            // 計算できない型の値の場合は、移動ではなく、演算子のエラーを報告する
            NodeKind::BinaryOp { kind, lhs, rhs } if !self.is_computable(*kind, lhs) => {
                self.visit_place(lhs);
                self.visit_place(rhs);
            }
            NodeKind::BinaryOp { lhs, rhs, .. } => {
                self.visit(lhs);
                self.visit(rhs);
            }
            NodeKind::ShortCircuitOp { lhs, rhs, .. } => {
                self.visit(lhs);
                // 左辺だけで決まる場合は、右辺を実行しない
                let after_lhs = self.state.clone();
                self.visit(rhs);
                self.state.join(after_lhs);
            }
        }
    }

    /// 左辺が`lhs`の場合に、`kind`の演算子を使えるか
    fn is_computable(&self, kind: BinaryOpKind, lhs: &Node) -> bool {
        StdTrait::from_operator(kind).is_none_or(|of_trait| {
            self.type_of(lhs)
                .is_none_or(|ty| ty.copyable() || self.p.has_operator(&ty, of_trait))
        })
    }

    /// `&`のない`self`を受け取るメソッドの前にある式。参照の場合は、参照先の値を使う
    fn visit_self_value(&mut self, node: &Node) {
        if matches!(self.type_of(node), Some(Type::Ptr(..))) {
            self.visit_self_value(&new_unary_op_node(
                UnaryOpKind::Deref,
                node.clone(),
                node.token,
            ));
        } else {
            self.visit(node);
        }
    }

    /// `expr.field`の`expr`のように、値の一部だけを使う式。変数の場合でも、値を移動しない
    fn visit_place(&mut self, node: &Node) {
        if let Some(place) = self.place(node) {
            self.use_place(&place, false);
            return;
        }
        match &node.kind {
            NodeKind::Field { expr, derefs, .. } => self.visit_place(&expr.dereferenced(derefs)),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => self.visit_place(expr),
            NodeKind::ArrayRef { expr, idx, .. } => {
                self.visit_place(expr);
                self.visit(idx);
            }
            _ => self.visit(node),
        }
    }

    /// 式が表す場所。参照や`Vec`の先にある場合や、一時的な値の場合は`None`
    fn place<'n>(&self, node: &Node<'n>) -> Option<Place<'n>> {
        let (expr, segment) = match &node.kind {
            NodeKind::Variable { obj } => {
                return Some(Place {
                    token: node.token,
                    obj: Rc::clone(obj),
                    path: vec![],
                });
            }
            NodeKind::Field {
                expr,
                ident,
                derefs,
            } => (expr.dereferenced(derefs), ident.as_str()),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => (Cow::Borrowed(&**expr), "*"),
            _ => return None,
        };
        if matches!(self.type_of(&expr)?, Type::Ptr(..)) {
            return None;
        }
        let mut place = self.place(&expr)?;
        place.path.push(segment.to_string());
        Some(place)
    }

    /// `pattern`の変数に、値が入った状態にする
    pub(super) fn initialize_pattern(&mut self, pattern: &Pattern) {
        for obj in pattern.variables() {
            self.state.set(Rc::as_ptr(obj), VarState::INITIALIZED);
        }
    }

    fn visit_let_pattern(&mut self, pattern: &Pattern, ty: &Type, init: &Node, els: Option<&Node>) {
        self.visit_matched(init, ty, [pattern]);
        if let Some(els) = els {
            // 後ろの文には続かない
            let matched = self.state.clone();
            self.visit(els);
            self.state = matched;
        }
        self.initialize_pattern(pattern);
        if self.check == Check::Move && !matches!(ty, Type::Ptr(..)) {
            self.move_into_pattern(init, pattern, ty, &MatchedPart::Whole);
        }
    }

    fn visit_match(&mut self, expr: &Node, ty: &Type, arms: &[Arm]) {
        self.visit_matched(expr, ty, arms.iter().map(|arm| &arm.pattern));
        let is_ref = matches!(ty, Type::Ptr(..));
        let mut after = State::unreachable();
        for Arm {
            pattern,
            guard,
            body,
        } in arms
        {
            let mut next = self.state.clone();
            self.initialize_pattern(pattern);
            if let Some(guard) = guard {
                self.visit_guard(expr, pattern, guard);
                next.join(self.state.clone());
            }
            if self.check == Check::Move && !is_ref {
                self.move_into_pattern(expr, pattern, ty, &MatchedPart::Whole);
            }
            self.visit(body);
            after.join(std::mem::replace(&mut self.state, next));
        }
        self.state = after;
    }

    fn type_of(&self, node: &Node) -> Option<Type> {
        type_of(self.p, node)
    }

    fn visit_let(&mut self, token: &[Token], obj: &Rc<RefCell<Object>>, init: Option<&Node>) {
        let id = Rc::as_ptr(obj);
        if let Some(init) = init {
            if obj.borrow().is_ignored() && init.denotes_place() {
                self.visit_ignored(init);
            } else {
                self.visit(init);
            }
        }
        // ループの中では、繰り返すたびに新しい変数になる
        let is_assigned = obj.borrow().assigned;
        self.state.set(
            id,
            if is_assigned {
                VarState::INITIALIZED
            } else {
                VarState::UNINITIALIZED
            },
        );
        if init.is_some() {
            self.assign(token, obj);
        }
    }

    /// 変数に値を入れる
    fn assign(&mut self, token: &[Token], obj: &Rc<RefCell<Object>>) {
        let id = Rc::as_ptr(obj);
        if !obj.borrow().is_mutable()
            && self.state.get(&id).assigned != Assigned::No
            && self.should_report(Check::Assignment)
        {
            assigned_twice(self.p.at(token), &obj.borrow().name);
            self.p.at(token).fix_declaration(&obj.borrow());
        }
        self.state.set(id, VarState::INITIALIZED);
    }

    /// `lhs`に代入する値の式
    fn visit_new_value(&mut self, lhs: &Node, rhs: &Node) {
        // `a += b`は、`a = a + b`に置き換えている。元の値の代わりに、すぐに新しい値が入るので、
        // 値を移動できない場所にある場合も使える。
        // 後始末が必要な値は、計算の途中で例外が発生すると、後始末を2回行ってしまうので使えない。
        // `grid[x, y] += b`の`index`と`index_mut`が、同じ場所の参照を返すとは限らない
        if let NodeKind::BinaryOp { lhs: old, rhs, .. } = &rhs.kind
            && std::ptr::eq(old.token, lhs.token)
            && !old.uses_index_fn()
            && self.place(lhs).is_none_or(|place| self.is_captured(&place))
            && self
                .type_of(lhs)
                .is_none_or(|ty| self.p.needs_drop(&ty) == NeedsDrop::No)
        {
            self.visit_place(old);
            self.visit(rhs);
        } else {
            self.visit(rhs);
        }
    }

    fn visit_assign(&mut self, token: &[Token], lhs: &Node, rhs: &Node) {
        match &lhs.kind {
            NodeKind::Variable { obj } => {
                self.visit_new_value(lhs, rhs);
                if let Some(place) = self.place(lhs) {
                    // クロージャが代入する時は、元の値の後始末をするので、値が入っていなければならない
                    if self.is_captured(&place) {
                        self.use_place(&place, false);
                    }
                    self.assign_owned(token, &place);
                }
                self.assign(token, obj);
            }
            NodeKind::Field { .. }
            | NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                ..
            } => {
                let Some(place) = self.place(lhs) else {
                    self.visit_place(lhs);
                    self.visit_new_value(lhs, rhs);
                    return;
                };
                self.use_place(&place, !self.is_captured(&place));
                self.visit_new_value(lhs, rhs);
                self.assign_owned(token, &place);
                // 移動した部分に、新しい値が入る
                let id = Rc::as_ptr(&place.obj);
                let mut var = self.state.get(&id);
                retain_outside(&mut var.moved, &place.path);
                retain_outside(&mut var.passed, &place.path);
                self.state.set(id, var);
            }
            NodeKind::ArrayRef { expr, idx, .. } => {
                self.visit_place(expr);
                self.visit(idx);
                self.visit_new_value(lhs, rhs);
            }
            // 代入できない式は、型検査でエラーになる
            _ => self.visit(rhs),
        }
    }
}

/// 場所を表す式の、プログラムでの書き方
pub(super) fn describe_place(node: &Node) -> String {
    let receiver = |expr: &Node| {
        let expr = describe_place(expr);
        if expr.starts_with('*') {
            format!("({expr})")
        } else {
            expr
        }
    };
    match &node.kind {
        NodeKind::Variable { obj } => obj.borrow().name.clone(),
        NodeKind::Field { expr, ident, .. } => format!("{}.{ident}", receiver(expr)),
        NodeKind::ArrayRef { expr, .. } => format!("{}[..]", receiver(expr)),
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => format!("*{}", describe_place(expr)),
        _ => "..".to_string(),
    }
}
