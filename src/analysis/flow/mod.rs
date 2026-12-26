//! 実行の流れに沿って、変数を正しく使っているかを調べる。
//! 値が入っていない変数や、移動した値の使用と、`mut`のない変数への2回目の代入をエラーにする。
//! 関数が終わるとなくなる値の参照を返すこともエラーにする

mod loops;
mod moves;

use crate::analysis::flow::loops::{LoopExits, LoopHead, iterated};
use crate::analysis::typing::for_loop::RESIZING_METHODS;
use crate::error::e0028;
use crate::program::Program;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::function::{Capture, Closure, Function};
use crate::program::object::Object;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{BinaryOpKind, Builtin, Node, NodeKind, UnaryOpKind};
use crate::syntax::builder::new_unary_op_node;
use crate::syntax::pattern::{Arm, PatternKind};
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

#[derive(Clone, Debug, PartialEq)]
struct VarState {
    assigned: Assigned,
    /// 移動した部分のパス。変数の全体を移動した場合は、空のパスになる。途中の分岐によって移動する場合も含む
    moved: BTreeSet<Vec<String>>,
    /// 参照が、関数が終わるとなくなる値を指している場合は、その値の説明
    local_target: Option<String>,
    /// 入っている可能性があるクロージャの名前
    closures: BTreeSet<String>,
}

impl VarState {
    /// 引数のように、最初から値が入っている変数の状態
    const INITIALIZED: VarState = VarState {
        assigned: Assigned::Yes,
        moved: BTreeSet::new(),
        local_target: None,
        closures: BTreeSet::new(),
    };
    const UNINITIALIZED: VarState = VarState {
        assigned: Assigned::No,
        moved: BTreeSet::new(),
        local_target: None,
        closures: BTreeSet::new(),
    };
}

/// 変数を区別するための値
type VarId = *const RefCell<Object>;

/// ある場所での、変数の状態
#[derive(Clone, PartialEq)]
struct State {
    /// この場所に到達するか。`return`などの後は`false`になる
    is_reachable: bool,
    /// 含まれていない変数は、最初から値が入っている
    vars: HashMap<VarId, VarState>,
    /// `for`で繰り返している間に`Vec`の長さを変えた場所と、そのループ
    resized: Vec<(usize, Vec<Token>)>,
}

impl State {
    /// 到達しない場所の状態
    fn unreachable() -> Self {
        State {
            is_reachable: false,
            vars: HashMap::new(),
            resized: vec![],
        }
    }

    fn get(&self, id: &VarId) -> VarState {
        self.vars.get(id).cloned().unwrap_or(VarState::INITIALIZED)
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
        for resized in &other.resized {
            if !self
                .resized
                .iter()
                .any(|(loop_seq, _)| *loop_seq == resized.0)
            {
                self.resized.push(resized.clone());
            }
        }
        for id in other.vars.keys() {
            self.vars.entry(*id).or_insert(VarState::INITIALIZED);
        }
        for (id, var) in &mut self.vars {
            let other = other.get(id);
            if var.assigned != other.assigned {
                var.assigned = Assigned::Maybe;
            }
            var.moved.extend(other.moved);
            var.local_target = var.local_target.take().or(other.local_target);
            var.closures.extend(other.closures);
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
        .is_some_and(|callee| callee.self_value.is_some() && !callee.borrows_self)
}

struct FlowChecker<'p, 'a> {
    p: &'p Program<'a>,
    check: Check,
    /// 調べているクロージャ。外側のクロージャや、それを呼び出しているクロージャも含む
    closures: Vec<Rc<Closure<'a>>>,
    state: State,
    /// 外側から順番に並べたもの
    loops: Vec<LoopExits>,
    /// ループの先頭の状態が決まるまでは、エラーを報告しない
    is_silent: bool,
    /// 使っていた、移動した値の説明。エラーを報告しない場合も記録する
    moved_value: Option<String>,
    /// 作る時に、参照する変数を既に移動していたクロージャ。エラーを報告しているので、使う場所では報告しない
    invalid_closures: HashSet<String>,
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
            vars: HashMap::new(),
            resized: vec![],
        },
    );
    checker.visit(&func.statements);
    checker.check_returned(&func.statements);
}

impl<'p, 'a> FlowChecker<'p, 'a> {
    fn new(p: &'p Program<'a>, check: Check, state: State) -> Self {
        FlowChecker {
            p,
            check,
            closures: vec![],
            state,
            loops: vec![],
            is_silent: false,
            moved_value: None,
            invalid_closures: HashSet::new(),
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
        if let Some(moved) = self.visit_closure_body(closure, self.is_silent) {
            self.moved_value.get_or_insert(moved);
            self.invalid_closures.insert(name.to_string());
        }
    }

    /// クロージャの本体を、外側の変数の今の状態で調べる。本体が、移動した値を使う場合は、その値の説明を返す
    fn visit_closure_body(&mut self, closure: Rc<Closure<'a>>, is_silent: bool) -> Option<String> {
        let state = match self.check {
            // 値が入っていない変数は、クロージャを作る場所で報告している
            Check::Assignment => State {
                vars: HashMap::new(),
                ..self.state.clone()
            },
            Check::Move => self.state.clone(),
        };
        let mut checker = FlowChecker::new(self.p, self.check, state);
        checker.closures = self.closures.iter().chain([&closure]).cloned().collect();
        checker.is_silent = is_silent;
        checker.visit(&closure.func.statements);
        checker.check_returned(&closure.func.statements);
        checker.moved_value
    }

    /// 式の値が、変数に入っているクロージャの場合は、その名前
    fn stored_closures(&self, node: &Node) -> BTreeSet<String> {
        match &node.kind {
            NodeKind::Lambda { name } if !self.invalid_closures.contains(name) => {
                BTreeSet::from([name.clone()])
            }
            NodeKind::Variable { obj } => self.state.get(&Rc::as_ptr(obj)).closures,
            NodeKind::Block { stmts } => stmts
                .last()
                .map(|last| self.stored_closures(last))
                .unwrap_or_default(),
            NodeKind::If {
                then,
                els: Some(els),
                ..
            } => &self.stored_closures(then) | &self.stored_closures(els),
            NodeKind::Match { arms, .. } => arms
                .iter()
                .flat_map(|arm| self.stored_closures(&arm.body))
                .collect(),
            _ => BTreeSet::new(),
        }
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
            NodeKind::Call { path, args, .. } => {
                self.visit_all(args);
                if self.p.is_diverging(path) {
                    self.diverge();
                }
            }
            NodeKind::Struct { values, .. } => self.visit_all(values),
            NodeKind::Method {
                expr,
                ident,
                args,
                callee,
                derefs,
                ..
            } => {
                let is_vec = callee
                    .borrow()
                    .as_ref()
                    .is_none_or(|callee| matches!(callee.owner, Some(Type::Vec(_))));
                if is_vec && RESIZING_METHODS.contains(&ident.as_str()) {
                    self.check_resizing(node.token, expr);
                }
                let expr = expr.dereferenced(derefs);
                if takes_self_value(callee) {
                    self.visit_self_value(&expr);
                } else {
                    self.visit_place(&expr);
                }
                self.visit_all(args);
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
                self.visit_all(args);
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
            NodeKind::If { cond, then, els } => {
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
            } => self.visit_loop(*loop_seq, None, LoopHead::Condition(cond), then),
            NodeKind::Loop { then, loop_seq, .. } => {
                self.visit_loop(*loop_seq, None, LoopHead::Endless, then)
            }
            NodeKind::For {
                iter,
                arm,
                loop_seq,
            } => {
                self.visit_iter(iter);
                self.visit_loop(
                    *loop_seq,
                    path_of(&iterated(iter)),
                    LoopHead::Pattern(&arm.pattern),
                    &arm.body,
                );
            }
            NodeKind::Range { begin, end, .. } => {
                self.visit(begin);
                self.visit(end);
            }
            NodeKind::Assign { lhs, rhs } => self.visit_assign(node.token, lhs, rhs),
            NodeKind::Return { expr, .. } => {
                if let Some(expr) = expr {
                    self.visit(expr);
                    self.check_returned(expr);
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
            // 数値に変換するだけなので、`enum`の場合でも移動しない
            NodeKind::Cast { expr, .. }
            | NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref,
                expr,
            } => self.visit_place(expr),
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
                .is_none_or(|ty| ty.copyable() || self.p.implements(&ty, of_trait))
        })
    }

    /// `&`のない`self`を受け取るメソッドの前にある式。参照の場合は、参照先の値を使う
    fn visit_self_value(&mut self, node: &Node) {
        if matches!(self.type_of(node), Some(Type::Ptr(_))) {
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
            NodeKind::ArrayRef { expr, idx } => {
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
        if matches!(self.type_of(&expr)?, Type::Ptr(_)) {
            return None;
        }
        let mut place = self.place(&expr)?;
        place.path.push(segment.to_string());
        Some(place)
    }

    fn visit_match(&mut self, expr: &Node, ty: &Type, arms: &[Arm]) {
        self.visit_place(expr);
        // 値の全体を入れる変数の状態
        let whole = self.value_state(expr);
        let is_ref = matches!(ty, Type::Ptr(_));
        let part = VarState {
            local_target: whole.local_target.clone().filter(|_| is_ref),
            ..VarState::INITIALIZED
        };
        let mut after = State::unreachable();
        let mut is_guarded = false;
        for Arm {
            pattern,
            guard,
            body,
        } in arms
        {
            // 前の分岐の条件で、値を移動していることがある
            if is_guarded && let Some(place) = self.place(expr) {
                self.use_place(&place, false);
            }
            let mut next = self.state.clone();
            for obj in pattern.variables() {
                self.state.vars.insert(Rc::as_ptr(obj), part.clone());
            }
            for pattern in pattern.alternatives() {
                if let PatternKind::Variable(obj) = &pattern.kind {
                    self.state.vars.insert(Rc::as_ptr(obj), whole.clone());
                }
            }
            if let Some(guard) = guard {
                self.visit(guard);
                self.check_moved_in_guard(pattern, guard.token);
                next.join(self.state.clone());
                is_guarded = true;
            }
            if self.check == Check::Move && !is_ref {
                self.move_into_pattern(expr, pattern, ty, None);
            }
            self.visit(body);
            after.join(std::mem::replace(&mut self.state, next));
        }
        self.state = after;
    }

    /// 式の型。場所を表す式と、参照を返す式に使われるものだけを調べる
    fn type_of(&self, node: &Node) -> Option<Type> {
        match &node.kind {
            NodeKind::Variable { obj } | NodeKind::Struct { obj, .. } => {
                Some(obj.borrow().ty.get_type())
            }
            NodeKind::Field {
                expr,
                ident,
                derefs,
            } => {
                let (_, field) = self.p.find_field(
                    &self.type_of(&expr.dereferenced(derefs))?.auto_deref(),
                    ident,
                )?;
                Some(field.borrow().ty.get_type())
            }
            NodeKind::ArrayRef { expr, .. } => match self.type_of(expr)?.auto_deref() {
                Type::Vec(ty) => Some(ty.get_type()),
                _ => None,
            },
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => match self.type_of(expr)? {
                Type::Ptr(ty) | Type::Box(ty) => Some(ty.get_type()),
                _ => None,
            },
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref,
                expr,
            } => Some(Type::Ptr(RRType::new(self.type_of(expr)?))),
            NodeKind::Try { ty, .. } => Some(ty.get_type().type_args().first()?.get_type()),
            NodeKind::Call { callee, .. }
            | NodeKind::CallValue { callee, .. }
            | NodeKind::Method { callee, .. } => {
                Some(callee.borrow().as_ref()?.result_type().get_type())
            }
            NodeKind::Block { stmts } => self.type_of(stmts.last()?),
            NodeKind::If { then, els, .. } => {
                self.type_of(then).or_else(|| self.type_of(els.as_ref()?))
            }
            NodeKind::Match { arms, .. } => arms.iter().find_map(|arm| self.type_of(&arm.body)),
            _ => None,
        }
    }

    fn visit_let(&mut self, token: &[Token], obj: &Rc<RefCell<Object>>, init: Option<&Node>) {
        let id = Rc::as_ptr(obj);
        let mut value = VarState::INITIALIZED;
        if let Some(init) = init {
            self.visit(init);
            value = self.value_state(init);
        }
        // ループの中では、繰り返すたびに新しい変数になる
        let is_assigned = obj.borrow().assigned;
        self.state.vars.insert(
            id,
            if is_assigned {
                VarState::INITIALIZED
            } else {
                VarState::UNINITIALIZED
            },
        );
        if init.is_some() {
            self.assign(token, obj, value);
        }
    }

    /// 式の値を入れた変数の状態
    fn value_state(&self, node: &Node) -> VarState {
        VarState {
            local_target: self.local_target(node),
            closures: self.stored_closures(node),
            ..VarState::INITIALIZED
        }
    }

    /// 変数に値を入れる。`value`は、値を入れた後の状態
    fn assign(&mut self, token: &[Token], obj: &Rc<RefCell<Object>>, value: VarState) {
        let id = Rc::as_ptr(obj);
        if !obj.borrow().is_mutable()
            && self.state.get(&id).assigned != Assigned::No
            && self.should_report(Check::Assignment)
        {
            e0028(self.p.at(token), &obj.borrow().name);
        }
        self.state.vars.insert(id, value);
    }

    /// `lhs`に代入する値の式
    fn visit_new_value(&mut self, lhs: &Node, rhs: &Node) {
        // `a += b`は、`a = a + b`に置き換えている。元の値の代わりに、すぐに新しい値が入るので、
        // 値を移動できない場所にある場合も使える
        if let NodeKind::BinaryOp { lhs: old, rhs, .. } = &rhs.kind
            && std::ptr::eq(old.token, lhs.token)
            && self.place(lhs).is_none_or(|place| self.is_captured(&place))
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
                self.assign(token, obj, self.value_state(rhs));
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
                self.use_place(&place, true);
                self.visit_new_value(lhs, rhs);
                // 移動した部分に、新しい値が入る
                let id = Rc::as_ptr(&place.obj);
                let mut var = self.state.get(&id);
                var.moved.retain(|moved| !moved.starts_with(&place.path));
                self.state.vars.insert(id, var);
            }
            NodeKind::ArrayRef { expr, idx } => {
                self.visit_place(expr);
                self.visit(idx);
                self.visit_new_value(lhs, rhs);
            }
            // 代入できない式は、型検査でエラーになる
            _ => self.visit(rhs),
        }
    }
}

/// 場所を表す式の変数と、フィールドの名前。`*`があるかどうかは区別しない
type PlacePath = (VarId, Vec<String>);

fn path_of(node: &Node) -> Option<PlacePath> {
    match &node.kind {
        NodeKind::Variable { obj } => Some((Rc::as_ptr(obj), vec![])),
        NodeKind::Field { expr, ident, .. } => {
            let (id, mut path) = path_of(expr)?;
            path.push(ident.clone());
            Some((id, path))
        }
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Deref,
            expr,
        } => path_of(expr),
        _ => None,
    }
}

/// 場所を表す式の、プログラムでの書き方
fn describe_place(node: &Node) -> String {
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
