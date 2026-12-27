//! 関数の本体を、変数と参照の使い方を並べたものに変換する

use crate::analysis::borrow::report::{describe, report_immutable};
use crate::analysis::borrow::{
    Access, Block, BlockId, Body, Effect, Loan, Local, LocalId, Place, Step, carries, check_body,
    depth,
};
use crate::analysis::flow::moves::has_shared_content;
use crate::analysis::node_type::type_of;
use crate::program::Program;
use crate::program::drops::NeedsDrop;
use crate::program::function::Function;
use crate::program::object::Object;
use crate::program::types::{RefKind, Type};
use crate::syntax::ast::{Builtin, Node, NodeKind, UnaryOpKind};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

/// 変換しているループ
struct Loop {
    loop_seq: usize,
    /// `break`で移動するブロック
    after: BlockId,
    /// `continue`で移動するブロック
    head: BlockId,
    /// 1回分の処理の外側にあるスコープの数
    depth: usize,
}

/// 同じ場所でなくなる、変数と一時的な値
#[derive(Default)]
struct Scope {
    /// 文が終わるとなくなるものだけが入るか。変数は入らない
    is_statement: bool,
    locals: Vec<LocalId>,
}

pub(super) struct Lowering<'p, 'a, 't> {
    pub(super) p: &'p Program<'a>,
    pub(super) body: Body<'t>,
    /// 変数の番号
    ids: HashMap<*const RefCell<Object>, LocalId>,
    /// 続きを加えるブロック
    current: BlockId,
    /// 関数から戻る時に移動するブロック
    exit: BlockId,
    /// 外側から順番に並べたもの
    scopes: Vec<Scope>,
    /// `let x = &f();`のように、次の一時的な値を、変数と同じスコープが終わるまで残すか
    extends: bool,
    loops: Vec<Loop>,
    /// 調べたクロージャの名前と、その結果
    closures: HashMap<String, Vec<Effect>>,
}

/// `func`の本体を変換する
pub(super) fn lower<'t>(p: &Program, func: &Function<'t>) -> Body<'t> {
    let mut lowering = Lowering {
        p,
        body: Body::default(),
        ids: HashMap::new(),
        current: 0,
        exit: 0,
        scopes: vec![Scope::default()],
        extends: false,
        loops: vec![],
        closures: HashMap::new(),
    };
    lowering.current = lowering.new_block();
    lowering.exit = lowering.new_block();
    let params = func.symbol_table.borrow().objs.clone();
    let params = params
        .iter()
        .filter(|obj| obj.borrow().is_param())
        .map(|obj| lowering.declare(obj))
        .collect::<Vec<_>>();
    let result = lowering.value(&func.statements, Some(&func.rettype.get_type()));
    lowering.exits(
        result,
        &func.rettype.get_type(),
        func.statements.result_token(),
    );

    // 引数の参照の先や、クロージャの外側の変数に入れた参照は、関数が終わった後も使える
    lowering.current = lowering.exit;
    for id in 0..lowering.body.locals.len() {
        let is_used = match &lowering.body.locals[id] {
            Local::Captured(obj) => carries(p, &obj.borrow().ty.get_type()),
            Local::Variable(obj) if params.contains(&id) => {
                matches!(obj.borrow().ty.get_type(), Type::Ptr(RefKind::Mut, ty) if carries(p, &ty.get_type()))
            }
            _ => false,
        };
        if is_used {
            lowering.emit(Step::Use(id));
        }
    }
    lowering.body
}

impl<'t> Lowering<'_, '_, 't> {
    /// `let x = &f();`のように、変数に入れる`init`が一時的な値の参照の場合は、その値を、変数と同じ時まで残す
    pub(super) fn extend_temporary(&mut self, init: &Node<'t>) {
        self.extends = matches!(
            init.kind,
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref(_),
                ..
            }
        );
    }

    pub(super) fn emit(&mut self, step: Step<'t>) {
        self.body.blocks[self.current].steps.push(step);
    }

    pub(super) fn new_block(&mut self) -> BlockId {
        self.body.blocks.push(Block::default());
        self.body.blocks.len() - 1
    }

    /// 今のブロックの後に、`to`を実行することがある
    pub(super) fn goto(&mut self, to: BlockId) {
        self.body.blocks[self.current].next.push(to);
    }

    /// 今のブロックの後に実行する、新しいブロックに移る
    pub(super) fn enter_block(&mut self) {
        let block = self.new_block();
        self.goto(block);
        self.current = block;
    }

    pub(super) fn current(&self) -> BlockId {
        self.current
    }

    pub(super) fn set_current(&mut self, block: BlockId) {
        self.current = block;
    }

    /// 後ろには到達しない
    pub(super) fn diverge(&mut self) {
        self.current = self.new_block();
    }

    fn new_local(&mut self, local: Local) -> LocalId {
        self.body.locals.push(local);
        self.body.locals.len() - 1
    }

    /// 途中の計算の結果が持つ参照を入れるもの
    pub(super) fn new_value(&mut self) -> LocalId {
        let value = self.new_local(Local::Value);
        self.emit(Step::Assign {
            from: None,
            to: value,
        });
        value
    }

    pub(super) fn new_iterated(&mut self, from: LocalId) -> LocalId {
        let iterated = self.new_local(Local::Iterated);
        self.emit(Step::Assign {
            from: Some(from),
            to: iterated,
        });
        iterated
    }

    /// 今のスコープが終わるまで残る、一時的な変数。`Drop`が必要な値は、`is_extended`でなければ、文の終わりでなくなる。
    /// それ以外の値は、なくなっても参照を使えるので、変数と同じスコープが終わるまで残ることにする
    pub(super) fn new_temporary(
        &mut self,
        from: Option<LocalId>,
        ty: Option<&Type>,
        is_extended: bool,
    ) -> LocalId {
        let temporary = self.new_local(Local::Temporary);
        let is_short = !is_extended && ty.is_some_and(|ty| self.p.needs_drop(ty) != NeedsDrop::No);
        self.scope(is_short).push(temporary);
        self.emit(Step::Assign {
            from,
            to: temporary,
        });
        temporary
    }

    pub(super) fn flow(&mut self, from: Option<LocalId>, to: LocalId) {
        if let Some(from) = from {
            self.emit(Step::Flow { from, to });
        }
    }

    /// `values`の全ての参照を持つ値
    pub(super) fn union(&mut self, values: Vec<Option<LocalId>>) -> Option<LocalId> {
        let mut values = values.into_iter().flatten().peekable();
        values.peek()?;
        let result = self.new_value();
        values.for_each(|value| self.flow(Some(value), result));
        Some(result)
    }

    /// 最も内側のスコープ。`is_short`ではない場合は、文のスコープを除く
    fn scope(&mut self, is_short: bool) -> &mut Vec<LocalId> {
        let mut scopes = self.scopes.iter_mut();
        let scope = scopes.rfind(|scope| is_short || !scope.is_statement);
        &mut scope.expect("no scope").locals
    }

    /// 次の一時的な値を、変数と同じスコープが終わるまで残すか
    pub(super) fn take_extends(&mut self) -> bool {
        std::mem::take(&mut self.extends)
    }

    /// 今のスコープで変数を宣言する
    pub(super) fn declare(&mut self, obj: &Rc<RefCell<Object>>) -> LocalId {
        // `A(x) | B(x)`のように、同じ変数を複数の場所に書くこともある
        let id = match self.ids.get(&Rc::as_ptr(obj)) {
            Some(id) => *id,
            None => {
                let id = self.new_local(Local::Variable(Rc::clone(obj)));
                self.ids.insert(Rc::as_ptr(obj), id);
                id
            }
        };
        let scope = self.scope(false);
        if !scope.contains(&id) {
            scope.push(id);
        }
        id
    }

    pub(super) fn variable(&mut self, obj: &Rc<RefCell<Object>>) -> LocalId {
        match self.ids.get(&Rc::as_ptr(obj)) {
            Some(id) => *id,
            None => {
                let id = self.new_local(Local::Captured(Rc::clone(obj)));
                self.ids.insert(Rc::as_ptr(obj), id);
                id
            }
        }
    }

    pub(super) fn enter_scope(&mut self) {
        self.scopes.push(Scope::default());
    }

    fn enter_statement(&mut self) {
        self.scopes.push(Scope {
            is_statement: true,
            ..Scope::default()
        });
    }

    pub(super) fn leave_scope(&mut self) {
        self.end_scopes(self.scopes.len() - 1);
        self.scopes.pop();
    }

    /// `depth`個より内側のスコープから抜ける
    fn end_scopes(&mut self, depth: usize) {
        let scopes = self.scopes[depth..].iter();
        let locals = scopes.flat_map(|scope| &scope.locals).rev();
        for local in locals.copied().collect::<Vec<_>>() {
            self.emit(Step::End(local));
        }
    }

    pub(super) fn enter_loop(&mut self, loop_seq: usize, head: BlockId, after: BlockId) {
        self.loops.push(Loop {
            loop_seq,
            after,
            head,
            depth: self.scopes.len(),
        });
    }

    pub(super) fn leave_loop(&mut self) {
        self.loops.pop();
    }

    /// 関数から戻る
    pub(super) fn exits(&mut self, value: Option<LocalId>, ty: &Type, token: &'t [Token]) {
        if let Some(value) = value {
            self.emit(Step::Return {
                value,
                is_ref: matches!(ty, Type::Ptr(..)),
                token,
            });
        }
        self.end_scopes(0);
        self.goto(self.exit);
        self.diverge();
    }

    pub(super) fn access(&mut self, place: &Place, access: Access, token: &'t [Token]) {
        self.emit(Step::Access {
            place: place.clone(),
            access,
            token,
        });
    }

    /// `ty`型の値がある`place`の参照を、`dest`に加える
    pub(super) fn add_loan(
        &mut self,
        place: Place,
        ty: Option<&Type>,
        kind: RefKind,
        token: &'t [Token],
        dest: LocalId,
    ) {
        self.body.loans.push(Loan {
            place,
            kind,
            depth: ty.map_or(0, depth),
            is_holder: ty.is_some_and(|ty| carries(self.p, ty)),
            token,
            is_closure: false,
        });
        let loan = self.body.loans.len() - 1;
        self.emit(Step::Borrow { loan, dest });
    }

    /// `ty`型の値がある`place`の参照を作る
    pub(super) fn borrow(
        &mut self,
        place: Place,
        ty: Option<&Type>,
        kind: RefKind,
        token: &'t [Token],
    ) -> LocalId {
        self.access(&place, Access::Borrow(kind), token);
        let dest = self.new_value();
        self.add_loan(place, ty, kind, token, dest);
        dest
    }

    /// `place`の値を変更できない場合は、エラーを報告する
    pub(super) fn check_mutable(&self, place: &Place, action: &str, token: &[Token]) {
        report_immutable(self.p, &self.body, place, action, token);
    }

    /// `ty`型の値を使うと、値が移動するか。`is_variable`は、変数の全体を使うかどうか
    pub(super) fn is_moved(&self, ty: &Type, is_variable: bool) -> bool {
        !self.p.is_copy(ty) && (is_variable || has_shared_content(self.p, ty, &mut vec![]))
    }

    pub(super) fn values(&mut self, nodes: &[Node<'t>]) -> Vec<Option<LocalId>> {
        nodes.iter().map(|node| self.value(node, None)).collect()
    }

    /// 式の値を使う。値が持つ参照を返す。`expect`は、値を入れる場所の型
    pub(super) fn value(&mut self, node: &Node<'t>, expect: Option<&Type>) -> Option<LocalId> {
        match &node.kind {
            NodeKind::Integer { .. }
            | NodeKind::Float { .. }
            | NodeKind::String { .. }
            | NodeKind::Path { .. }
            | NodeKind::Empty => None,
            NodeKind::Semi { expr } => {
                self.value(expr, None);
                None
            }
            NodeKind::Builtin { kind, args } => {
                args.iter().for_each(|arg| {
                    self.read(arg);
                });
                if *kind == Builtin::Panic {
                    self.diverge();
                }
                None
            }
            NodeKind::Lambda { name } => self.lambda(name, node.token),
            NodeKind::Let { obj, init } => {
                self.let_variable(node.token, obj, init.as_deref());
                None
            }
            NodeKind::LetPattern {
                pattern, ty, init, ..
            } => {
                self.let_pattern(pattern, &ty.get_type(), init);
                None
            }
            NodeKind::Struct { values, .. }
            | NodeKind::Array { items: values, .. }
            | NodeKind::Tuple { items: values } => {
                let values = self.values(values);
                self.union(values)
            }
            NodeKind::Repeat { value, .. } => self.value(value, None),
            NodeKind::Call { path, args, callee } => {
                let result = self.call(node.token, args, callee);
                if self.p.is_diverging(path) {
                    self.diverge();
                }
                result
            }
            NodeKind::Method {
                expr,
                ident,
                args,
                callee,
                derefs,
                ..
            } => self.method(node.token, &expr.dereferenced(derefs), ident, args, callee),
            NodeKind::CallValue {
                expr, args, callee, ..
            } => self.call_value(node.token, expr, args, callee),
            NodeKind::Variable { .. }
            | NodeKind::Field { .. }
            | NodeKind::ArrayRef { .. }
            | NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                ..
            } => self.place_value(node, expect),
            NodeKind::Block { stmts } => {
                self.enter_scope();
                let result = self.block(stmts, expect);
                self.leave_scope();
                result
            }
            NodeKind::If { cond, then, els } => {
                self.condition(cond);
                let result = self.new_value();
                let before = self.current;
                self.enter_block();
                let then = self.value(then, expect);
                self.flow(then, result);
                let after_then = std::mem::replace(&mut self.current, before);
                self.enter_block();
                let els = els.as_ref().and_then(|els| self.value(els, expect));
                self.flow(els, result);
                self.enter_block();
                self.body.blocks[after_then].next.push(self.current);
                then.or(els).map(|_| result)
            }
            NodeKind::Match { expr, ty, arms, .. } => {
                self.match_arms(expr, &ty.get_type(), arms, expect)
            }
            NodeKind::While {
                cond,
                then,
                loop_seq,
            } => {
                self.enter_block();
                let (head, after) = (self.current, self.new_block());
                self.condition(cond);
                self.goto(after);
                self.enter_block();
                self.loop_body(*loop_seq, head, after, then);
                None
            }
            NodeKind::Loop { then, loop_seq, .. } => {
                self.enter_block();
                let (head, after) = (self.current, self.new_block());
                self.loop_body(*loop_seq, head, after, then);
                None
            }
            NodeKind::For {
                iter,
                arm,
                loop_seq,
            } => {
                self.for_loop(iter, arm, *loop_seq);
                None
            }
            NodeKind::Range { begin, end, .. } => {
                self.value(begin, None);
                self.value(end, None);
                None
            }
            NodeKind::Assign { lhs, rhs } => {
                self.assign(node.token, lhs, rhs);
                None
            }
            NodeKind::Return { expr, func_retty } => {
                let ty = func_retty.get_type();
                let token = expr.as_ref().map_or(node.token, |expr| expr.token);
                let value = expr.as_ref().and_then(|expr| self.value(expr, Some(&ty)));
                self.exits(value, &ty, token);
                None
            }
            NodeKind::Break { loop_seq } => {
                self.jump(*loop_seq, |target| target.after);
                None
            }
            NodeKind::Continue { loop_seq } => {
                self.jump(*loop_seq, |target| target.head);
                None
            }
            NodeKind::Try { expr, ty, .. } => {
                let value = self.value(expr, None);
                let before = self.current;
                self.enter_block();
                self.exits(None, &Type::Unknown, node.token);
                self.current = before;
                self.enter_block();
                value.filter(|_| {
                    let args = ty.get_type().type_args();
                    args.first()
                        .is_some_and(|ty| carries(self.p, &ty.get_type()))
                })
            }
            // 所有している値を、他のクラスの値として移動する
            NodeKind::Cast { expr, ty } if matches!(ty.get_type(), Type::Owned(_)) => {
                self.value(expr, None)
            }
            NodeKind::Cast { expr, .. } => self.read(expr),
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref(kind),
                expr,
            } => {
                let place = self.place(expr);
                if *kind == RefKind::Mut {
                    let action = format!("borrow `{}` as mutable", describe(&self.body, &place));
                    self.check_mutable(&place, &action, node.token);
                }
                Some(self.borrow(place, type_of(self.p, expr).as_ref(), *kind, node.token))
            }
            NodeKind::UnaryOp { expr, .. } => {
                self.value(expr, None);
                None
            }
            NodeKind::BinaryOp { kind, lhs, rhs } => {
                if kind.is_comparison() {
                    self.compare(lhs, rhs);
                } else {
                    self.value(lhs, None);
                    self.value(rhs, None);
                }
                None
            }
            NodeKind::ShortCircuitOp { lhs, rhs, .. } => {
                self.value(lhs, None);
                let before = self.current;
                // 左辺だけで決まる場合は、右辺を実行しない
                self.enter_block();
                self.value(rhs, None);
                self.enter_block();
                self.body.blocks[before].next.push(self.current);
                None
            }
        }
    }

    fn block(&mut self, stmts: &[Node<'t>], expect: Option<&Type>) -> Option<LocalId> {
        let (last, stmts) = stmts.split_last()?;
        for stmt in stmts {
            self.enter_statement();
            self.value(stmt, None);
            self.leave_scope();
        }
        self.enter_statement();
        let result = self.value(last, expect);
        self.leave_scope();
        result
    }

    /// 条件の中の一時的な値は、条件を調べた後でなくなる
    fn condition(&mut self, cond: &Node<'t>) {
        self.enter_scope();
        self.value(cond, None);
        self.leave_scope();
    }

    pub(super) fn loop_body(
        &mut self,
        loop_seq: usize,
        head: BlockId,
        after: BlockId,
        then: &Node<'t>,
    ) {
        self.enter_loop(loop_seq, head, after);
        self.value(then, None);
        self.leave_loop();
        self.goto(head);
        self.current = after;
    }

    /// `break`と`continue`
    fn jump(&mut self, loop_seq: usize, target: impl Fn(&Loop) -> BlockId) {
        let found = self.loops.iter().rfind(|other| other.loop_seq == loop_seq);
        if let Some((block, depth)) = found.map(|found| (target(found), found.depth)) {
            self.end_scopes(depth);
            self.goto(block);
        }
        self.diverge();
    }

    fn let_variable(
        &mut self,
        token: &'t [Token],
        obj: &Rc<RefCell<Object>>,
        init: Option<&Node<'t>>,
    ) {
        let ty = obj.borrow().ty.get_type();
        if let Some(init) = init {
            self.extend_temporary(init);
        }
        let value = match init {
            // `let _ = a;`は、`a`の値を受け取らない
            Some(init) if obj.borrow().is_ignored() && init.denotes_place() => self.read(init),
            Some(init) => self.value(init, Some(&ty)),
            None => None,
        };
        let id = self.declare(obj);
        if init.is_some() {
            self.access(&Place::new(id), Access::Write, token);
        }
        self.emit(Step::Assign {
            from: value,
            to: id,
        });
    }

    fn assign(&mut self, token: &'t [Token], lhs: &Node<'t>, rhs: &Node<'t>) {
        // 代入できない式は、型検査でエラーになる
        let ty = type_of(self.p, lhs);
        let value = self.value(rhs, ty.as_ref());
        if let NodeKind::Variable { obj } = &lhs.kind {
            let to = self.variable(obj);
            self.access(&Place::new(to), Access::Write, token);
            self.emit(Step::Assign { from: value, to });
            return;
        }
        let place = self.place(lhs);
        let action = match &lhs.kind {
            NodeKind::Field { ident, .. } => format!("assign to field `{ident}`"),
            NodeKind::ArrayRef { expr, .. } => {
                let ty = type_of(self.p, expr).map(Type::auto_deref);
                format!(
                    "assign to an element of {}",
                    if matches!(ty, Some(Type::Array(..))) {
                        "an array"
                    } else {
                        "`Vec`"
                    }
                )
            }
            _ => "assign to the dereferenced value".to_string(),
        };
        self.check_mutable(&place, &action, token);
        self.access(&place, Access::Write, token);
        if let Some(from) = value {
            self.emit(Step::Store {
                from,
                to: place.local,
            });
        }
    }

    fn lambda(&mut self, name: &str, token: &'t [Token]) -> Option<LocalId> {
        let closure = self.p.find_closure(name);
        let effects = match self.closures.get(name) {
            Some(effects) => effects.clone(),
            None => {
                let effects = check_body(self.p, &closure.func);
                self.closures.insert(name.to_string(), effects.clone());
                effects
            }
        };
        if effects.is_empty() {
            return None;
        }
        let value = self.new_value();
        for (obj, kind) in effects {
            let place = Place::new(self.variable(&obj));
            self.body.loans.push(Loan {
                place,
                kind,
                depth: depth(&obj.borrow().ty.get_type()),
                is_holder: carries(self.p, &obj.borrow().ty.get_type()),
                token,
                is_closure: true,
            });
            let loan = self.body.loans.len() - 1;
            self.emit(Step::Borrow { loan, dest: value });
        }
        Some(value)
    }
}
