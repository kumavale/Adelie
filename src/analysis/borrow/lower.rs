//! 関数の本体を、変数と参照の使い方を並べたものに変換する

use crate::analysis::borrow::call::Passed;
use crate::analysis::borrow::content::{Content, carries, runs_closure_on_drop};
use crate::analysis::borrow::effect::{Effect, Flow};
use crate::analysis::borrow::reach::{Declaration, borrowed_params};
use crate::analysis::borrow::report::{describe, report_immutable};
use crate::analysis::borrow::{
    Access, Block, BlockId, Body, Checked, Hold, Loan, Local, LocalId, OutsideKind, Place, Step,
    check_body,
};
use crate::analysis::flow::moves::moves_from_place;
use crate::analysis::flow::ownership::is_moved_by_cast;
use crate::analysis::node_type::type_of;
use crate::error::{Code, report_error};
use crate::program::Program;
use crate::program::drops::NeedsDrop;
use crate::program::function::Function;
use crate::program::object::Object;
use crate::program::types::{RRType, RefKind, Type};
use crate::syntax::ast::{Builtin, Node, NodeKind, UnaryOpKind};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::collections::{BTreeMap, HashMap};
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
    closures: HashMap<String, Checked>,
    /// なくなる時に、`Drop`がクロージャを呼び出すかもしれない変数と、それを宣言した場所
    drops: BTreeMap<LocalId, &'t [Token]>,
}

/// `func`の本体を変換する
pub(super) fn lower<'t>(p: &Program, func: &Function<'t>, is_closure: bool) -> Body<'t> {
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
        drops: BTreeMap::new(),
    };
    lowering.current = lowering.new_block();
    lowering.exit = lowering.new_block();
    let rettype = func.rettype.get_type();
    let left = lowering.parameters(func, &rettype, is_closure);
    let result = lowering.value(&func.statements.borrow(), Some(&rettype));
    lowering.exits(result, &rettype, func.result_token());

    // 引数の参照の先や、クロージャの外側の変数に入れた参照は、関数が終わった後も使える
    lowering.current = lowering.exit;
    for local in std::mem::take(&mut lowering.scopes[0].locals)
        .into_iter()
        .rev()
    {
        if !left.iter().any(|(other, _)| *other == local) {
            lowering.end(local);
        }
    }
    let captured = lowering.body.locals.iter().enumerate();
    let captured = captured.filter_map(|(local, kind)| match kind {
        Local::Captured(obj) => {
            let content = Content::new(p, &obj.borrow().ty.get_type());
            content.can_hold_any().then_some((local, content))
        }
        _ => None,
    });
    let captured = captured.collect::<Vec<_>>();
    for (local, content) in left.into_iter().chain(captured) {
        lowering.emit(Step::Leave {
            local,
            content,
            token: func.token,
        });
    }
    lowering.body
}

impl<'t> Lowering<'_, '_, 't> {
    /// 仮引数を宣言する。参照の先が、関数が終わった後も使えるものと、参照の先にある値が持つものを返す
    fn parameters(
        &mut self,
        func: &Function<'t>,
        rettype: &Type,
        is_closure: bool,
    ) -> Vec<(LocalId, Content)> {
        let params = func.symbol_table.borrow().objs.clone();
        let params = params.iter().filter(|obj| obj.borrow().is_param());
        let params = params.map(|obj| {
            let content = Content::new(self.p, &obj.borrow().ty.get_type());
            (self.declare(obj, func.token), content)
        });
        let params = params.collect::<Vec<_>>();
        self.body.params = params.iter().map(|(local, _)| *local).collect();
        if !is_closure && Content::new(self.p, rettype).has_reference() {
            self.add_undeclared(func, &params);
        }
        let left = params
            .iter()
            .filter_map(|(local, content)| match content.refs.first() {
                Some(RefKind::Mut) => Some((*local, content.target())),
                // .NETのオブジェクトに入れたものは、関数が終わった後も取り出せる
                _ => content.has_object.then(|| (*local, content.inner())),
            })
            .filter(|(_, content)| content.can_hold_any())
            .collect::<Vec<_>>();
        // 引数が指すものを、関数が終わった後も使えるクロージャに入れることがあるか
        let keeps_closure = |content: &Content| content.has_closure && !content.has_reference();
        if is_closure
            || keeps_closure(&Content::new(self.p, rettype))
            || left.iter().any(|(_, content)| keeps_closure(content))
        {
            for (local, content) in &params {
                self.add_outside(*local, content);
            }
        }
        left
    }

    /// トレイトの関数を実装する`func`の場合に、結果に入らないことになっている、参照の先にあるものを加える
    fn add_undeclared(&mut self, func: &Function, params: &[(LocalId, Content)]) {
        let Some((tr, expect)) = self.p.find_implemented(func) else {
            return;
        };
        let types = expect.symbol_table.borrow();
        let types = types.objs.iter().filter(|obj| obj.borrow().is_param());
        let types = types.map(|obj| Some(obj.borrow().ty.get_type()));
        let types = types.collect::<Vec<_>>();
        let given = Declaration::of_trait(self.p, &expect);
        let given = given.given(&types, &expect.rettype.get_type());
        for ((of, content), (ty, given)) in params.iter().zip(types.iter().zip(given)) {
            if matches!(ty, Some(Type::Ptr(..))) && !given.borrow {
                let hold = Hold::Reference(content.refs.len().saturating_sub(1));
                self.add_outside_loan(*of, OutsideKind::Undeclared, hold);
            }
        }
        self.body.implements = Some(format!("{}::{}", tr.name, func.name));
    }

    /// 仮引数か、クロージャの外側の変数`of`に、最初から入っている値が指すものを加える
    fn add_outside(&mut self, of: LocalId, content: &Content) {
        let depth = content.refs.len();
        let outer = Hold::Reference(depth.saturating_sub(1));
        let kinds = [
            (depth > 0, OutsideKind::Target, outer),
            (depth > 1, OutsideKind::InnerTarget, Hold::Reference(0)),
            (content.has_inner, OutsideKind::Content, Hold::Inner),
            (content.has_closure, OutsideKind::Content, Hold::Closure),
        ];
        for (_, kind, hold) in kinds.into_iter().filter(|(is_held, ..)| *is_held) {
            self.add_outside_loan(of, kind, hold);
        }
    }

    fn add_outside_loan(&mut self, of: LocalId, kind: OutsideKind, hold: Hold) {
        let outside = self.new_local(Local::Outside { of, kind });
        let flow = (hold == Hold::Closure).then(|| Flow {
            gives: true,
            ..Flow::default()
        });
        self.body.loans.push(Loan {
            place: Place::new(outside),
            kind: RefKind::Shared,
            content: Content::default(),
            token: &[],
            flow,
        });
        self.body
            .outside
            .push((of, self.body.loans.len() - 1, hold));
    }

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

    pub(super) fn new_local(&mut self, local: Local) -> LocalId {
        self.body.locals.push(local);
        self.body.locals.len() - 1
    }

    /// 途中の計算の結果が持つ参照を入れるもの
    pub(super) fn new_value(&mut self) -> LocalId {
        let value = self.new_local(Local::Value);
        self.assign_new(None, value);
        value
    }

    pub(super) fn new_iterated(&mut self, from: LocalId) -> LocalId {
        let iterated = self.new_local(Local::Iterated);
        self.assign_new(Some(from), iterated);
        iterated
    }

    /// 引数や添字を計算した後で使う`place`を、計算が終わるまで借用する
    pub(super) fn reserve(&mut self, place: &Place, kind: RefKind, token: &'t [Token]) -> LocalId {
        self.access(place, Access::Reserve(kind), token);
        let held = self.new_value();
        self.add_loan(place.clone(), None, RefKind::Shared, token, held);
        held
    }

    /// 計算している間だけ借用する参照`held`を、使い終わる
    pub(super) fn release(&mut self, held: LocalId) {
        self.emit(Step::Use(held));
        self.emit(Step::End(held));
    }

    /// 宣言した`to`に、最初の値を入れる
    pub(super) fn assign_new(&mut self, from: Option<LocalId>, to: LocalId) {
        self.emit(Step::Assign {
            from,
            to,
            is_new: true,
        });
    }

    /// 今のスコープが終わるまで残る、一時的な変数。`Drop`が必要な値は、`is_extended`でなければ、文の終わりでなくなる。
    /// それ以外の値は、なくなっても参照を使えるので、変数と同じスコープが終わるまで残ることにする
    pub(super) fn new_temporary(
        &mut self,
        from: Option<LocalId>,
        node: &Node<'t>,
        is_extended: bool,
    ) -> LocalId {
        let ty = type_of(self.p, node);
        let ty = ty.as_ref();
        let temporary = self.new_local(Local::Temporary { is_index: false });
        let is_short = !is_extended && ty.is_some_and(|ty| self.p.needs_drop(ty) != NeedsDrop::No);
        self.scope(is_short).push(temporary);
        self.assign_new(from, temporary);
        if from.is_some() && ty.is_some_and(|ty| runs_closure_on_drop(self.p, ty)) {
            self.drops.insert(temporary, node.token);
        }
        temporary
    }

    pub(super) fn flow(&mut self, from: Option<LocalId>, to: LocalId) {
        if let Some(from) = from {
            self.emit(Step::Flow { from, to });
        }
    }

    /// `values`を中に入れた値
    fn wrap(&mut self, values: Vec<Option<LocalId>>) -> Option<LocalId> {
        let mut values = values.into_iter().flatten().peekable();
        values.peek()?;
        let to = self.new_value();
        values.for_each(|from| self.emit(Step::Wrap { from, to }));
        Some(to)
    }

    /// `from`から取り出した、`ty`型の値
    fn unwrap(&mut self, from: Option<LocalId>, ty: &Type) -> Option<LocalId> {
        let content = Content::new(self.p, ty);
        let from = from.filter(|_| content.can_hold_any())?;
        let to = self.new_value();
        self.emit(Step::Take {
            from,
            to,
            content,
            is_borrowed: false,
        });
        Some(to)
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

    /// 今のスコープで、`token`に書いた変数を宣言する
    pub(super) fn declare(&mut self, obj: &Rc<RefCell<Object>>, token: &'t [Token]) -> LocalId {
        // `A(x) | B(x)`のように、同じ変数を複数の場所に書くこともある
        let id = match self.ids.get(&Rc::as_ptr(obj)) {
            Some(id) => *id,
            None => {
                let id = self.new_local(Local::Variable(Rc::clone(obj)));
                self.ids.insert(Rc::as_ptr(obj), id);
                if runs_closure_on_drop(self.p, &obj.borrow().ty.get_type()) {
                    self.drops.insert(id, token);
                }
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
                self.add_outside(id, &Content::new(self.p, &obj.borrow().ty.get_type()));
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
        self.end_scope();
        self.scopes.pop();
    }

    /// 最も内側のスコープにある値を使い終わる
    pub(super) fn end_scope(&mut self) {
        self.end_scopes(self.scopes.len() - 1);
    }

    /// `depth`個より内側のスコープから抜ける
    fn end_scopes(&mut self, depth: usize) {
        let scopes = self.scopes[depth..].iter();
        let locals = scopes.flat_map(|scope| &scope.locals).rev();
        for local in locals.copied().collect::<Vec<_>>() {
            self.end(local);
        }
    }

    /// `local`がなくなる
    fn end(&mut self, local: LocalId) {
        self.drop_value(Some(local), self.drops.get(&local).copied());
        self.emit(Step::End(local));
    }

    /// `Drop`がクロージャを呼び出すかもしれない`value`の、後始末をする。`token`は、その値を作った場所
    pub(super) fn drop_value(&mut self, value: Option<LocalId>, token: Option<&'t [Token]>) {
        if let Some(token) = token {
            self.run(value, token, None, token, true);
        }
    }

    /// `value`が持つクロージャを呼び出すかもしれない
    pub(super) fn run(
        &mut self,
        value: Option<LocalId>,
        token: &'t [Token],
        name: Option<String>,
        call: &'t [Token],
        is_drop: bool,
    ) {
        if let Some(value) = value {
            self.emit(Step::Run {
                value,
                token,
                name,
                call,
                is_drop,
                is_kept: false,
            });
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
                content: Content::new(self.p, ty),
                token,
            });
        }
        // 仮引数は、`exit`でなくなる
        self.end_scopes(1);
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
            content: ty.map_or_else(Content::default, |ty| Content::new(self.p, ty)),
            token,
            flow: None,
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
        !self.p.is_copy(ty) && (is_variable || moves_from_place(self.p, ty))
    }

    /// 型引数を置き換える前の型が`declared`の場所に入れる`node`が、`fn(&T) -> U`型のクロージャの場合に、
    /// `U`に、引数の参照を入れないかを調べる。クロージャを呼び出す側では、結果が引数を参照することが分からない
    pub(super) fn check_callback(&self, node: &Node<'t>, declared: &Type) {
        let Type::Fn(_, params, rettype) = declared else {
            return;
        };
        let Some(Type::Fn(_, actual_params, actual_ret)) = type_of(self.p, node) else {
            return;
        };
        if !Content::new(self.p, &actual_ret.get_type()).has_reference() {
            return;
        }
        let known = borrowed_params(self.p, params, rettype);
        let returned = match &node.kind {
            NodeKind::Lambda { name } => {
                let checked = self.closures.get(name);
                checked.map_or(vec![], |checked| checked.returned.clone())
            }
            _ => borrowed_params(self.p, &actual_params, &actual_ret),
        };
        if returned.iter().any(|param| !known.contains(param)) {
            let at = self.p.at(node.token);
            report_error(
                at,
                Code::DanglingReference,
                "the result of the closure refers to its parameter",
            );
            let copy = match actual_ret.get_type() {
                Type::Ptr(_, value) if self.p.is_copy(&value.get_type()) => "adding `*`",
                _ => "adding `.clone()`",
            };
            at.help(&format!("the parameter can only be used in the closure, so return a copy of the value instead, for example by {copy}"));
        }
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
                let value = self.value(expr, None);
                if value.is_some()
                    && type_of(self.p, expr).is_some_and(|ty| runs_closure_on_drop(self.p, &ty))
                {
                    self.drop_value(value, Some(expr.token));
                }
                None
            }
            NodeKind::Builtin { kind, args } => {
                self.inspect(&args.iter().collect::<Vec<_>>(), node.token);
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
                pattern,
                ty,
                init,
                els,
                ..
            } => {
                self.let_pattern(pattern, &ty.get_type(), init, els.as_deref());
                None
            }
            NodeKind::Struct {
                obj,
                names,
                values: nodes,
                base,
                ..
            } => {
                let mut values = self.values(nodes);
                let fields = self.p.struct_fields(&obj.borrow().ty.get_type());
                let fields = fields.unwrap_or_default();
                for (name, node) in names.iter().zip(nodes) {
                    let mut fields = fields.iter();
                    let field = fields.find(|field| field.borrow().name == name.name);
                    if let Some(ty) = field.and_then(|field| field.borrow().declared.clone()) {
                        self.check_callback(node, &ty.get_type());
                    }
                }
                for value in base.iter().flat_map(|base| base.values()) {
                    values.push(self.value(&value, None));
                }
                self.wrap(values)
            }
            NodeKind::Array { items: values, .. } | NodeKind::Tuple { items: values } => {
                let values = self.values(values);
                self.wrap(values)
            }
            NodeKind::Repeat { value, .. } => {
                let value = self.value(value, None);
                self.wrap(vec![value])
            }
            NodeKind::Call { path, args, callee } => {
                let result = self.call(node.token, &args.values, callee);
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
            } => {
                let expr = expr.dereferenced(derefs);
                self.method(node.token, &expr, ident, &args.values, callee)
            }
            NodeKind::CallValue {
                expr, args, callee, ..
            } => self.call_value(node.token, expr, &args.values, callee),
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
            NodeKind::If {
                cond, then, els, ..
            } => {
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
            NodeKind::Match {
                kind,
                expr,
                ty,
                arms,
                ..
            } => self.match_arms(*kind, expr, &ty.get_type(), arms, expect),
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
                ..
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
            NodeKind::Try {
                expr,
                ty,
                func_retty,
                ..
            } => {
                let value = self.value(expr, None);
                let args = ty.get_type().type_args();
                let carries = |ty: &RRType| carries(self.p, &ty.get_type());
                let error = value.filter(|_| args.get(1).is_some_and(carries));
                let value = args
                    .first()
                    .and_then(|ty| self.unwrap(value, &ty.get_type()));
                let before = self.current;
                self.enter_block();
                self.exits(error, &func_retty.get_type(), node.token);
                self.current = before;
                self.enter_block();
                value
            }
            NodeKind::Cast { expr, ty } => {
                let (from, to) = (type_of(self.p, expr), ty.get_type());
                let value = if from.is_none_or(|from| is_moved_by_cast(&from, &to)) {
                    self.value(expr, None)
                } else {
                    self.read(expr)
                };
                value.filter(|_| carries(self.p, &to))
            }
            NodeKind::UnaryOp { .. } if let Some(slice) = node.sliced() => {
                self.value(slice, expect)
            }
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref(RefKind::Shared),
                expr,
            } if expr.is_literal() => {
                self.take_extends();
                None
            }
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
            NodeKind::UnaryOp { expr, .. } => self.calculate(node, &[expr]),
            NodeKind::BinaryOp { kind, lhs, rhs } => {
                if kind.is_comparison() {
                    self.inspect(&[lhs, rhs], node.token);
                    None
                } else {
                    self.calculate(node, &[lhs, rhs])
                }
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

    /// 計算する演算子。構造体などの場合は、トレイトのメソッドを呼び出す
    fn calculate(&mut self, node: &Node<'t>, operands: &[&Node<'t>]) -> Option<LocalId> {
        let operands = operands.iter().map(|operand| {
            let value = self.value(operand, None);
            Passed::new(operand, value, type_of(self.p, operand))
        });
        let operands = operands.collect();
        self.finish_call(node.token, operands, type_of(self.p, node), None)
    }

    fn block(&mut self, stmts: &[Node<'t>], expect: Option<&Type>) -> Option<LocalId> {
        // `return`の後ろは実行しない
        let end = stmts
            .iter()
            .position(|stmt| matches!(stmt.kind, NodeKind::Return { .. }));
        let stmts = end.map_or(stmts, |end| &stmts[..=end]);
        let (last, stmts) = stmts.split_last()?;
        for stmt in stmts {
            if stmt.binds_operand() {
                self.value(stmt, None);
                continue;
            }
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
            Some(init) if obj.borrow().is_ignored() && init.denotes_place() => {
                self.place(init);
                None
            }
            Some(init) => self.value(init, Some(&ty)),
            None => None,
        };
        let id = self.declare(obj, token);
        if init.is_some() {
            self.access(&Place::new(id), Access::Write, token);
        }
        self.assign_new(value, id);
    }

    fn assign(&mut self, token: &'t [Token], lhs: &Node<'t>, rhs: &Node<'t>) {
        // 代入できない式は、型検査でエラーになる
        let ty = type_of(self.p, lhs);
        let value = self.value(rhs, ty.as_ref());
        let drops = ty
            .as_ref()
            .is_some_and(|ty| runs_closure_on_drop(self.p, ty))
            .then_some(token);
        if let NodeKind::Variable { obj } = &lhs.kind {
            let to = self.variable(obj);
            self.access(&Place::new(to), Access::Write, token);
            self.drop_value(Some(to), drops);
            self.emit(Step::Assign {
                from: value,
                to,
                is_new: false,
            });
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
        if let NodeKind::Field { expr, ident, .. } = &lhs.kind {
            let owner = type_of(self.p, expr).map(Type::auto_deref);
            let fields = owner.and_then(|ty| self.p.struct_fields(&ty));
            let mut fields = fields.into_iter().flatten();
            let field = fields.find(|field| field.borrow().name == *ident);
            if let Some(ty) = field.and_then(|field| field.borrow().declared.clone()) {
                self.check_callback(rhs, &ty.get_type());
            }
        }
        self.access(&place, Access::Write, token);
        self.drop_value(Some(place.local), drops);
        let content = ty.map(|ty| Content::new(self.p, &ty)).unwrap_or_default();
        if content.can_hold_any() {
            self.emit(Step::Write {
                from: value,
                place,
                content,
            });
        }
    }

    fn lambda(&mut self, name: &str, token: &'t [Token]) -> Option<LocalId> {
        let closure = self.p.find_closure(name);
        let effects = match self.closures.get(name) {
            Some(checked) => checked.effects.clone(),
            None => {
                let checked = check_body(self.p, &closure.func, true);
                let effects = checked.effects.clone();
                self.closures.insert(name.to_string(), checked);
                effects
            }
        };
        if effects.is_empty() {
            return None;
        }
        let value = self.new_value();
        for effect in effects {
            let content = Content::new(self.p, &effect.variable.borrow().ty.get_type());
            let Effect {
                variable,
                path,
                kind,
                flow,
            } = effect.map(|obj| self.variable(obj));
            // 変数に入っている参照は、クロージャを通して使う
            if content.can_hold_any() {
                self.emit(Step::Use(variable));
            }
            self.body.loans.push(Loan {
                place: Place {
                    local: variable,
                    path,
                },
                kind,
                content,
                token,
                flow: Some(flow),
            });
            let loan = self.body.loans.len() - 1;
            self.emit(Step::Borrow { loan, dest: value });
        }
        if self.p.is_sent(&closure) {
            self.emit(Step::Share { value, token });
        }
        Some(value)
    }
}
