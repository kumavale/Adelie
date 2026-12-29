//! 参照を使っている間の、値の変更を探す

use crate::analysis::borrow::content::Content;
use crate::analysis::borrow::effect::{Effect, Effects, Flow};
use crate::analysis::borrow::state::{State, Transfer};
use crate::analysis::borrow::{
    Access, BlockId, Body, Hold, LoanId, Local, LocalId, OutsideKind, Place, Segment, Step,
};
use crate::program::types::RefKind;
use crate::syntax::token::Token;
use std::collections::BTreeSet;

/// 後で使う変数
type Live = BTreeSet<LocalId>;

/// 参照を持つ変数を、次に使う方法
#[derive(Clone, Copy)]
pub(super) enum NextUse<'t> {
    At(&'t [Token]),
    /// 使い終わった時の`drop`が、参照を使うかもしれない
    Drop,
}

/// 見つかった誤り
pub(super) enum Problem<'t> {
    /// 参照`loan`を`holder`が持っている間に、`place`を使っている
    Conflict {
        place: Place,
        access: Access,
        token: &'t [Token],
        loan: LoanId,
        holder: LocalId,
        /// `holder`を次に使う場所。同じ式の中の場合や、ループの先頭の場合は`None`
        next_use: Option<NextUse<'t>>,
        /// `Drop`が使うのか
        is_drop: bool,
    },
    /// クロージャ`loan`が値を使っている間に呼び出した、別のクロージャ`other`が、同じ値を使う
    Reentry {
        loan: LoanId,
        /// 呼び出している間の、値の借用
        kind: RefKind,
        other: LoanId,
        token: &'t [Token],
    },
    /// クロージャ`loan`が使う値を、クロージャを作った後で移動している
    Moved {
        place: Place,
        loan: LoanId,
        token: &'t [Token],
        /// クロージャが入っている変数などの書き方
        name: Option<String>,
        /// `Drop`が使うのか
        is_drop: bool,
    },
    /// 別のスレッドで呼び出すクロージャが、`loan`を変える
    Shared { loan: LoanId, token: &'t [Token] },
    /// 別のスレッドのクロージャ`loan`が使うことがある`place`を変えている
    Changed {
        place: Place,
        access: Access,
        loan: LoanId,
        token: &'t [Token],
    },
    /// いつでも呼び出すことができるクロージャ`loan`が変える`place`を、別のスレッドで使う
    Kept {
        place: Place,
        loan: LoanId,
        token: &'t [Token],
    },
    /// 関数の結果が、関数が終わるとなくなる値を指している
    Return {
        loan: LoanId,
        is_ref: bool,
        token: &'t [Token],
    },
    /// 関数が終わった後も使えるクロージャか、`dyn Trait`の値が、引数の参照を使う
    Outside { is_dyn: bool, token: &'t [Token] },
    /// 引数の参照の先に、同じ引数の参照の先にある値の参照を入れている
    Itself { loan: LoanId, token: &'t [Token] },
    /// トレイトの関数の結果が、宣言からは分からない、引数`param`の参照の先を指している
    Undeclared { param: LocalId, token: &'t [Token] },
}

/// 関数の本体を調べた結果
pub(super) struct Solution<'t> {
    /// 書いた順番に並べたもの
    pub(super) problems: Vec<Problem<'t>>,
    /// クロージャの場合は、外側の変数の使い方
    pub(super) effects: Vec<Effect<LocalId>>,
    /// クロージャの場合は、参照の先にある場所への参照を返す仮引数
    pub(super) returned: BTreeSet<LocalId>,
}

/// 使い方が`access`の場所`place`と、同じ変数の中にある、参照の先の場所`borrowed`が、同じ値を含むか
fn overlaps(place: &Place, access: Access, borrowed: &Place) -> bool {
    let is_same = place.path.iter().zip(&borrowed.path).all(|(l, r)| l == r);
    // 参照を入れた変数に新しい値を入れたり、変数がなくなったりしても、参照の先の値は変わらない
    let is_shallow = matches!(access, Access::Write | Access::End);
    is_same && !(is_shallow && borrowed.outlives(place.path.len()))
}

impl Access {
    /// 種類が`kind`の参照がある間に、できない使い方か
    fn conflicts(self, kind: RefKind) -> bool {
        match self {
            Access::Read
            | Access::Borrow(RefKind::Shared)
            | Access::Reserve(_)
            | Access::Run(RefKind::Shared) => kind == RefKind::Mut,
            _ => true,
        }
    }
}

impl<'t> Problem<'t> {
    pub(super) fn token(&self) -> &'t [Token] {
        match self {
            Problem::Conflict { token, .. }
            | Problem::Reentry { token, .. }
            | Problem::Moved { token, .. }
            | Problem::Return { token, .. }
            | Problem::Outside { token, .. }
            | Problem::Shared { token, .. }
            | Problem::Changed { token, .. }
            | Problem::Kept { token, .. }
            | Problem::Undeclared { token, .. }
            | Problem::Itself { token, .. } => token,
        }
    }
}

impl Step<'_> {
    /// 使う前に、必ず新しい値を入れる変数
    fn defined(&self) -> Option<LocalId> {
        match self {
            Step::Assign { to, .. } | Step::End(to) => Some(*to),
            _ => None,
        }
    }

    /// 入っている値を使う変数
    fn used(&self) -> impl Iterator<Item = LocalId> {
        let (first, second, args) = match self {
            // 変数の全体に入れる場合は、元の値を使わない
            Step::Access {
                place,
                access: Access::Write,
                ..
            } if place.path.is_empty() => (None, None, &[][..]),
            Step::Access { place, .. } => (Some(place.local), None, &[][..]),
            Step::Write { from, place, .. } => (*from, Some(place.local), &[][..]),
            Step::Assign { from, .. } => (*from, None, &[][..]),
            Step::Flow { from: value, .. }
            | Step::Take { from: value, .. }
            | Step::Wrap { from: value, .. }
            | Step::Use(value)
            | Step::Share { value, .. }
            | Step::Run { value, .. }
            | Step::Return { value, .. }
            | Step::Leave { local: value, .. } => (Some(*value), None, &[][..]),
            Step::Call { args, .. } => (None, None, &args[..]),
            Step::Borrow { .. } | Step::End(_) => (None, None, &[][..]),
        };
        let args = args.iter().map(|arg| arg.value);
        first.into_iter().chain(second).chain(args)
    }

    fn uses(&self, local: LocalId) -> bool {
        self.used().any(|used| used == local)
    }
}

struct Solver<'b, 't> {
    body: &'b Body<'t>,
    transfer: Transfer<'b, 't>,
    /// クロージャの本体での、外側の変数の使い方
    effects: Effects,
    problems: Vec<Problem<'t>>,
    returned: BTreeSet<LocalId>,
    /// 別のスレッドで呼び出すことがあるクロージャを作った時に、誤りが見つかったもの。
    /// 呼び出した時の誤りは、同じ原因なので報告しない
    reported: BTreeSet<LoanId>,
}

/// 調べている場所
struct Position<'s> {
    block: BlockId,
    /// ブロックの中の、次の処理の番号
    next: usize,
    /// 実行する前の状態
    state: &'s State,
    /// 後で使う変数
    live: &'s Live,
}

pub(super) fn solve<'t>(body: &Body<'t>) -> Solution<'t> {
    let effects = Effects::new(body);
    // 参照もクロージャもなければ、誤りもない
    if body.loans.is_empty() {
        return Solution {
            problems: vec![],
            effects: effects.0,
            returned: BTreeSet::new(),
        };
    }
    let mut solver = Solver {
        body,
        transfer: Transfer::new(body),
        effects,
        problems: vec![],
        returned: BTreeSet::new(),
        reported: BTreeSet::new(),
    };
    let live = solver.live_in();
    let mut states = solver.states(&live, BTreeSet::new());
    // クロージャは何度も呼び出せるので、前に呼び出した時に、別のスレッドで使い始めた外側の変数もある。
    // 例外が発生して途中で終わることもあるので、最後まで実行した場合に限らない
    let shared = states.iter().flatten().flat_map(|state| &state.shared);
    let shared = shared.filter(|id| solver.is_captured(body.loans[**id].place.local));
    let shared = shared.copied().collect::<BTreeSet<_>>();
    if !shared.is_empty() {
        states = solver.states(&live, shared);
    }
    for (block, state) in states.into_iter().enumerate() {
        if let Some(state) = state {
            solver.check(block, state, &live);
        }
    }
    let mut problems = solver.problems;
    problems.sort_by_key(|problem| {
        // 同じ式の誤りは1つだけ報告するので、計算した後の誤りを優先する
        let access = match problem {
            Problem::Conflict { access, .. } => Some(access),
            _ => None,
        };
        let is_reserved = matches!(access, Some(Access::Reserve(_)));
        let token = problem.token().first();
        token.map(|token| (token.line, token.cur.start, is_reserved))
    });
    Solution {
        problems,
        effects: solver.effects.0,
        returned: solver.returned,
    }
}

impl<'t> Solver<'_, 't> {
    /// `step`の前で使う可能性がある変数を求める。`live`は、`step`の後で使う可能性がある変数
    fn step_back(&self, step: &Step, live: &mut Live) {
        if let Some(local) = step.defined() {
            live.remove(&local);
        }
        live.extend(step.used());
    }

    fn live_out(&self, block: BlockId, live_in: &[Live]) -> Live {
        let next = self.body.blocks[block].next.iter();
        next.flat_map(|next| &live_in[*next]).copied().collect()
    }

    /// それぞれのブロックの先頭で、後で使う可能性がある変数
    fn live_in(&self) -> Vec<Live> {
        let blocks = &self.body.blocks;
        let mut previous = vec![vec![]; blocks.len()];
        for (block, content) in blocks.iter().enumerate() {
            for next in &content.next {
                previous[*next].push(block);
            }
        }
        let mut live_in = vec![Live::new(); blocks.len()];
        let mut pending = (0..blocks.len()).collect::<BTreeSet<_>>();
        while let Some(block) = pending.pop_last() {
            let mut live = self.live_out(block, &live_in);
            for step in blocks[block].steps.iter().rev() {
                self.step_back(step, &mut live);
            }
            if live != live_in[block] {
                live_in[block] = live;
                pending.extend(&previous[block]);
            }
        }
        live_in
    }

    /// それぞれのブロックの先頭の状態。到達しない場合は`None`。
    /// `shared`は、最初から別のスレッドが使うことがある場所
    fn states(&self, live_in: &[Live], shared: BTreeSet<LoanId>) -> Vec<Option<State>> {
        let mut states = vec![None; self.body.blocks.len()];
        states[0] = Some(self.transfer.begin(shared));
        let mut pending = BTreeSet::from([0]);
        while let Some(block) = pending.pop_first() {
            let Some(mut state) = states[block].clone() else {
                continue;
            };
            for step in &self.body.blocks[block].steps {
                self.transfer.apply(step, &mut state);
            }
            for next in &self.body.blocks[block].next {
                let is_new = states[*next].is_none();
                let is_kept = |local: LocalId| {
                    live_in[*next].contains(&local) || self.transfer.is_captured(local)
                };
                let target = states[*next].get_or_insert_default();
                if target.join(&state, is_kept) || is_new {
                    pending.insert(*next);
                }
            }
        }
        states
    }

    /// ブロックの中の誤りを探す。`state`は、ブロックの先頭の状態
    fn check(&mut self, block: BlockId, mut state: State, live_in: &[Live]) {
        let steps = &self.body.blocks[block].steps;
        // `step`の後で使う変数は、後ろから順番に決まる。`changes`は、`step`の前に戻る時に変えたもの
        let mut live = self.live_out(block, live_in);
        let mut changes = Vec::with_capacity(steps.len());
        for step in steps.iter().rev() {
            let removed = step.defined().filter(|local| live.remove(local));
            let added = step.used().filter(|local| live.insert(*local));
            changes.push((removed, added.collect::<Vec<_>>()));
        }
        for (index, step) in steps.iter().enumerate() {
            if let Some((removed, added)) = changes.pop() {
                for local in added {
                    live.remove(&local);
                }
                live.extend(removed);
            }
            let position = Position {
                block,
                next: index + 1,
                state: &state,
                live: &live,
            };
            self.check_step(step, &position);
            self.transfer.apply(step, &mut state);
        }
    }

    fn check_step(&mut self, step: &Step<'t>, position: &Position) {
        match step {
            Step::Access {
                place,
                access,
                token,
            } => {
                let found = self.conflict(place, *access, token, None, position);
                if found.is_some() {
                    self.problems.extend(found);
                } else if let Some(found) = self.changed(place, *access, token, position) {
                    self.report(found, place);
                }
            }
            Step::Share { value, token } => self.check_share(*value, token, position),
            Step::End(local) if self.body.is_owned(*local) => {
                let place = Place::new(*local);
                let found = self.conflict(&place, Access::End, &[], None, position);
                self.problems.extend(found);
            }
            Step::Run {
                value,
                token,
                name,
                call,
                is_drop,
                is_kept,
            } => {
                self.check_run(*value, token, name, (call, *is_drop), position);
                self.check_threads(*value, call, *is_kept, position);
            }
            Step::Call { args, token, .. } => {
                let values = args.iter().map(|arg| arg.value).collect::<Vec<_>>();
                self.check_reentry(&values, token, position);
            }
            Step::Return {
                value,
                content,
                token,
            } => {
                self.check_return(*value, content, token, position);
                self.check_threads(*value, token, false, position);
            }
            Step::Leave {
                local,
                content,
                token,
            } => {
                self.check_leave(*local, content, token, position);
                self.check_threads(*local, token, false, position);
            }
            _ => (),
        }
    }

    /// `value`が持つクロージャの呼び出し。`call`は、呼び出す式と、`Drop`が呼び出すかどうか
    fn check_run(
        &mut self,
        value: LocalId,
        token: &'t [Token],
        name: &Option<String>,
        call: (&'t [Token], bool),
        position: &Position,
    ) {
        let (call, is_drop) = call;
        let state = position.state;
        let mut is_unknown = false;
        // 多くのクロージャが、同じ変数を使うことがある
        let mut checked = BTreeSet::new();
        for id in state.closures(value) {
            if let Some(place) = state.moved(id) {
                self.problems.push(Problem::Moved {
                    place: place.clone(),
                    loan: id,
                    token,
                    name: name.clone(),
                    is_drop,
                });
                return;
            }
            is_unknown |= self.is_unknown(id);
            if self.reported.contains(&id) {
                continue;
            }
            let loan = &self.body.loans[id];
            if !checked.insert((&loan.place, loan.kind)) {
                continue;
            }
            let access = Access::Run(loan.kind);
            if let Some(mut found) = self.conflict(&loan.place, access, call, Some(value), position)
            {
                if let Problem::Conflict { is_drop: by, .. } = &mut found {
                    *by = is_drop;
                }
                self.problems.push(found);
                return;
            }
        }
        if is_drop {
            self.check_reentry(&[value], call, position);
        }
        // どのクロージャなのかは分からないので、参照を使っている間に呼び出すことを、作った場所に伝える
        if is_unknown && !self.effects.0.is_empty() {
            for holder in position.live {
                for (id, _) in state.loans(*holder).filter(|(_, hold)| hold.is_reference()) {
                    let loan = &self.body.loans[id];
                    self.effects.update(&loan.place, |flow| {
                        flow.during = flow.during.max(Some(loan.kind));
                    });
                }
            }
        }
    }

    /// 別のスレッドで呼び出すことがあるクロージャ`value`を作った時に、使う変数を調べる
    fn check_share(&mut self, value: LocalId, token: &'t [Token], position: &Position) {
        let state = position.state;
        // 使っている別のクロージャの誤りは、そのクロージャを作った場所で報告している
        let is_reported = |id: LoanId| {
            let place = &self.body.loans[id].place;
            (state.closures(value))
                .flat_map(|used| state.closures(self.body.loans[used].place.local))
                .any(|used| self.reported.contains(&used) && self.body.loans[used].place == *place)
        };
        let reported = state.closures(value).filter(|id| is_reported(*id));
        let reported = reported.collect::<BTreeSet<_>>();
        for id in state.closures(value) {
            let loan = &self.body.loans[id];
            // 外側から受け取ったクロージャは、`fn() + Send`型なので、作った場所で調べている
            if self.is_unknown(id) {
                continue;
            }
            if loan.kind == RefKind::Mut {
                if !reported.contains(&id) && !loan.flow.as_ref().is_some_and(|flow| flow.is_wrong)
                {
                    self.report(Problem::Shared { loan: id, token }, &loan.place);
                }
                self.reported.insert(id);
                continue;
            }
            let access = Access::Run(loan.kind);
            let found = self.conflict(&loan.place, access, token, Some(value), position);
            let found = found.or_else(|| self.kept(&loan.place, &state.kept, token));
            if let Some(found) = found {
                self.reported.insert(id);
                self.report(found, &loan.place);
            }
            (self.effects).update(&loan.place, |flow| flow.is_shared = true);
        }
    }

    /// `value`が持つクロージャが変える変数を、別のスレッドが使わないかを調べる。
    /// `is_kept`は、この後も呼び出すことがあるかどうか
    fn check_threads(
        &mut self,
        value: LocalId,
        token: &'t [Token],
        is_kept: bool,
        position: &Position,
    ) {
        let state = position.state;
        let is_wrong = |id: &LoanId| {
            let flow = &self.body.loans[*id].flow;
            flow.as_ref().is_some_and(|flow| flow.is_wrong) || self.reported.contains(id)
        };
        let closures = state.closures(value).filter(|id| !is_wrong(id));
        let closures = closures.collect::<Vec<_>>();
        let is_changed = |id: &&LoanId| self.body.loans[**id].kind == RefKind::Mut;
        let changed = closures.iter().filter(is_changed);
        let changed = changed.copied().collect::<BTreeSet<_>>();
        for id in closures {
            let loan = &self.body.loans[id];
            let Some(flow) = &loan.flow else { continue };
            let mut found = None;
            if changed.contains(&id) {
                found = self.changed(&loan.place, Access::Run(loan.kind), token, position);
            }
            if flow.is_shared {
                found = found
                    .or_else(|| self.kept(&loan.place, &state.kept, token))
                    .or_else(|| self.kept(&loan.place, &changed, token));
            }
            if let Some(found) = found {
                self.report(found, &loan.place);
                return;
            }
            let (is_shared, is_kept) = (flow.is_shared, flow.is_kept || is_kept);
            self.effects.update(&loan.place, |other| {
                other.is_shared |= is_shared;
                other.is_kept |= is_kept;
            });
        }
    }

    /// スレッドの間での、`place`の使い方の誤りを報告する。
    /// 外側の変数の場合は、このクロージャを呼び出す場所で、同じ原因の誤りを報告しないようにする
    fn report(&mut self, problem: Problem<'t>, place: &Place) {
        self.problems.push(problem);
        self.effects.update(place, |flow| flow.is_wrong = true);
    }

    /// `place`を`access`のように使うと、別のスレッドが使うことがある値が変わる場合は、その誤りを返す
    fn changed(
        &self,
        place: &Place,
        access: Access,
        token: &'t [Token],
        position: &Position,
    ) -> Option<Problem<'t>> {
        // .NETのオブジェクトの中は、`Send`の型なら、複数のスレッドから使うことができる
        if !access.conflicts(RefKind::Shared)
            || access == Access::End
            || place.path.contains(&Segment::Object)
        {
            return None;
        }
        let loan = self.find_overlap(place, access, &position.state.shared)?;
        Some(Problem::Changed {
            place: place.clone(),
            access,
            loan,
            token,
        })
    }

    /// 別のスレッドで使う`place`を、`kept`のクロージャのいずれかが変える場合は、その誤りを返す
    fn kept(
        &self,
        place: &Place,
        kept: &BTreeSet<LoanId>,
        token: &'t [Token],
    ) -> Option<Problem<'t>> {
        let loan = self.find_overlap(place, Access::Read, kept)?;
        Some(Problem::Kept {
            place: place.clone(),
            loan,
            token,
        })
    }

    /// `loans`のうち、`place`と同じ値を含む場所を使うもの
    fn find_overlap(
        &self,
        place: &Place,
        access: Access,
        loans: &BTreeSet<LoanId>,
    ) -> Option<LoanId> {
        let mut loans = loans.iter().copied();
        loans.find(|id| {
            let used = &self.body.loans[*id].place;
            used.local == place.local && overlaps(place, access, used)
        })
    }

    /// 最初から変数に入っていて、何をするのかが分からないクロージャか
    fn is_unknown(&self, loan: LoanId) -> bool {
        let local = self.body.loans[loan].place.local;
        matches!(self.body.locals[local], Local::Outside { .. })
    }

    /// 同じ呼び出しで使う`values`が持つクロージャの1つが、値を使っている間に、同じ値を使う別のクロージャを
    /// 呼び出すことがないかを調べる
    fn check_reentry(&mut self, values: &[LocalId], token: &'t [Token], position: &Position) {
        let closures = values.iter();
        let closures = closures.flat_map(|value| position.state.closures(*value));
        let closures = closures.collect::<BTreeSet<_>>();
        let is_unknown = closures.iter().any(|id| self.is_unknown(*id));
        for id in &closures {
            let loan = &self.body.loans[*id];
            let Some(kind) = loan.flow.as_ref().and_then(|flow| flow.during) else {
                continue;
            };
            if is_unknown {
                self.effects.update(&loan.place, |flow| {
                    flow.during = flow.during.max(Some(kind));
                });
            }
            let mut others = self.transfer.closures[loan.place.local].iter();
            let other = others.find(|other_id| {
                let other = &self.body.loans[**other_id];
                closures.contains(other_id)
                    && (kind == RefKind::Mut || other.kind == RefKind::Mut)
                    && overlaps(&loan.place, Access::Read, &other.place)
                    && (!std::ptr::eq(loan.token, other.token)
                        || self.is_recursive(*id, position.state))
            });
            if let Some(other) = other {
                self.problems.push(Problem::Reentry {
                    loan: *id,
                    kind,
                    other: *other,
                    token,
                });
                return;
            }
        }
    }

    /// クロージャ`loan`が、自分自身が入っている変数を使うか
    fn is_recursive(&self, loan: LoanId, state: &State) -> bool {
        let token = self.body.loans[loan].token;
        let mut variables = self
            .body
            .loans
            .iter()
            .filter(|other| other.flow.is_some() && std::ptr::eq(other.token, token));
        variables.any(|other| {
            let mut closures = state.closures(other.place.local);
            closures.any(|closure| closure == loan)
        })
    }

    /// 関数の結果`value`の型は`content`
    fn check_return(
        &mut self,
        value: LocalId,
        content: &Content,
        token: &'t [Token],
        position: &Position,
    ) {
        let state = position.state;
        for (id, hold) in state.loans(value) {
            let place = &self.body.loans[id].place;
            if hold == Hold::Closure {
                if let Some(moved) = state.moved(id) {
                    self.problems.push(Problem::Moved {
                        place: moved.clone(),
                        loan: id,
                        token,
                        name: None,
                        is_drop: false,
                    });
                    return;
                }
            } else if self.body.is_owned(place.local) && !place.outlives(0) {
                self.problems.push(Problem::Return {
                    loan: id,
                    is_ref: !content.refs.is_empty(),
                    token,
                });
                return;
            } else if self.is_captured_outside(id, hold, content) {
                let is_dyn = hold != Hold::Captured || content.has_dyn;
                self.problems.push(Problem::Outside { is_dyn, token });
                return;
            }
            match self.body.locals[place.local] {
                Local::Outside {
                    of: param,
                    kind: OutsideKind::Undeclared,
                } => {
                    self.problems.push(Problem::Undeclared { param, token });
                    return;
                }
                Local::Outside {
                    of,
                    kind: OutsideKind::Target,
                } => _ = self.returned.insert(of),
                _ => (),
            }
            self.give(id, hold);
        }
    }

    /// `content`型の値が持つ`loan`が、引数の参照を使うクロージャか、参照が入った`dyn Trait`の値か。
    /// 呼び出す側では、結果のクロージャなどが引数を使うことが分からない
    fn is_captured_outside(&self, loan: LoanId, hold: Hold, content: &Content) -> bool {
        let local = self.body.loans[loan].place.local;
        matches!(
            self.body.locals[local],
            Local::Outside {
                kind: OutsideKind::Target | OutsideKind::InnerTarget,
                ..
            }
        ) && (hold == Hold::Captured || content.has_dyn && hold != Hold::Closure)
            && !content.has_reference()
    }

    /// 外側の変数の参照`id`を、クロージャの結果か、`&mut`の引数の先に入れる
    fn give(&mut self, id: LoanId, hold: Hold) {
        let loan = &self.body.loans[id];
        if hold == Hold::Closure {
            if let Some(flow) = &loan.flow {
                let flow = self.escape(flow);
                self.effects.update(&loan.place, |other| other.merge(&flow));
            }
            return;
        }
        match self.body.locals[loan.place.local] {
            Local::Outside { of, .. } => {
                self.effects
                    .update(&Place::new(of), |flow| flow.shares = true);
            }
            _ => self.effects.update(&loan.place, |flow| flow.gives = true),
        }
    }

    /// 内側のクロージャの`flow`のうち、本体が終わった後も残る変数に関係するもの
    fn escape(&self, flow: &Flow<LocalId>) -> Flow<LocalId> {
        let is_captured = |local: &LocalId| self.is_captured(*local);
        let mut flow = flow.clone();
        // 本体の変数に入れたものは、クロージャを呼び出すと、受け取ることができるかもしれない
        flow.gives |= flow.stores.iter().any(|(to, _)| !is_captured(to));
        flow.shares |= !flow.copies.iter().all(is_captured);
        flow.stores.retain(|(to, _)| is_captured(to));
        flow.copies.retain(is_captured);
        flow
    }

    /// クロージャの外側の変数か
    fn is_captured(&self, local: LocalId) -> bool {
        matches!(self.body.locals[local], Local::Captured(_))
    }

    /// 関数が終わった後も使える`local`に入れたもの。`content`は、そこにある値の型
    fn check_leave(
        &mut self,
        local: LocalId,
        content: &Content,
        token: &'t [Token],
        position: &Position,
    ) {
        let state = position.state;
        for (id, hold) in state.loans(local) {
            let loan = &self.body.loans[id];
            let place = &loan.place;
            if let Some(moved) = state.moved(id).filter(|_| hold == Hold::Closure) {
                self.problems.push(Problem::Moved {
                    place: moved.clone(),
                    loan: id,
                    token: loan.token,
                    name: None,
                    is_drop: false,
                });
                continue;
            }
            // `&mut T`の引数は、最初から、引数の参照の先を指している
            let is_param = matches!(hold, Hold::Reference(_));
            if !is_param && self.is_captured_outside(id, hold, content) {
                let is_dyn = hold != Hold::Captured || content.has_dyn;
                self.problems.push(Problem::Outside { is_dyn, token });
                continue;
            }
            if !self.is_captured(local) {
                // 全体の参照を入れる場合は、入れる時に、参照がある間の変更として報告している
                if place.local == local && place.path.len() > 1 {
                    self.problems.push(Problem::Itself {
                        loan: id,
                        token: loan.token,
                    });
                }
                self.give(id, hold);
                continue;
            }
            match self.body.locals[place.local] {
                Local::Outside { of, .. } if of == local => (),
                Local::Outside { of, .. } if self.is_captured(of) => {
                    self.effects
                        .update(&Place::new(of), |flow| flow.copy(local));
                }
                Local::Outside { .. } => {
                    self.effects
                        .update(&Place::new(local), |flow| flow.accepts = true);
                }
                _ => {
                    let inner = loan.flow.as_ref().filter(|_| hold == Hold::Closure);
                    let inner = inner.map(|flow| self.escape(flow)).unwrap_or_default();
                    self.effects.update(place, |flow| {
                        flow.merge(&inner);
                        flow.store((local, hold));
                    });
                }
            }
        }
    }

    /// `place`を使うと、後で使う変数か、`user`が持つ参照の先の値が変わる場合は、その誤りを返す
    fn conflict(
        &self,
        place: &Place,
        access: Access,
        token: &'t [Token],
        user: Option<LocalId>,
        position: &Position,
    ) -> Option<Problem<'t>> {
        let conflicting = self.transfer.references[place.local].iter().filter(|loan| {
            let loan = &self.body.loans[**loan];
            access.conflicts(loan.kind) && overlaps(place, access, &loan.place)
        });
        let conflicting = conflicting.collect::<Vec<_>>();
        if conflicting.is_empty() {
            return None;
        }
        let holders = position.live.iter().chain(&user);
        let found = holders.filter_map(|holder| {
            let mut loans = conflicting.iter();
            let loan = loans.find(|loan| position.state.refers(*holder, ***loan))?;
            Some((*holder, **loan))
        });
        // 説明しやすいものを選ぶ
        let (holder, loan) = found.min_by_key(|(holder, _)| match self.body.locals[*holder] {
            Local::Iterated | Local::Matched => 0,
            Local::Variable(_) | Local::Captured(_) => 1,
            Local::Temporary { .. } | Local::Constant(_) | Local::Value | Local::Outside { .. } => {
                2
            }
        })?;
        let next = (position.block, position.next);
        if access == Access::End
            && let Some(is_ref) = self.is_returned(holder, next)
        {
            let token = self.body.loans[loan].token;
            return Some(Problem::Return {
                loan,
                is_ref,
                token,
            });
        }
        Some(Problem::Conflict {
            place: place.clone(),
            access,
            token: if access == Access::End {
                self.body.loans[loan].token
            } else {
                token
            },
            loan,
            holder,
            next_use: self.next_use(holder, next),
            is_drop: false,
        })
    }

    /// `next`の後で、`local`が持つ参照を、他のことに使わずに関数の結果にするか。
    /// 結果にする場合は、結果が参照かどうかを返す
    fn is_returned(&self, local: LocalId, next: (BlockId, usize)) -> Option<bool> {
        let mut holders = BTreeSet::from([local]);
        let mut visited = BTreeSet::new();
        let (mut block, mut begin) = next;
        loop {
            for step in self.body.blocks[block].steps.iter().skip(begin) {
                match step {
                    Step::Return { value, content, .. } if holders.contains(value) => {
                        return Some(!content.refs.is_empty());
                    }
                    Step::Flow { from, to } | Step::Wrap { from, to } if holders.contains(from) => {
                        holders.insert(*to);
                    }
                    _ if holders.iter().any(|holder| step.uses(*holder)) => return None,
                    _ => (),
                }
            }
            // 値を結果にするまでの間には、分岐がない
            let [next] = self.body.blocks[block].next[..] else {
                return None;
            };
            if !visited.insert(next) {
                return None;
            }
            (block, begin) = (next, 0);
        }
    }

    /// `next`の後で、`local`を最初に使う場所
    fn next_use(&self, local: LocalId, next: (BlockId, usize)) -> Option<NextUse<'t>> {
        let mut pending = vec![next];
        let mut visited = BTreeSet::new();
        while let Some((block, begin)) = pending.pop() {
            let block = &self.body.blocks[block];
            let mut is_defined = false;
            for step in block.steps.iter().skip(begin) {
                match step {
                    Step::Access { token, .. } if step.uses(local) => {
                        return Some(NextUse::At(token));
                    }
                    Step::Run { is_drop: true, .. } if step.uses(local) => {
                        return Some(NextUse::Drop);
                    }
                    Step::Borrow { loan, .. } => {
                        // クロージャを作る場所
                        let loan = &self.body.loans[*loan];
                        if loan.flow.is_some() && loan.place.local == local {
                            return Some(NextUse::At(loan.token));
                        }
                    }
                    _ if step.defined() == Some(local) => {
                        is_defined = true;
                        break;
                    }
                    _ => (),
                }
            }
            if !is_defined {
                let next = block.next.iter().filter(|next| visited.insert(**next));
                pending.extend(next.map(|next| (*next, 0)));
            }
        }
        None
    }
}
