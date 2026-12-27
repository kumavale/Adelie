//! 参照を使っている間の、値の変更を探す

use crate::analysis::borrow::{Access, BlockId, Body, Loan, LoanId, Local, LocalId, Place, Step};
use crate::program::types::RefKind;
use crate::syntax::token::Token;
use std::collections::{BTreeMap, BTreeSet};
use std::rc::Rc;

/// 参照と、それがクロージャの使う変数を表すだけかどうか
type Held = (LoanId, bool);
/// 同じものを持つ変数が多くても遅くならないように、変わらない間は共有する
type Loans = Rc<BTreeSet<Held>>;
/// それぞれの変数に入っている可能性がある参照。参照を持たない変数は含まない
type State = BTreeMap<LocalId, Loans>;
/// 後で使う変数
type Live = BTreeSet<LocalId>;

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
        next_use: Option<&'t [Token]>,
    },
    /// 関数の結果が、関数が終わるとなくなる値を指している
    Return {
        loan: LoanId,
        is_ref: bool,
        token: &'t [Token],
    },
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
            Access::Read | Access::Borrow(RefKind::Shared) | Access::Run(RefKind::Shared) => {
                kind == RefKind::Mut
            }
            _ => true,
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
    fn used(&self) -> [Option<LocalId>; 2] {
        match self {
            // 変数の全体に入れる場合は、元の値を使わない
            Step::Access {
                place,
                access: Access::Write,
                ..
            } if place.path.is_empty() => [None; 2],
            Step::Access { place, .. } => [Some(place.local), None],
            Step::Store { from, to } => [Some(*from), Some(*to)],
            Step::Assign { from, .. } => [*from, None],
            Step::Flow { from: value, .. }
            | Step::Yield { from: value, .. }
            | Step::Use(value)
            | Step::Run { value, .. }
            | Step::Return { value, .. } => [Some(*value), None],
            Step::Borrow { .. } | Step::End(_) => [None; 2],
        }
    }

    fn uses(&self, local: LocalId) -> bool {
        self.used().contains(&Some(local))
    }
}

struct Solver<'b, 't> {
    body: &'b Body<'t>,
    /// それぞれの変数かその一部への参照
    loans: Vec<Vec<LoanId>>,
}

/// `target`に`loans`を加える。変わった場合は`true`
fn extend(target: &mut Loans, loans: &Loans) -> bool {
    if Rc::ptr_eq(target, loans) || loans.is_subset(target) {
        return false;
    }
    if target.is_subset(loans) {
        *target = Rc::clone(loans);
    } else {
        Rc::make_mut(target).extend(loans.iter());
    }
    true
}

/// 誤りを、書いた順番に返す
pub(super) fn solve<'t>(body: &Body<'t>) -> Vec<Problem<'t>> {
    // 参照がなければ、誤りもない
    if body.loans.iter().all(|loan| loan.is_closure) {
        return vec![];
    }
    let mut loans = vec![vec![]; body.locals.len()];
    for (id, loan) in body.loans.iter().enumerate() {
        loans[loan.place.local].push(id);
    }
    let solver = Solver { body, loans };
    let live = solver.live_in();
    let states = solver.states(&live);
    let mut problems = vec![];
    for (block, state) in states.into_iter().enumerate() {
        if let Some(state) = state {
            solver.check(block, state, &live, &mut problems);
        }
    }
    problems.sort_by_key(|problem| {
        let (Problem::Conflict { token, .. } | Problem::Return { token, .. }) = problem;
        token.first().map(|token| (token.line, token.cur.start))
    });
    problems
}

impl<'t> Solver<'_, 't> {
    /// `step`の前で使う可能性がある変数を求める。`live`は、`step`の後で使う可能性がある変数
    fn step_back(&self, step: &Step, live: &mut Live) {
        if let Some(local) = step.defined() {
            live.remove(&local);
        }
        live.extend(step.used().into_iter().flatten());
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

    /// それぞれのブロックの先頭で、変数に入っている可能性がある参照。到達しない場合は`None`
    fn states(&self, live_in: &[Live]) -> Vec<Option<State>> {
        let mut states = vec![None; self.body.blocks.len()];
        states[0] = Some(State::new());
        let mut pending = BTreeSet::from([0]);
        while let Some(block) = pending.pop_first() {
            let Some(mut state) = states[block].clone() else {
                continue;
            };
            for step in &self.body.blocks[block].steps {
                self.apply(step, &mut state);
            }
            for next in &self.body.blocks[block].next {
                let mut is_changed = states[*next].is_none();
                let target = states[*next].get_or_insert_default();
                // 後で使わない変数の参照は、残っていても誤りにならない
                for (local, loans) in &state {
                    if live_in[*next].contains(local) {
                        is_changed |= extend(target.entry(*local).or_default(), loans);
                    }
                }
                if is_changed {
                    pending.insert(*next);
                }
            }
        }
        states
    }

    /// `step`の後の状態にする
    fn apply(&self, step: &Step, state: &mut State) {
        let held = |state: &State, local: &LocalId| state.get(local).cloned().unwrap_or_default();
        let add = |state: &mut State, local: LocalId, loans: &Loans| {
            if !loans.is_empty() {
                extend(state.entry(local).or_default(), loans);
            }
        };
        match step {
            Step::Borrow { loan, dest } => {
                let Loan { place, depth, .. } = &self.body.loans[*loan];
                let mut loans = held(state, &place.local);
                if loans
                    .iter()
                    .any(|(loan, _)| self.body.loans[*loan].depth > *depth)
                {
                    Rc::make_mut(&mut loans)
                        .retain(|(loan, _)| self.body.loans[*loan].depth <= *depth);
                }
                // `&T`の先にある値は、変数に別の値を入れても変わらない
                if !place.is_shared() {
                    let held = (*loan, self.body.loans[*loan].is_closure);
                    Rc::make_mut(&mut loans).insert(held);
                }
                add(state, *dest, &loans);
            }
            Step::Flow { from, to } => {
                let loans = held(state, from);
                add(state, *to, &loans);
            }
            Step::Yield { from, to, depth } => {
                let loans = held(state, from);
                let loans = loans.iter().map(|(loan, _)| *loan);
                let loans = loans.filter(|loan| self.body.loans[*loan].depth < *depth);
                let loans = loans.map(|loan| (loan, false)).collect();
                add(state, *to, &Rc::new(loans));
            }
            Step::Store { from, to } => {
                let loans = held(state, from);
                let targets = held(state, to);
                let targets = targets
                    .iter()
                    .map(|(loan, _)| &self.body.loans[*loan])
                    .filter(|loan| loan.is_holder)
                    .map(|loan| loan.place.local)
                    .chain([*to])
                    .collect::<BTreeSet<_>>();
                for target in targets {
                    add(state, target, &loans);
                }
            }
            Step::Assign { from, to } => {
                let loans = from.map(|from| held(state, &from)).unwrap_or_default();
                state.remove(to);
                add(state, *to, &loans);
                self.forget(*to, state);
            }
            Step::End(local) => {
                state.remove(local);
                self.forget(*local, state);
            }
            Step::Access { .. } | Step::Use(_) | Step::Run { .. } | Step::Return { .. } => (),
        }
    }

    /// `local`に別の値が入ったので、元の値への参照を忘れる
    fn forget(&self, local: LocalId, state: &mut State) {
        let forgotten = &self.loans[local];
        if forgotten.is_empty() {
            return;
        }
        state.retain(|_, held| {
            let is_held =
                |loan: &LoanId| held.contains(&(*loan, false)) || held.contains(&(*loan, true));
            if forgotten.iter().any(is_held) {
                Rc::make_mut(held).retain(|(loan, _)| self.body.loans[*loan].place.local != local);
            }
            !held.is_empty()
        });
    }

    /// ブロックの中の誤りを探す。`state`は、ブロックの先頭の状態
    fn check(
        &self,
        block: BlockId,
        mut state: State,
        live_in: &[Live],
        problems: &mut Vec<Problem<'t>>,
    ) {
        let steps = &self.body.blocks[block].steps;
        // `step`の後で使う変数は、後ろから順番に決まる。`changes`は、`step`の前に戻る時に変えたもの
        let mut live = self.live_out(block, live_in);
        let mut changes = Vec::with_capacity(steps.len());
        for step in steps.iter().rev() {
            let removed = step.defined().filter(|local| live.remove(local));
            let used = step.used();
            let added = used
                .into_iter()
                .flatten()
                .filter(|local| live.insert(*local));
            changes.push((removed, added.collect::<Vec<_>>()));
        }
        for (index, step) in steps.iter().enumerate() {
            if let Some((removed, added)) = changes.pop() {
                for local in added {
                    live.remove(&local);
                }
                live.extend(removed);
            }
            let position = (block, index + 1);
            match step {
                Step::Access {
                    place,
                    access,
                    token,
                } => problems.extend(self.conflict(place, *access, token, &state, &live, position)),
                Step::End(local) if self.body.is_owned(*local) => {
                    let place = Place::new(*local);
                    problems.extend(self.conflict(
                        &place,
                        Access::End,
                        &[],
                        &state,
                        &live,
                        position,
                    ));
                }
                Step::Run { value, token } => {
                    let held = state.get(value).into_iter().flat_map(|held| held.iter());
                    problems.extend(held.filter(|(_, is_closure)| *is_closure).find_map(
                        |(loan, _)| {
                            let loan = &self.body.loans[*loan];
                            self.conflict(
                                &loan.place,
                                Access::Run(loan.kind),
                                token,
                                &state,
                                &live,
                                position,
                            )
                        },
                    ));
                }
                Step::Return {
                    value,
                    is_ref,
                    token,
                } => {
                    let held = state.get(value).into_iter().flat_map(|held| held.iter());
                    let found = held
                        .filter(|(_, is_closure)| !is_closure)
                        .find(|(loan, _)| {
                            let place = &self.body.loans[*loan].place;
                            self.body.is_owned(place.local) && !place.outlives(0)
                        });
                    problems.extend(found.map(|(loan, _)| Problem::Return {
                        loan: *loan,
                        is_ref: *is_ref,
                        token,
                    }));
                }
                _ => (),
            }
            self.apply(step, &mut state);
        }
    }

    /// `place`を使うと、後で使う変数`live`が持つ参照の先の値が変わる場合は、その誤りを返す
    fn conflict(
        &self,
        place: &Place,
        access: Access,
        token: &'t [Token],
        state: &State,
        live: &Live,
        position: (BlockId, usize),
    ) -> Option<Problem<'t>> {
        let conflicting = self.loans[place.local].iter().filter(|loan| {
            let loan = &self.body.loans[**loan];
            access.conflicts(loan.kind) && overlaps(place, access, &loan.place)
        });
        let conflicting = conflicting.collect::<Vec<_>>();
        if conflicting.is_empty() {
            return None;
        }
        let found = live.iter().filter_map(|holder| {
            let held = state.get(holder)?;
            let mut loans = conflicting.iter();
            let loan = loans.find(|loan| held.contains(&(***loan, false)))?;
            Some((*holder, **loan))
        });
        // 説明しやすいものを選ぶ
        let (holder, loan) = found.min_by_key(|(holder, _)| match self.body.locals[*holder] {
            Local::Iterated => 0,
            Local::Variable(_) | Local::Captured(_) => 1,
            Local::Temporary | Local::Value => 2,
        })?;
        if access == Access::End
            && let Some(is_ref) = self.is_returned(holder, position)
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
            next_use: self.next_use(holder, position),
        })
    }

    /// `position`の後で、`local`が持つ参照を、他のことに使わずに関数の結果にするか。
    /// 結果にする場合は、結果が参照かどうかを返す
    fn is_returned(&self, local: LocalId, position: (BlockId, usize)) -> Option<bool> {
        let mut holders = BTreeSet::from([local]);
        let mut visited = BTreeSet::new();
        let (mut block, mut begin) = position;
        loop {
            for step in self.body.blocks[block].steps.iter().skip(begin) {
                match step {
                    Step::Return { value, is_ref, .. } if holders.contains(value) => {
                        return Some(*is_ref);
                    }
                    Step::Flow { from, to } if holders.contains(from) => {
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

    /// `position`の後で、`local`を最初に使う場所
    fn next_use(&self, local: LocalId, position: (BlockId, usize)) -> Option<&'t [Token]> {
        let mut pending = vec![position];
        let mut visited = BTreeSet::new();
        while let Some((block, begin)) = pending.pop() {
            let block = &self.body.blocks[block];
            let mut is_defined = false;
            for step in block.steps.iter().skip(begin) {
                if let Step::Access { token, .. } = step
                    && step.uses(local)
                {
                    return Some(token);
                }
                if step.defined() == Some(local) {
                    is_defined = true;
                    break;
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
