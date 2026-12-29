//! 変数に入っている可能性がある参照と、その移り変わり

use crate::analysis::borrow::alias::Aliases;
use crate::analysis::borrow::content::Content;
use crate::analysis::borrow::effect::Flow;
use crate::analysis::borrow::reach::Given;
use crate::analysis::borrow::{
    Access, Argument, Body, Hold, Loan, LoanId, Local, LocalId, Place, Segment, Step,
};
use crate::program::types::RefKind;
use std::collections::{BTreeMap, BTreeSet};
use std::rc::Rc;

/// 参照と、その持ち方
pub(super) type Held = (LoanId, Hold);
/// 同じものを持つ変数が多くても遅くならないように、変わらない間は共有する
pub(super) type Loans = Rc<BTreeSet<Held>>;

/// ある場所での、変数の状態
#[derive(Clone, Default)]
pub(super) struct State {
    /// それぞれの変数に入っている可能性がある参照。参照を持たない変数は含まない
    held: BTreeMap<LocalId, Loans>,
    /// クロージャを作った後に移動した、クロージャが使う場所
    moved: BTreeSet<(LoanId, Place)>,
    /// 別のスレッドで呼び出すことがあるクロージャが使う場所
    pub(super) shared: BTreeSet<LoanId>,
    /// 関数に渡した後も、呼び出すことがあるクロージャが変える場所
    pub(super) kept: BTreeSet<LoanId>,
}

/// 参照の移り変わり
pub(super) struct Transfer<'b, 't> {
    pub(super) body: &'b Body<'t>,
    /// それぞれの変数かその一部への参照。クロージャが使うだけのものは含まない
    pub(super) references: Vec<Vec<LoanId>>,
    /// それぞれの変数かその一部を使うクロージャ。調べなくてもよい変数の場合は空
    pub(super) closures: Vec<Vec<LoanId>>,
    /// .NETのオブジェクトにクロージャなどを入れる場合に、それぞれの変数と、同じオブジェクトが入っている可能性がある変数
    aliases: Aliases,
}

impl State {
    pub(super) fn get(&self, local: LocalId) -> Loans {
        self.held.get(&local).cloned().unwrap_or_default()
    }

    /// `local`に入っている可能性がある参照
    pub(super) fn loans(&self, local: LocalId) -> impl Iterator<Item = Held> {
        self.held
            .get(&local)
            .into_iter()
            .flat_map(|held| held.iter().copied())
    }

    /// `local`が使う可能性がある、外側の変数
    pub(super) fn closures(&self, local: LocalId) -> impl Iterator<Item = LoanId> {
        let loans = self.loans(local);
        loans.filter_map(|(loan, hold)| (hold == Hold::Closure).then_some(loan))
    }

    /// `local`が、参照`loan`を持っている可能性があるか
    pub(super) fn refers(&self, local: LocalId, loan: LoanId) -> bool {
        self.held.get(&local).is_some_and(|held| refers(held, loan))
    }

    fn has_closure(&self, loan: LoanId) -> bool {
        self.held
            .values()
            .any(|held| held.contains(&(loan, Hold::Closure)))
    }

    /// クロージャが使う場所のうち、移動したもの
    pub(super) fn moved(&self, loan: LoanId) -> Option<&Place> {
        let mut moved = self.moved.iter();
        moved.find_map(|(other, place)| (*other == loan).then_some(place))
    }

    fn extend(&mut self, local: LocalId, loans: &Loans) -> bool {
        !loans.is_empty() && extend(self.held.entry(local).or_default(), loans)
    }

    /// `other`から合流する。`is_kept`は、後で調べる変数かどうか。変わった場合は`true`
    pub(super) fn join(&mut self, other: &State, is_kept: impl Fn(LocalId) -> bool) -> bool {
        let known = (self.shared.len(), self.kept.len());
        self.shared.extend(&other.shared);
        self.kept.extend(&other.kept);
        let mut is_changed = known != (self.shared.len(), self.kept.len());
        // 後で使わない変数の参照は、残っていても誤りにならない
        for (local, loans) in other.held.iter().filter(|(local, _)| is_kept(**local)) {
            is_changed |= self.extend(*local, loans);
        }
        for (loan, place) in &other.moved {
            if self.has_closure(*loan) {
                is_changed |= self.moved.insert((*loan, place.clone()));
            }
        }
        is_changed
    }
}

/// 参照`loan`があるか。クロージャが使うだけの場合は含まない
fn refers(loans: &Loans, loan: LoanId) -> bool {
    let mut held = loans.range((loan, Hold::MIN)..=(loan, Hold::MAX));
    held.any(|(_, hold)| hold.is_reference())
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

/// `is_kept`ではないものを除く
fn retain(loans: &mut Loans, is_kept: impl Fn(&Held) -> bool) {
    if !loans.iter().all(&is_kept) {
        Rc::make_mut(loans).retain(is_kept);
    }
}

/// 値を、クロージャが使う変数に入れた場合の持ち方
fn capture((loan, hold): Held) -> Held {
    let is_reference = matches!(hold, Hold::Reference(_) | Hold::Inner);
    (loan, if is_reference { Hold::Captured } else { hold })
}

/// 値を、別の値の中に入れた場合の持ち方
fn wrap((loan, hold): Held) -> Held {
    let is_reference = matches!(hold, Hold::Reference(_));
    (loan, if is_reference { Hold::Inner } else { hold })
}

fn map(loans: Loans, convert: impl Fn(Held) -> Held) -> Loans {
    if loans.iter().all(|held| convert(*held) == *held) {
        return loans;
    }
    Rc::new(loans.iter().copied().map(convert).collect())
}

/// `place`に入れた値が持つものを、`place`の変数が持つものにする
fn within(place: &Place, loans: Loans) -> Loans {
    if place.is_part() {
        map(loans, wrap)
    } else {
        loans
    }
}

/// 値の一部`content`を取り出した場合の持ち方。`is_borrowed`は、値が参照で、値の一部の参照を作るか
fn take(content: &Content, is_borrowed: bool, hold: Hold) -> impl Iterator<Item = Hold> {
    let is_kept = is_borrowed && matches!(hold, Hold::Reference(_));
    let depth = content.refs.len().checked_sub(1);
    let reference = depth.filter(|_| is_kept).map(Hold::Reference);
    reference.into_iter().chain(content.taken(hold))
}

impl<'b, 't> Transfer<'b, 't> {
    pub(super) fn new(body: &'b Body<'t>) -> Self {
        let mut references = vec![vec![]; body.locals.len()];
        let mut closures = vec![vec![]; body.locals.len()];
        // クロージャが使うだけで、参照を作ったり、値を移動したりしない変数は、誤りの原因にならない。
        // 全てのクロージャを調べると、多くのクロージャを作る関数を調べるのが遅くなる
        let mut is_ignored = vec![true; body.locals.len()];
        for (id, loan) in body.loans.iter().enumerate() {
            let local = loan.place.local;
            is_ignored[local] &= loan.flow.as_ref().is_some_and(Flow::is_empty);
            is_ignored[local] &= !loan.content.can_hold_any();
            if loan.flow.is_some() {
                closures[local].push(id);
            }
            let flow = loan.flow.as_ref();
            if flow.is_none_or(|flow| flow.gives || !flow.stores.is_empty()) {
                references[local].push(id);
            }
        }
        let mut has_result = false;
        let mut has_share = false;
        for step in body.blocks.iter().flat_map(|block| &block.steps) {
            match step {
                Step::Access {
                    place,
                    access: Access::Move,
                    ..
                } => is_ignored[place.local] = false,
                Step::Return { content, .. } | Step::Leave { content, .. } => {
                    has_result |= content.has_closure;
                }
                Step::Share { .. } => has_share = true,
                _ => (),
            }
        }
        // 中で作ったクロージャを、結果にしたり、外側の変数に入れたりすると、呼び出した側で使える
        if has_result {
            for (is_ignored, local) in is_ignored.iter_mut().zip(&body.locals) {
                *is_ignored &= !matches!(local, Local::Captured(_));
            }
        }
        for (closures, is_ignored) in closures.iter_mut().zip(is_ignored) {
            if is_ignored && !has_share {
                closures.clear();
            }
        }
        Transfer {
            body,
            references,
            closures,
            aliases: Aliases::new(body),
        }
    }

    pub(super) fn loan(&self, loan: LoanId) -> &Loan<'t> {
        &self.body.loans[loan]
    }

    /// 最初の状態。`shared`は、別のスレッドが使っているかもしれない場所
    pub(super) fn begin(&self, shared: BTreeSet<LoanId>) -> State {
        let mut state = State {
            shared,
            ..State::default()
        };
        for (local, loan, hold) in &self.body.outside {
            state.extend(*local, &Rc::new(BTreeSet::from([(*loan, *hold)])));
        }
        state
    }

    /// `local`に`loans`を加える。クロージャが使う変数の場合は、そのクロージャも、変数を通して持つことになる
    fn add(&self, state: &mut State, local: LocalId, loans: &Loans) {
        if loans.is_empty() {
            return;
        }
        state.extend(local, loans);
        let closures = &self.closures[local];
        if closures.is_empty() {
            return;
        }
        let captured = map(Rc::clone(loans), capture);
        for (holder, held) in &mut state.held {
            let mut closures = closures.iter();
            if *holder != local && closures.any(|loan| held.contains(&(*loan, Hold::Closure))) {
                extend(held, &captured);
            }
        }
    }

    /// `local`に入っているものに、`loans`を入れる。同じオブジェクトが入っている、他の変数にも入れたことになる
    fn store(&self, state: &mut State, local: LocalId, loans: &Loans) {
        if loans.is_empty() {
            return;
        }
        self.add(state, local, loans);
        for alias in self.aliases.get(local) {
            self.add(state, *alias, loans);
        }
    }

    /// クロージャが、外側の変数`local`に`loans`を入れる
    fn keep(&self, state: &mut State, local: LocalId, loans: &Loans) {
        if self.content(local).has_object {
            self.store(state, local, loans);
        } else {
            self.add(state, local, loans);
        }
    }

    /// `step`の後の状態にする
    pub(super) fn apply(&self, step: &Step, state: &mut State) {
        match step {
            Step::Access {
                place,
                access: Access::Move,
                ..
            } => self.move_out(place, state),
            Step::Access {
                place,
                access: Access::Write,
                ..
            } if !place.path.is_empty() => restore(place, state),
            Step::Borrow { loan, dest } => {
                let (local, flow) = (self.loan(*loan).place.local, &self.loan(*loan).flow);
                if flow.is_some() && self.closures[local].is_empty() {
                    return;
                }
                let loans = self.borrow(*loan, state);
                self.add(state, *dest, &loans);
            }
            Step::Flow { from, to } => self.add(state, *to, &state.get(*from)),
            Step::Take {
                from,
                to,
                content,
                is_borrowed,
            } => {
                let loans = state.loans(*from).flat_map(|(loan, hold)| {
                    take(content, *is_borrowed, hold).map(move |hold| (loan, hold))
                });
                let loans = Rc::new(loans.collect());
                self.add(state, *to, &loans);
            }
            Step::Wrap { from, to } => {
                let loans = map(state.get(*from), wrap);
                self.add(state, *to, &loans);
            }
            Step::Assign { from, to, is_new } => {
                let loans = from.map(|from| state.get(from)).unwrap_or_default();
                state.held.remove(to);
                self.add(state, *to, &loans);
                self.forget(&Place::new(*to), state);
                if *is_new {
                    self.forget_threads(*to, state);
                    self.forget_closures(*to, state);
                } else {
                    restore(&Place::new(*to), state);
                }
            }
            Step::Write {
                from,
                place,
                content,
            } => {
                let loans = from.map(|from| state.get(from)).unwrap_or_default();
                let wrapped = map(Rc::clone(&loans), wrap);
                for (target, is_part) in self.targets(place, content, state) {
                    let loans = if is_part { &wrapped } else { &loans };
                    self.add(state, target, loans);
                }
                self.forget(place, state);
            }
            Step::Share { value, .. } => {
                // 変数を変えるクロージャは、作った時にエラーになる
                let is_read = |id: &LoanId| self.loan(*id).kind == RefKind::Shared;
                let closures = state.closures(*value).filter(is_read);
                let closures = closures.collect::<Vec<_>>();
                state.shared.extend(closures);
            }
            Step::Run { value, is_kept, .. } => {
                self.release(*value, *is_kept, state);
                self.run(&[*value], state);
            }
            Step::Call { args, result, .. } => self.call(args, result.as_ref(), state),
            Step::End(local) => {
                state.held.remove(local);
                self.forget_threads(*local, state);
                self.forget(&Place::new(*local), state);
            }
            // 呼び出した側は、結果や引数の参照の先に入っているクロージャを、いつでも呼び出せる
            Step::Return { value, .. } | Step::Leave { local: value, .. } => {
                self.release(*value, true, state);
            }
            Step::Access { .. } | Step::Use(_) => (),
        }
    }

    /// `value`が持つクロージャを呼び出すと、別のスレッドが使い始めたり、後で変わったりする場所を加える。
    /// `is_kept`は、この後も呼び出すことがあるかどうか
    fn release(&self, value: LocalId, is_kept: bool, state: &mut State) {
        let closures = state.closures(value).collect::<Vec<_>>();
        for id in closures {
            let loan = self.loan(id);
            let Some(flow) = &loan.flow else { continue };
            if flow.is_shared {
                state.shared.insert(id);
            }
            if loan.kind == RefKind::Mut && (is_kept || flow.is_kept) {
                state.kept.insert(id);
            }
        }
    }

    /// 参照かクロージャ`id`を作った値が持つもの
    fn borrow(&self, id: LoanId, state: &mut State) -> Loans {
        let loan = self.loan(id);
        let mut loans = state.get(loan.place.local);
        if loan.flow.is_some() {
            // 移動した後で作ったクロージャは、`analysis/flow`でエラーを報告している
            if !state.moved.is_empty() && !state.has_closure(id) {
                state.moved.retain(|(other, _)| *other != id);
            }
            loans = map(loans, capture);
            Rc::make_mut(&mut loans).insert((id, Hold::Closure));
            return loans;
        }
        // 作る参照の先にある値が、何重の参照か
        let depth = loan.content.refs.len();
        let (targets, rest) = loan.place.split();
        // `&mut T`を通して作った参照は、`&mut T`が入っていた変数も借用する
        let is_mut = |segment: &&Segment| **segment == Segment::Target(RefKind::Mut);
        let borrowed = targets.iter().rev().take_while(is_mut).count();
        // 値の中に入っている`&T`の先にあるか。その値は、`&T`が入っていた場所が変わっても、変わらない
        let is_inner = rest.contains(&Segment::Target(RefKind::Shared));
        let reborrow = |hold: Hold| {
            let reference = match hold {
                Hold::Reference(target) if rest.is_empty() => {
                    (target <= depth + borrowed).then_some(target.min(depth))
                }
                Hold::Reference(target) => (target <= borrowed && !is_inner).then_some(depth),
                Hold::Inner => (is_inner || depth > 0).then_some(0),
                _ => None,
            };
            let same = !matches!(hold, Hold::Reference(_)) && loan.content.can_hold(hold);
            let same = same.then_some(hold);
            reference.map(Hold::Reference).into_iter().chain(same)
        };
        let is_same = |(_, hold): &Held| reborrow(*hold).eq([*hold]);
        if !loans.iter().all(is_same) {
            let loan = |(loan, hold): &Held| {
                let loan = *loan;
                reborrow(*hold).map(move |hold| (loan, hold))
            };
            loans = Rc::new(loans.iter().flat_map(loan).collect());
        }
        // `&T`の先にある値は、変数に別の値を入れても変わらない
        if !loan.place.is_shared() {
            Rc::make_mut(&mut loans).insert((id, Hold::Reference(depth)));
        }
        loans
    }

    /// `content`の値がある`place`に入れたものを、使うことができる変数と、変数の値の中に入れたことになるか
    fn targets(&self, place: &Place, content: &Content, state: &State) -> Vec<(LocalId, bool)> {
        let is_part = place.is_part();
        let mut targets = vec![(place.local, is_part)];
        if place.is_target() {
            let depth = if is_part { 0 } else { content.refs.len() };
            targets.extend(state.loans(place.local).filter_map(|(loan, hold)| {
                let loan = self.loan(loan);
                let is_target = matches!(hold, Hold::Reference(target) if target >= depth);
                let is_target = is_target && loan.kind == RefKind::Mut;
                is_target.then_some((loan.place.local, is_part || loan.place.is_part()))
            }));
        }
        targets
    }

    /// `place`の値を移動する
    fn move_out(&self, place: &Place, state: &mut State) {
        for loan in &self.closures[place.local] {
            let used = &self.loan(*loan).place;
            let mut segments = used.path.iter().zip(&place.path);
            if segments.all(|(l, r)| l == r) && state.has_closure(*loan) {
                state.moved.insert((*loan, place.clone()));
            }
        }
        if place.path.is_empty() {
            state.held.remove(&place.local);
        }
    }

    /// `place`に別の値が入ったか、`place`の変数がなくなったので、元の値への参照を忘れる
    fn forget(&self, place: &Place, state: &mut State) {
        // どの要素に入れたのかは分からない
        if place.path.contains(&Segment::Element) {
            return;
        }
        let forgotten = self.references[place.local].iter();
        let forgotten =
            forgotten.filter(|loan| self.loan(**loan).place.path.starts_with(&place.path));
        let forgotten = forgotten.copied().collect::<BTreeSet<_>>();
        if forgotten.is_empty() {
            return;
        }
        state.held.retain(|_, held| {
            if forgotten.iter().any(|loan| refers(held, *loan)) {
                retain(held, |(loan, hold)| {
                    *hold == Hold::Closure || !forgotten.contains(loan)
                });
            }
            !held.is_empty()
        });
    }

    /// `local`の変数がなくなったか、新しい変数になったので、別のスレッドが使うことがある元の変数を忘れる
    fn forget_threads(&self, local: LocalId, state: &mut State) {
        let is_other = |loan: &LoanId| self.loan(*loan).place.local != local;
        state.shared.retain(is_other);
        state.kept.retain(is_other);
    }

    /// `local`が新しい変数になったので、元の変数を使うクロージャを忘れる。
    /// 移動した値を使うクロージャがまだある場合は、呼び出した時に報告する
    fn forget_closures(&self, local: LocalId, state: &mut State) {
        for loan in &self.closures[local] {
            if state.moved(*loan).is_none() {
                let forgotten = (*loan, Hold::Closure);
                let held = state.held.values_mut();
                for held in held.filter(|held| held.contains(&forgotten)) {
                    Rc::make_mut(held).remove(&forgotten);
                }
            } else if !state.has_closure(*loan) {
                state.moved.retain(|(other, _)| other != loan);
            }
        }
    }

    /// `values`が持つクロージャを呼び出すと、クロージャが使う変数に入るものを加える
    fn run(&self, values: &[LocalId], state: &mut State) {
        let closures = values.iter().flat_map(|value| state.closures(*value));
        let closures = closures.filter(|loan| {
            let flow = self.loan(*loan).flow.as_ref();
            flow.is_some_and(|flow| !flow.stores.is_empty() || !flow.copies.is_empty())
        });
        let closures = closures.collect::<BTreeSet<_>>();
        // 入れたものを、別のクロージャが他の変数に入れることもある
        loop {
            let mut is_changed = false;
            for id in &closures {
                let loan = self.loan(*id);
                let Some(flow) = &loan.flow else { continue };
                for (to, hold) in &flow.stores {
                    let loans = Rc::new(BTreeSet::from([(*id, *hold)]));
                    is_changed |= !loans.is_subset(&state.get(*to));
                    self.keep(state, *to, &loans);
                }
                for to in &flow.copies {
                    let content = self.content(*to);
                    let held = state.loans(loan.place.local);
                    let held = held.flat_map(|(loan, hold)| {
                        content.received(hold).map(move |hold| (loan, hold))
                    });
                    let loans = Rc::new(held.collect::<BTreeSet<_>>());
                    is_changed |= !loans.is_subset(&state.get(*to));
                    self.keep(state, *to, &loans);
                }
            }
            if !is_changed {
                break;
            }
        }
    }

    /// クロージャが使う変数`local`の値が持つもの
    fn content(&self, local: LocalId) -> Content {
        let loan = self.closures[local].first();
        loan.map(|loan| self.loan(*loan).content.clone())
            .unwrap_or_default()
    }

    fn call(&self, args: &[Argument], result: Option<&(LocalId, Content)>, state: &mut State) {
        let values = args.iter().map(|arg| arg.value).collect::<Vec<_>>();
        self.run(&values, state);
        let (mut added, mut stored) = (vec![], vec![]);
        for (index, to) in args.iter().enumerate() {
            // `&mut T`の先に、他の引数の参照が入ることがある
            let is_mut = to.content.refs.first() == Some(&RefKind::Mut);
            for (loan, hold) in state.loans(to.value) {
                let loan = self.loan(loan);
                let is_target = match hold {
                    Hold::Reference(_) => is_mut && loan.kind == RefKind::Mut,
                    Hold::Closure => loan.flow.as_ref().is_some_and(|flow| flow.accepts),
                    _ => false,
                };
                if !is_target || !loan.content.can_hold_any() {
                    continue;
                }
                for (other, from) in args.iter().enumerate() {
                    if other != index {
                        let given = match hold {
                            Hold::Closure => Given::ALL,
                            _ => from.stored[index],
                        };
                        let loans = self.pass(from, &loan.content, given, state);
                        let loans = within(&loan.place, loans);
                        let target = if loan.content.has_object {
                            &mut stored
                        } else {
                            &mut added
                        };
                        target.push((loan.place.local, loans));
                    }
                }
            }
            let Some(content) = &to.store else { continue };
            for from in args.iter().enumerate().filter(|(other, _)| *other != index) {
                stored.push((to.value, self.pass(from.1, content, Given::ALL, state)));
            }
        }
        // 結果は、どの引数の参照と同じ値を指しているか分からない
        if let Some((value, content)) = result {
            let passed = args.iter();
            let passed = passed.map(|arg| self.pass(arg, content, arg.given, state));
            added.extend(passed.map(|loans| (*value, loans)));
        }
        for (local, loans) in added {
            self.add(state, local, &loans);
        }
        for (local, loans) in stored {
            self.store(state, local, &loans);
        }
    }

    /// `arg`を渡した関数が作る、`dest`型の値が持つ可能性があるもの
    fn pass(&self, arg: &Argument, dest: &Content, given: Given, state: &State) -> Loans {
        let mut passed = BTreeSet::new();
        if !dest.can_hold_any() {
            return Rc::new(passed);
        }
        for (id, hold) in state.loans(arg.value) {
            let loan = self.loan(id);
            match hold {
                // 呼び出したクロージャ自身の参照は、結果に関係しない
                Hold::Reference(_) if arg.is_callee => (),
                Hold::Reference(target) => {
                    let is_outer = arg.is_reference && target + 1 == arg.content.refs.len();
                    if !(if is_outer { given.borrow } else { given.inner }) {
                        continue;
                    }
                    // 型引数`T`が参照の場合は、関数の中を調べても、クロージャに入れたことが分からない
                    let is_captured = !is_outer && dest.has_closure;
                    passed.extend(is_captured.then_some((id, Hold::Captured)));
                    passed.extend(dest.has_inner.then_some((id, Hold::Inner)));
                    let reachable = arg.content.reachable(target);
                    // 値の中に入っている参照がある場所を、指すこともある
                    let end = if arg.content.has_inner {
                        dest.refs.len()
                    } else {
                        dest.refs.len().min(target + 1)
                    };
                    let targets = *reachable.start()..end;
                    passed.extend(targets.map(|target| (id, Hold::Reference(target))));
                }
                Hold::Inner if !given.inner => (),
                Hold::Inner => {
                    let captured = dest.can_hold(Hold::Captured).then_some(Hold::Captured);
                    let holds = dest.taken(hold).chain(captured);
                    passed.extend(holds.map(|hold| (id, hold)));
                }
                Hold::Captured | Hold::Closure => {
                    passed.extend(dest.can_hold(hold).then_some((id, hold)));
                }
            }
            let Some(flow) = loan.flow.as_ref().filter(|_| hold == Hold::Closure) else {
                continue;
            };
            if flow.gives {
                // クロージャが使う場所への参照を、クロージャから受け取る
                let holds = dest.received(Hold::Reference(0));
                passed.extend(holds.map(|hold| (id, hold)));
            }
            if flow.shares {
                let shared = state.loans(loan.place.local);
                let shared =
                    shared.filter(|(_, hold)| matches!(hold, Hold::Reference(_) | Hold::Inner));
                passed
                    .extend(shared.flat_map(|(loan, hold)| {
                        dest.received(hold).map(move |hold| (loan, hold))
                    }));
            }
        }
        Rc::new(passed)
    }

    /// 分岐が合流した後も、入っているものを調べる必要がある変数か
    pub(super) fn is_captured(&self, local: LocalId) -> bool {
        !self.closures[local].is_empty() || matches!(self.body.locals[local], Local::Captured(_))
    }
}

/// `place`に新しい値が入ったので、クロージャもその値を使えるようになる
fn restore(place: &Place, state: &mut State) {
    state
        .moved
        .retain(|(_, moved)| moved.local != place.local || !moved.path.starts_with(&place.path));
}
