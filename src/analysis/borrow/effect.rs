//! クロージャを呼び出した時に、外側の変数に起こること

use crate::analysis::borrow::{Access, Body, Hold, Local, LocalId, Place, Segment, Step};
use crate::program::types::RefKind;

/// クロージャが使う、外側の変数か、そのフィールド
#[derive(Clone, Debug)]
pub(super) struct Effect<V> {
    pub(super) variable: V,
    pub(super) path: Vec<Segment>,
    pub(super) kind: RefKind,
    pub(super) flow: Flow<V>,
}

/// クロージャを呼び出した時に、外側の変数の参照などが入る場所
#[derive(Clone, Debug)]
pub(super) struct Flow<V> {
    /// 変数の参照を、結果か、`&mut`の引数の先に入れるか
    pub(super) gives: bool,
    /// 変数に入っているイテレータを、結果か、`&mut`の引数の先に入れるか
    pub(super) shares: bool,
    /// 引数が持つ参照やクロージャを、変数に入れるか
    pub(super) accepts: bool,
    /// 変数の参照を入れる、他の外側の変数
    pub(super) stores: Vec<(V, Hold)>,
    /// 変数に入っているものを入れる、他の外側の変数
    pub(super) copies: Vec<V>,
    /// 別のスレッドが、変数を使うことがあるか
    pub(super) is_shared: bool,
    /// 変数を変えるクロージャを、呼び出した後も使うことがあるか
    pub(super) is_kept: bool,
    /// スレッドの間での、変数の使い方の誤りを、クロージャの本体で報告したか
    pub(super) is_wrong: bool,
    /// 引数や外側の変数に入っているクロージャを、変数の参照を使っている間に呼び出すか
    pub(super) during: Option<RefKind>,
}

impl<V> Default for Flow<V> {
    fn default() -> Self {
        Flow {
            gives: false,
            shares: false,
            accepts: false,
            stores: vec![],
            copies: vec![],
            is_shared: false,
            is_kept: false,
            is_wrong: false,
            during: None,
        }
    }
}

impl<V> Effect<V> {
    pub(super) fn map<W>(&self, mut variable: impl FnMut(&V) -> W) -> Effect<W> {
        let Flow {
            gives,
            shares,
            accepts,
            stores,
            copies,
            is_shared,
            is_kept,
            is_wrong,
            during,
        } = &self.flow;
        let stores = stores.iter().map(|(to, hold)| (variable(to), *hold));
        let stores = stores.collect();
        let copies = copies.iter().map(&mut variable).collect();
        Effect {
            variable: variable(&self.variable),
            path: self.path.clone(),
            kind: self.kind,
            flow: Flow {
                gives: *gives,
                shares: *shares,
                accepts: *accepts,
                stores,
                copies,
                is_shared: *is_shared,
                is_kept: *is_kept,
                is_wrong: *is_wrong,
                during: *during,
            },
        }
    }
}

impl Flow<LocalId> {
    /// クロージャを呼び出しても、変数の参照などは、どこにも入らないか
    pub(super) fn is_empty(&self) -> bool {
        !self.gives
            && !self.shares
            && !self.accepts
            && self.stores.is_empty()
            && self.copies.is_empty()
            && !self.is_shared
            && !self.is_kept
            && !self.is_wrong
            && self.during.is_none()
    }

    /// クロージャを返したり、変数に入れたりする場合は、そのクロージャを呼び出した時のことも含める
    pub(super) fn merge(&mut self, other: &Self) {
        self.gives |= other.gives;
        self.shares |= other.shares;
        self.accepts |= other.accepts;
        self.is_shared |= other.is_shared;
        self.is_kept |= other.is_kept;
        self.is_wrong |= other.is_wrong;
        self.during = self.during.max(other.during);
        other.stores.iter().for_each(|store| self.store(*store));
        other.copies.iter().for_each(|to| self.copy(*to));
    }

    pub(super) fn store(&mut self, store: (LocalId, Hold)) {
        if !self.stores.contains(&store) {
            self.stores.push(store);
        }
    }

    pub(super) fn copy(&mut self, to: LocalId) {
        if !self.copies.contains(&to) {
            self.copies.push(to);
        }
    }
}

/// クロージャの本体での、外側の変数の使い方
#[derive(Debug, Default)]
pub(super) struct Effects(pub(super) Vec<Effect<LocalId>>);

impl Effects {
    pub(super) fn new(body: &Body) -> Self {
        let mut effects = Effects::default();
        for step in body.blocks.iter().flat_map(|block| &block.steps) {
            if let Step::Access { place, access, .. } = step {
                let kind = match access {
                    // 外側の変数の値の移動は、必ず`flow::moves`で誤りになるので、変更として重ねて報告しない
                    Access::Read
                    | Access::Borrow(RefKind::Shared)
                    | Access::Reserve(_)
                    | Access::Move => RefKind::Shared,
                    _ => RefKind::Mut,
                };
                effects.add(body, place, kind);
            }
        }
        for loan in body.loans.iter().filter(|loan| loan.flow.is_some()) {
            effects.add(body, &loan.place, loan.kind);
        }
        effects
    }

    fn add(&mut self, body: &Body, place: &Place, kind: RefKind) {
        if !matches!(body.locals[place.local], Local::Captured(_)) {
            return;
        }
        // 参照の先や要素は、それが入っているフィールドと区別しない
        let path = place.path.iter();
        let path =
            path.take_while(|segment| matches!(segment, Segment::Field(_) | Segment::Content));
        let path = path.cloned().collect::<Vec<_>>();
        let is_known = |effect: &Effect<LocalId>| {
            effect.variable == place.local && path.starts_with(&effect.path) && effect.kind >= kind
        };
        if self.0.iter().any(is_known) {
            return;
        }
        self.0.retain(|effect| {
            effect.variable != place.local || !effect.path.starts_with(&path) || effect.kind > kind
        });
        self.0.push(Effect {
            variable: place.local,
            path,
            kind,
            flow: Flow::default(),
        });
    }

    /// `place`と重なる部分の使い方を変える
    pub(super) fn update(&mut self, place: &Place, update: impl Fn(&mut Flow<LocalId>)) {
        for effect in &mut self.0 {
            let mut segments = effect.path.iter().zip(&place.path);
            if effect.variable == place.local && segments.all(|(l, r)| l == r) {
                update(&mut effect.flow);
            }
        }
    }
}
