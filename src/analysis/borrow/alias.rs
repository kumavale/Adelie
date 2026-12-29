//! 同じ.NETのオブジェクトが入っている可能性がある変数
//!
//! .NETのオブジェクトは、変数をコピーしても1つのままなので、ある変数を通して入れたクロージャを、別の変数からも取り出せる。
//! 代入する順番は区別せずに、一度でも同じオブジェクトが入る可能性がある変数を、1つにまとめる

use crate::analysis::borrow::{Body, Local, LocalId, Step};
use std::collections::HashMap;

/// 値が移ることがある変数をまとめたもの
#[derive(Default)]
pub(super) struct Aliases {
    /// それぞれの変数が入っている、`groups`の番号
    group_of: HashMap<LocalId, usize>,
    groups: Vec<Vec<LocalId>>,
}

impl Aliases {
    pub(super) fn new(body: &Body) -> Self {
        let steps = || body.blocks.iter().flat_map(|block| &block.steps);
        let stores = |step: &Step| match step {
            Step::Call { args, .. } => args.iter().any(|arg| arg.store.is_some()),
            _ => false,
        };
        // クロージャが、外側の変数のオブジェクトに入れることもある
        let mut flows = body.loans.iter().filter_map(|loan| {
            let flow = loan.flow.as_ref()?;
            Some(loan.content.has_object && flow.accepts || !flow.stores.is_empty())
        });
        if !flows.any(|stores| stores) && !steps().any(stores) {
            return Aliases::default();
        }
        let mut parents = (0..body.locals.len()).collect::<Vec<_>>();
        for step in steps() {
            match step {
                Step::Flow { from, to }
                | Step::Take { from, to, .. }
                | Step::Wrap { from, to }
                | Step::Assign {
                    from: Some(from),
                    to,
                    ..
                } => unite(&mut parents, *from, *to),
                Step::Write {
                    from: Some(from),
                    place,
                    ..
                } => unite(&mut parents, *from, place.local),
                Step::Borrow { loan, dest } if body.loans[*loan].flow.is_none() => {
                    unite(&mut parents, body.loans[*loan].place.local, *dest);
                }
                Step::Call { args, result, .. } => {
                    // `form.get_Controls()`のように、引数のオブジェクトの一部を返すことがある
                    let result = result.as_ref();
                    let result = result.filter(|(_, content)| content.has_object);
                    let result = result.map(|(result, _)| *result);
                    // オブジェクトを、別のオブジェクトの中に入れることもある
                    let store = args.iter().find(|arg| arg.store.is_some());
                    if let Some(owner) = result.or(store.map(|arg| arg.value)) {
                        for arg in args.iter().filter(|arg| arg.content.has_object) {
                            unite(&mut parents, arg.value, owner);
                        }
                    }
                }
                _ => (),
            }
        }
        let mut aliases = Aliases::default();
        let mut indices = HashMap::new();
        for (local, kind) in body.locals.iter().enumerate() {
            let root = find(&mut parents, local);
            let index = *indices.entry(root).or_insert_with(|| {
                aliases.groups.push(vec![]);
                aliases.groups.len() - 1
            });
            aliases.group_of.insert(local, index);
            // 途中の計算の結果は、すぐに使い終わる。残しておくと、呼び出しの多い関数を調べるのが遅くなる
            if !matches!(kind, Local::Value) {
                aliases.groups[index].push(local);
            }
        }
        aliases
    }

    /// `local`と同じオブジェクトが入っている可能性がある変数
    pub(super) fn get(&self, local: LocalId) -> &[LocalId] {
        let group = self.group_of.get(&local);
        group.map_or(&[], |group| &self.groups[*group])
    }
}

/// `local`が入っているまとまりを表す変数
fn find(parents: &mut [LocalId], mut local: LocalId) -> LocalId {
    while parents[local] != local {
        parents[local] = parents[parents[local]];
        local = parents[local];
    }
    local
}

fn unite(parents: &mut [LocalId], left: LocalId, right: LocalId) {
    let (left, right) = (find(parents, left), find(parents, right));
    parents[left] = right;
}
