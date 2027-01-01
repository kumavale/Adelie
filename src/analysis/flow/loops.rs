//! ループの中の、変数の状態

use crate::analysis::flow::{FlowChecker, State};
use crate::error::{Fix, Help};
use crate::syntax::ast::{Node, NodeKind, UnaryOpKind};
use crate::syntax::pattern::Pattern;
use std::rc::Rc;

/// ループの先頭
#[derive(Clone, Copy)]
pub(super) enum LoopHead<'n, 'a> {
    /// `break`でしか抜けない
    Endless,
    Condition(&'n Node<'a>),
    /// `for`のパターン
    Pattern(&'n Pattern<'a>),
}

/// 調べているループ
pub(super) struct LoopExits {
    pub(super) loop_seq: usize,
    /// `break`で抜ける時の状態
    pub(super) breaks: State,
    /// `continue`で先頭に戻る時の状態
    pub(super) continues: State,
}

impl<'p, 'a> FlowChecker<'p, 'a> {
    /// `for`で繰り返す値
    pub(super) fn visit_iter(&mut self, node: &Node) {
        // 参照で繰り返せるのは、`Vec`と配列だけ
        if !matches!(
            node.kind,
            NodeKind::Variable { .. }
                | NodeKind::Field { .. }
                | NodeKind::ArrayRef { .. }
                | NodeKind::UnaryOp {
                    kind: UnaryOpKind::Deref,
                    ..
                }
        ) || self.type_of(node).and_then(|ty| ty.element()).is_none()
        {
            return self.visit(node);
        }
        self.visit_place(node);
        self.move_out_or(node, |place| match place.strip_prefix('*') {
            Some(reference) => {
                format!("iterate over the reference: `for .. in {reference}`").into()
            }
            None => Help::new(
                format!("iterate over a reference: `for .. in &{place}`"),
                Fix::Expr("&x".to_string()),
            ),
        });
        if let NodeKind::Variable { obj } = &node.kind {
            self.iterated.insert(Rc::as_ptr(obj));
        }
    }

    /// `break`か`continue`の対象のループ
    pub(super) fn exits(&mut self, loop_seq: usize) -> &mut LoopExits {
        self.loops
            .iter_mut()
            .find(|exits| exits.loop_seq == loop_seq)
            .unwrap()
    }

    pub(super) fn visit_loop(&mut self, loop_seq: usize, kind: LoopHead, then: &Node) {
        // 繰り返した後の状態も含めて、ループの先頭の状態を決める
        let is_silent = std::mem::replace(&mut self.is_silent, true);
        let mut head = self.state.clone();
        // 外側のループを繰り返すたびに、状態を最初から求め直すと、終わらなくなる。
        // 外側の状態は、可能性が増えるだけなので、前の結果から始めても、同じ結果になる
        let known = self.loop_heads.borrow().get(&loop_seq).cloned();
        if let Some(known) = known.filter(|_| head.is_reachable) {
            head.join(known);
        }
        let mut result = loop {
            self.state = head.clone();
            let (after_cond, exits) = self.visit_loop_once(loop_seq, kind, then);
            let mut next_head = head.clone();
            next_head.join(self.state.clone());
            next_head.join(exits.continues);
            if next_head == head {
                break (after_cond, exits.breaks);
            }
            head = next_head;
        };
        self.is_silent = is_silent;
        self.loop_heads.borrow_mut().insert(loop_seq, head.clone());

        // エラーを報告しない場合は、もう一度調べても結果は変わらない。
        // 何重ものループの中を、そのたびに2回以上調べると、終わらなくなる
        if !is_silent {
            self.state = head;
            let (after_cond, exits) = self.visit_loop_once(loop_seq, kind, then);
            result = (after_cond, exits.breaks);
        }
        self.state = result.0;
        self.state.join(result.1);
    }

    /// 条件が成り立たずにループを抜ける時の状態と、`break`などの状態を返す
    fn visit_loop_once(
        &mut self,
        loop_seq: usize,
        head: LoopHead,
        then: &Node,
    ) -> (State, LoopExits) {
        self.loops.push(LoopExits {
            loop_seq,
            breaks: State::unreachable(),
            continues: State::unreachable(),
        });
        let mut exit = State::unreachable();
        match head {
            LoopHead::Endless => (),
            LoopHead::Condition(cond) => {
                self.visit(cond);
                exit = self.state.clone();
            }
            LoopHead::Pattern(pattern) => {
                exit = self.state.clone();
                // 繰り返すたびに新しい変数になる
                self.initialize_pattern(pattern);
            }
        }
        self.visit(then);
        (exit, self.loops.pop().unwrap())
    }
}
