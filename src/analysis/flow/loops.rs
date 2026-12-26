//! ループの中の、変数の状態

use crate::analysis::flow::{Check, FlowChecker, PlacePath, State, VarState};
use crate::error::e0000;
use crate::program::types::Type;
use crate::standard::is_std;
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
    /// `for`で、`Vec`を移動せずに繰り返している場所
    pub(super) iter: Option<PlacePath>,
    /// `break`で抜ける時の状態
    pub(super) breaks: State,
    /// `continue`で先頭に戻る時の状態
    pub(super) continues: State,
}

/// `for`で繰り返す`iter`が、`v.iter().map(..)`や`&v`の場合は、値を参照している`v`
pub(super) fn iterated<'a>(iter: &Node<'a>) -> Node<'a> {
    match &iter.kind {
        NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref,
            expr,
        } => (**expr).clone(),
        NodeKind::Method {
            expr,
            callee,
            derefs,
            ..
        } => match &*callee.borrow() {
            Some(callee) if callee.borrows_self => expr.dereferenced(derefs).into_owned(),
            // `collect`などの結果は、元の`Vec`を参照していない
            Some(callee) if matches!(callee.result_type().get_type(), Type::Class(_, None, path, ..) if is_std(&path) && path[1..] == ["iter"]) => {
                iterated(expr)
            }
            _ => iter.clone(),
        },
        _ => iter.clone(),
    }
}

impl<'p, 'a> FlowChecker<'p, 'a> {
    /// `for`で繰り返す値
    pub(super) fn visit_iter(&mut self, node: &Node) {
        // 参照で繰り返せるのは、`Vec`だけ
        if !matches!(
            node.kind,
            NodeKind::Variable { .. }
                | NodeKind::Field { .. }
                | NodeKind::ArrayRef { .. }
                | NodeKind::UnaryOp {
                    kind: UnaryOpKind::Deref,
                    ..
                }
        ) || !matches!(self.type_of(node), Some(Type::Vec(_)))
        {
            return self.visit(node);
        }
        self.visit_place(node);
        self.move_out_or(node, |place| match place.strip_prefix('*') {
            Some(reference) => format!("iterate over the reference: `for .. in {reference}`"),
            None => format!("iterate over a reference: `for .. in &{place}`"),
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

    pub(super) fn visit_loop(
        &mut self,
        loop_seq: usize,
        iter: Option<PlacePath>,
        kind: LoopHead,
        then: &Node,
    ) {
        // 繰り返した後の状態も含めて、ループの先頭の状態を決める
        let is_silent = std::mem::replace(&mut self.is_silent, true);
        let mut head = self.state.clone();
        loop {
            self.state = head.clone();
            let LoopExits { continues, .. } =
                self.visit_loop_once(loop_seq, iter.clone(), kind, then).1;
            let mut next_head = head.clone();
            next_head.join(self.state.clone());
            next_head.join(continues);
            if next_head == head {
                break;
            }
            head = next_head;
        }
        self.is_silent = is_silent;

        self.state = head;
        if let Some((_, token)) = self.state.resized.iter().find(|(seq, _)| *seq == loop_seq)
            && self.should_report(Check::Move)
        {
            e0000(
                self.p.at(token),
                "cannot change the length of `Vec` while iterating over it",
            );
            self.p
                .at(token)
                .help("change it after the loop, or `break` after changing it");
        }
        let (after_cond, LoopExits { breaks, .. }) =
            self.visit_loop_once(loop_seq, iter, kind, then);
        self.state = after_cond;
        self.state.join(breaks);
        self.state.resized.retain(|(seq, _)| *seq != loop_seq);
    }

    /// 条件が成り立たずにループを抜ける時の状態と、`break`などの状態を返す
    fn visit_loop_once(
        &mut self,
        loop_seq: usize,
        iter: Option<PlacePath>,
        head: LoopHead,
        then: &Node,
    ) -> (State, LoopExits) {
        self.loops.push(LoopExits {
            loop_seq,
            iter,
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
                for obj in pattern.variables() {
                    self.state
                        .vars
                        .insert(Rc::as_ptr(obj), VarState::INITIALIZED);
                }
            }
        }
        self.visit(then);
        (exit, self.loops.pop().unwrap())
    }
}
