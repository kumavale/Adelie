//! 関数とクロージャの呼び出し

use crate::analysis::borrow::lower::Lowering;
use crate::analysis::borrow::{LocalId, Place, Step, carries, depth};
use crate::analysis::node_type::type_of;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::member::VEC_METHODS;
use crate::program::types::{RRType, RefKind, Type};
use crate::syntax::ast::{Node, UnaryOpKind};
use crate::syntax::builder::new_unary_op_node;
use crate::syntax::token::Token;

/// 渡した値が持つ参照と、仮引数の型
type Argument = (Option<LocalId>, Option<Type>);

/// 中身がコンパイラにある、`Vec`を変更するメソッドか
fn is_builtin_mut(ident: &str) -> bool {
    ident == "push" || VEC_METHODS.contains(&ident)
}

impl<'t> Lowering<'_, '_, 't> {
    fn arguments(&mut self, args: &[Node<'t>], callee: Option<&Callee>) -> Vec<Argument> {
        args.iter()
            .enumerate()
            .map(|(i, arg)| {
                let ty = callee
                    .and_then(|callee| callee.param(i))
                    .map(|ty| ty.get_type());
                // 所有権を.NETに渡した後も、変数の値を使うことができる
                let is_passed = callee
                    .zip(type_of(self.p, arg))
                    .is_some_and(|(callee, ty)| callee.hands_over(i, &ty));
                let value = if is_passed {
                    self.read(arg)
                } else {
                    self.value(arg, ty.as_ref())
                };
                (value, ty)
            })
            .collect()
    }

    pub(super) fn call(
        &mut self,
        token: &'t [Token],
        args: &[Node<'t>],
        callee: &CalleeCell,
    ) -> Option<LocalId> {
        let callee = callee.borrow().clone();
        let args = self.arguments(args, callee.as_ref());
        self.finish_call(
            token,
            args,
            callee.map(|callee| callee.result_type().get_type()),
        )
    }

    /// 引数を計算した後の処理。`result`は、結果の型
    fn finish_call(
        &mut self,
        token: &'t [Token],
        args: Vec<Argument>,
        result: Option<Type>,
    ) -> Option<LocalId> {
        let values = args.iter().filter_map(|(value, _)| *value);
        let values = values.collect::<Vec<_>>();
        for value in &values {
            self.emit(Step::Run {
                value: *value,
                token,
            });
        }
        // 呼び出している間は、全ての引数を使っている
        values.iter().for_each(|value| self.emit(Step::Use(*value)));
        for (to, ty) in args {
            // `&mut T`の先に、他の引数の参照が入ることがある
            if let (Some(to), Some(Type::Ptr(RefKind::Mut, ty))) = (to, ty)
                && carries(self.p, &ty.get_type())
            {
                for from in values.iter().filter(|from| **from != to) {
                    self.emit(Step::Store { from: *from, to });
                }
            }
        }
        if result == Some(Type::Never) {
            self.diverge();
        }
        // 結果は、どの引数の参照と同じ値を指しているか分からない
        let result = result.filter(|ty| carries(self.p, ty) && !values.is_empty())?;
        let to = self.new_value();
        for from in values {
            self.emit(if matches!(result, Type::Ptr(..)) {
                Step::Yield {
                    from,
                    to,
                    depth: depth(&result),
                }
            } else {
                Step::Flow { from, to }
            });
        }
        Some(to)
    }

    /// `f(..)`の形の、クロージャか関数の値の呼び出し
    pub(super) fn call_value(
        &mut self,
        token: &'t [Token],
        expr: &Node<'t>,
        args: &[Node<'t>],
        callee: &CalleeCell,
    ) -> Option<LocalId> {
        let found = callee.borrow().clone();
        // 変数と同じ名前の関数を呼び出す場合は、変数を使わない
        if !found.as_ref().is_none_or(Callee::is_delegate) {
            return self.call(token, args, callee);
        }
        let func = self.read(expr);
        let mut arguments = vec![(func, None)];
        arguments.extend(self.arguments(args, found.as_ref()));
        self.finish_call(
            token,
            arguments,
            found.map(|callee| callee.result_type().get_type()),
        )
    }

    /// `expr.ident(..)`
    pub(super) fn method(
        &mut self,
        token: &'t [Token],
        expr: &Node<'t>,
        ident: &str,
        args: &[Node<'t>],
        callee: &CalleeCell,
    ) -> Option<LocalId> {
        let found = callee.borrow().clone();
        if found.as_ref().is_some_and(Callee::is_delegate) {
            return self.call_value(token, expr, args, callee);
        }
        let receiver_ty = type_of(self.p, expr).map(Type::auto_deref);
        let takes_mut_self = found
            .as_ref()
            .map_or(is_builtin_mut(ident), |callee| callee.takes_mut_self);
        let takes_value = found
            .as_ref()
            .is_some_and(|callee| callee.self_value.is_some() && !callee.borrows_self);
        let receiver = if takes_value {
            let value = self.self_value(expr);
            let arguments = self.arguments(args, found.as_ref());
            [vec![(value, None)], arguments].concat()
        } else {
            let kind = if takes_mut_self {
                RefKind::Mut
            } else {
                RefKind::Shared
            };
            let place = self.receiver(expr);
            // `v.push(v.len())`のように、`&mut self`の場合でも、引数を計算している間は値を読める
            let held = self.new_value();
            self.add_loan(place.clone(), None, RefKind::Shared, expr.token, held);
            let arguments = self.arguments(args, found.as_ref());
            self.emit(Step::Use(held));
            let value = self.borrow_receiver(place, receiver_ty.as_ref(), kind, ident, token);
            let ty = receiver_ty
                .clone()
                .map(|ty| Type::Ptr(kind, RRType::new(ty)));
            [vec![(Some(value), ty)], arguments].concat()
        };
        let result = match found {
            Some(callee) => Some(callee.result_type().get_type()),
            // `v.pop()`などの結果は、要素を持つ
            None if is_builtin_mut(ident) => receiver_ty,
            None => None,
        };
        self.finish_call(token, receiver, result)
    }

    fn borrow_receiver(
        &mut self,
        place: Place,
        ty: Option<&Type>,
        kind: RefKind,
        ident: &str,
        token: &'t [Token],
    ) -> LocalId {
        if kind == RefKind::Mut {
            let action = format!("call `{ident}` that takes `&mut self`");
            self.check_mutable(&place, &action, token);
        }
        self.borrow(place, ty, kind, token)
    }

    /// `&`のない`self`を受け取るメソッドの前にある式。参照の場合は、参照先の値を使う
    fn self_value(&mut self, node: &Node<'t>) -> Option<LocalId> {
        let mut node = node.clone();
        while matches!(type_of(self.p, &node), Some(Type::Ptr(..))) {
            let token = node.token;
            node = new_unary_op_node(UnaryOpKind::Deref, node, token);
        }
        self.value(&node, None)
    }
}
