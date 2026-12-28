//! 関数とクロージャの呼び出し

use crate::analysis::borrow::content::Content;
use crate::analysis::borrow::lower::Lowering;
use crate::analysis::borrow::{Argument, Local, LocalId, Place, Segment, Step};
use crate::analysis::flow::describe_place;
use crate::analysis::node_type::type_of;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::member::VEC_METHODS;
use crate::program::types::{RRType, RefKind, Type};
use crate::standard::is_std;
use crate::syntax::ast::{INDEX_METHOD, Node, UnaryOpKind};
use crate::syntax::builder::new_unary_op_node;
use crate::syntax::token::Token;

/// 関数に渡す式
pub(super) struct Passed<'t> {
    /// 値が持つ参照
    value: Option<LocalId>,
    /// 仮引数の型。分からない場合は、値の型
    ty: Option<Type>,
    token: &'t [Token],
    /// 変数などに入っている場合は、その書き方
    name: Option<String>,
    /// 呼び出すクロージャか
    is_callee: bool,
    /// 値が持つクロージャを、呼び出した関数が終わった後も使うことがあるか
    is_kept: bool,
    /// `Object`型の引数を受け取る、.NETのメソッドの前にある値か
    is_object_store: bool,
}

impl<'t> Passed<'t> {
    pub(super) fn new(node: &Node<'t>, value: Option<LocalId>, ty: Option<Type>) -> Self {
        Passed {
            value,
            ty,
            token: node.token,
            name: value.and_then(|_| describe(node)),
            is_callee: false,
            is_kept: false,
            is_object_store: false,
        }
    }
}

/// 場所を表す式の書き方
pub(super) fn describe(node: &Node) -> Option<String> {
    node.denotes_place().then(|| describe_place(node))
}

/// 中身がコンパイラにある、`Vec`を変更するメソッドか
fn is_builtin_mut(ident: &str) -> bool {
    ident == "push" || VEC_METHODS.contains(&ident)
}

impl<'t> Lowering<'_, '_, 't> {
    fn arguments(&mut self, args: &[Node<'t>], callee: Option<&Callee>) -> Vec<Passed<'t>> {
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
                Passed {
                    is_kept: callee.is_some_and(Callee::may_keep),
                    ..Passed::new(arg, value, ty.or_else(|| type_of(self.p, arg)))
                }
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
    pub(super) fn finish_call(
        &mut self,
        token: &'t [Token],
        args: Vec<Passed<'t>>,
        result: Option<Type>,
    ) -> Option<LocalId> {
        let is_never = result == Some(Type::Never);
        let args = args
            .into_iter()
            .filter(|arg| arg.value.is_some())
            .collect::<Vec<_>>();
        if args.is_empty() {
            if is_never {
                self.diverge();
            }
            return None;
        }
        for arg in &args {
            if let Some(value) = arg.value {
                self.emit(Step::Run {
                    value,
                    token: arg.token,
                    name: arg.name.clone(),
                    call: token,
                    is_drop: false,
                    is_kept: arg.is_kept,
                });
            }
        }
        let args = args.into_iter().filter_map(|arg| {
            let content = arg.ty.map(|ty| Content::new(self.p, &ty));
            let content = content.unwrap_or_default();
            Some(Argument {
                value: arg.value?,
                store: if arg.is_object_store {
                    Some(Content::object())
                } else {
                    content.is_store.then(|| content.inner())
                },
                content,
                is_callee: arg.is_callee,
            })
        });
        let args = args.collect::<Vec<_>>();
        let values = args.iter().map(|arg| arg.value).collect::<Vec<_>>();
        let result = result
            .map(|ty| Content::new(self.p, &ty))
            .filter(Content::can_hold_any)
            .map(|content| (self.new_value(), content));
        let value = result.as_ref().map(|(value, _)| *value);
        self.emit(Step::Call {
            args,
            result,
            token,
        });
        // 途中の計算の結果は、もう使わない。残しておくと、呼び出しの多い関数を調べるのが遅くなる
        for value in values {
            if matches!(self.body.locals[value], Local::Value) {
                self.emit(Step::End(value));
            }
        }
        if is_never {
            self.diverge();
        }
        value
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
        let mut arguments = vec![Passed {
            is_callee: true,
            ..Passed::new(expr, func, None)
        }];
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
        let (value, ty, arguments) = if takes_value {
            let value = self.self_value(expr);
            let arguments = self.arguments(args, found.as_ref());
            (value, receiver_ty.clone(), arguments)
        } else {
            let kind = if takes_mut_self {
                RefKind::Mut
            } else {
                RefKind::Shared
            };
            let mut place = self.receiver(expr);
            // `readonly`のフィールドにある`Vec`の要素は、C#と同じように変更できる
            if matches!(receiver_ty, Some(Type::Vec(_)))
                && (found.as_ref()).is_none_or(|callee| callee.of_trait.is_none())
            {
                _ = place.path.pop_if(|segment| *segment == Segment::ReadOnly);
            }
            // `v.push(v.len())`のように、`&mut self`の場合でも、引数を計算している間は値を読める
            let held = self.reserve(&place, kind, token);
            let arguments = self.arguments(args, found.as_ref());
            self.release(held);
            let value = self.borrow_receiver(place, receiver_ty.as_ref(), kind, ident, token);
            let ty = receiver_ty
                .clone()
                .map(|ty| Type::Ptr(kind, RRType::new(ty)));
            (Some(value), ty, arguments)
        };
        let result = match &found {
            Some(callee) => Some(callee.result_type().get_type()),
            // `v.pop()`などの結果は、要素を持つ
            None if is_builtin_mut(ident) => receiver_ty.clone(),
            None => None,
        };
        let is_index = ident == INDEX_METHOD
            && matches!(&receiver_ty, Some(Type::Class(_, None, path, ..)) if is_std(path));
        // `ArrayList`のように、何でも入れることができる型もある
        let object = Type::system_class("Object");
        let is_object_store = found.as_ref().is_some_and(|callee| {
            callee.is_foreign()
                && (0..args.len()).any(|i| callee.param(i).is_some_and(|ty| ty.is_type(&object)))
        });
        let mut passed = vec![Passed {
            is_object_store,
            ..Passed::new(expr, value, ty)
        }];
        if is_index {
            // `map[&key]`の結果は、`key`を参照しない
            let keys = arguments.into_iter().filter_map(|key| key.value);
            keys.for_each(|key| self.emit(Step::Use(key)));
        } else {
            passed.extend(arguments);
        }
        self.finish_call(token, passed, result)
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
