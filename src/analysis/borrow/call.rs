//! 関数とクロージャの呼び出し

use crate::analysis::borrow::content::Content;
use crate::analysis::borrow::lower::Lowering;
use crate::analysis::borrow::reach::{Declaration, Given};
use crate::analysis::borrow::{Argument, Local, LocalId, Place, Segment, Step};
use crate::analysis::flow::describe_place;
use crate::analysis::node_type::type_of;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::member::takes_mut_self;
use crate::program::types::{RRType, RefKind, Type, TypeParam};
use crate::syntax::ast::{Node, UnaryOpKind};
use crate::syntax::builder::new_unary_op_node;
use crate::syntax::token::{Delimiter, Token, TokenKind};

/// 関数に渡す式
pub(super) struct Passed<'t> {
    /// 値が持つ参照
    value: Option<LocalId>,
    /// 仮引数の型。分からない場合は、値の型
    ty: Option<Type>,
    /// 型引数を置き換える前の、仮引数の型
    declared: Option<Type>,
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
            declared: None,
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
                let declared = callee.and_then(|callee| {
                    let declared = callee.declared_param(i).or_else(|| callee.param(i));
                    declared.map(|ty| ty.get_type())
                });
                if let Some(declared) = &declared {
                    self.check_callback(arg, declared);
                }
                Passed {
                    declared,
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
        let found = callee.borrow().clone();
        // `Clone::clone(&x)`のように、`self`を1つ目の引数として渡す場合
        if let Some(method) = found.as_ref().filter(|callee| callee.receives_self())
            && let [receiver, args @ ..] = args
        {
            return self.method(token, receiver, &method.name, args, callee);
        }
        let args = self.arguments(args, found.as_ref());
        self.finish_call_of(token, args, found.as_ref())
    }

    fn finish_call_of(
        &mut self,
        token: &'t [Token],
        args: Vec<Passed<'t>>,
        callee: Option<&Callee>,
    ) -> Option<LocalId> {
        let result = callee.map(|callee| callee.result_type().get_type());
        let declared = callee.filter(|callee| !callee.is_foreign() && !callee.is_ctor);
        let declared = declared.map(|callee| {
            let result = callee.declared_result().get_type();
            (Declaration::of(self.p, callee), result)
        });
        self.finish_call(token, args, result, declared)
    }

    /// 引数を計算した後の処理。`result`は、結果の型。`declared`は、関数の宣言と、宣言での結果の型。
    /// 宣言が分からない場合は、どの引数の参照も、結果に入る可能性があることにする
    pub(super) fn finish_call(
        &mut self,
        token: &'t [Token],
        args: Vec<Passed<'t>>,
        result: Option<Type>,
        declared: Option<(Declaration, Type)>,
    ) -> Option<LocalId> {
        let is_never = result == Some(Type::Never);
        if args.iter().all(|arg| arg.value.is_none()) {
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
        let result = result
            .map(|ty| Content::new(self.p, &ty))
            .filter(Content::can_hold_any)
            .map(|content| (self.new_value(), content));
        let args = self.passed(args, declared, result.is_some());
        let values = args.iter().map(|arg| arg.value).collect::<Vec<_>>();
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

    /// 値が参照などを持つ引数`args`の、呼び出した後の行き先を決める
    fn passed(
        &self,
        args: Vec<Passed<'t>>,
        declared: Option<(Declaration, Type)>,
        has_result: bool,
    ) -> Vec<Argument> {
        let contents = args.iter().map(|arg| {
            let content = arg.ty.as_ref().map(|ty| Content::new(self.p, ty));
            content.unwrap_or_default()
        });
        let contents = contents.collect::<Vec<_>>();
        // 値が参照などを持たない引数も、型から分かることがある
        let count = args.iter().filter(|arg| arg.value.is_some()).count();
        let params = args.iter().map(|arg| arg.declared.clone());
        let params = params.collect::<Vec<_>>();
        let given = |dest: Option<&Type>| match (&declared, dest) {
            (Some((declaration, _)), Some(dest)) => declaration.given(&params, dest),
            _ => vec![Given::ALL; args.len()],
        };
        let result = declared.as_ref().filter(|_| has_result);
        let results = given(result.map(|(_, result)| result));
        // `v.push(x)`のように、`&mut T`の先に、他の引数の参照が入ることがある
        let targets = params.iter().zip(&contents).map(|(ty, content)| {
            let is_mut = content.refs.first() == Some(&RefKind::Mut);
            let is_store = is_mut && content.target().can_hold_any() && count > 1;
            given(
                match ty {
                    Some(Type::Ptr(_, target)) if is_store => Some(target.get_type()),
                    _ => None,
                }
                .as_ref(),
            )
        });
        // `Argument`にする、値が参照などを持つ引数だけ
        let targets = targets.zip(&args).filter(|(_, arg)| arg.value.is_some());
        let targets = targets.map(|(given, _)| given).collect::<Vec<_>>();
        let args = args.into_iter().zip(contents).enumerate();
        let args = args.filter_map(|(i, (arg, content))| {
            Some(Argument {
                value: arg.value?,
                store: if arg.is_object_store {
                    Some(Content::object())
                } else {
                    content.is_store.then(|| content.inner())
                },
                content,
                is_callee: arg.is_callee,
                is_reference: (arg.declared).is_none_or(|ty| matches!(ty, Type::Ptr(..))),
                given: results[i],
                stored: targets.iter().map(|given| given[i]).collect(),
            })
        });
        args.collect()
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
        self.finish_call_of(token, arguments, found.as_ref())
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
        let takes_mut_self = takes_mut_self(ident, found.as_ref());
        let takes_value = found
            .as_ref()
            .is_some_and(|callee| callee.self_value.is_some());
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
        let self_ty = found.as_ref().and_then(Callee::declared_self);
        let declared = self_ty.map(|self_ty| match &ty {
            Some(Type::Ptr(kind, _)) if !takes_value => Type::Ptr(*kind, RRType::new(self_ty)),
            _ => self_ty,
        });
        // `ArrayList`のように、何でも入れることができる型もある
        let object = Type::system_class("Object");
        let is_object_store = found.as_ref().is_some_and(|callee| {
            callee.is_foreign()
                && (0..args.len()).any(|i| callee.param(i).is_some_and(|ty| ty.is_type(&object)))
        });
        let mut passed = vec![Passed {
            declared,
            is_object_store,
            ..Passed::new(expr, value, ty)
        }];
        passed.extend(arguments);
        if found.is_some() {
            return self.finish_call_of(token, passed, found.as_ref());
        }
        // `v.pop()`などの結果は、要素の値になる
        let item = Type::Param(TypeParam {
            name: String::new(),
            index: 0,
            is_method: false,
        });
        passed[0].declared = Some(Type::Ptr(
            RefKind::Mut,
            RRType::new(Type::Vec(RRType::new(item.clone()))),
        ));
        let result = receiver_ty.filter(|_| takes_mut_self);
        let declaration = Declaration::new(self.p);
        self.finish_call(token, passed, result, Some((declaration, item)))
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
            let is_index = matches!(token, [token, ..] if token.kind == TokenKind::OpenDelim(Delimiter::Bracket));
            let action = if is_index {
                // `grid[x, y] = 1`など
                "change this value".to_string()
            } else {
                format!("call `{ident}` that takes `&mut self`")
            };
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
