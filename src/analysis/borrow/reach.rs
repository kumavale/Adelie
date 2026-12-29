//! 関数の宣言から分かる、引数が持つ参照の行き先
//!
//! 関数を呼び出す場所では、関数の中身を調べずに、宣言の型だけから、どの引数の参照が結果に入るかを決める。
//! 例えば、`fn get(&self, key: &K) -> Option<&V>`では、`K`型の値から`&V`を作れないので、結果は`key`を参照しない。
//! トレイトの関数の場合は、実装する関数の中身が、トレイトの宣言の通りになっていることを、実装する側で調べる

use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::class::ClassKind;
use crate::program::function::Function;
use crate::program::traits::send::is_iterator;
use crate::program::traits::{Bound, TraitDef};
use crate::program::types::{RRType, RefKind, Type, TypeParam};

/// 調べる型の数の上限。`struct A<T> { next: Option<Box<A<(T, T)>>> }`のような型には、終わりがない
const MAX_TYPES: usize = 200;

/// 引数が持つ参照のうち、結果などに入る可能性があるもの
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Given {
    /// `&T`の引数の、`T`型の値がある場所への参照
    pub(super) borrow: bool,
    /// `T`型の値が持つ参照
    pub(super) inner: bool,
}

impl Given {
    pub(super) const ALL: Given = Given {
        borrow: true,
        inner: true,
    };
}

/// 型の値に含まれるもの
#[derive(Default)]
struct Parts {
    /// `&T`をたどらずに使える値の型
    owned: Vec<Type>,
    /// `&T`の先にある値の型
    behind: Vec<Type>,
    /// 含まれる参照の、先にある値の型
    targets: Vec<Type>,
    /// 何が含まれているのかが分からないか
    is_unknown: bool,
    has_closure: bool,
    /// 受け取った参照から、別の型の参照を作れるクロージャが含まれるか
    converts: bool,
}

/// 関数の宣言
pub(super) struct Declaration<'p, 'a> {
    p: &'p Program<'a>,
    /// `T: Named`の`T`のように、トレイトの関数で、別の型の参照を作れる型引数
    makers: Vec<TypeParam>,
    /// 型引数を実際の型に置き換えるので、宣言では別の型でも、同じ型になることがあるか
    is_trait: bool,
    /// クロージャのように、中身によっては、どの型の参照も返すことがあるか
    is_delegate: bool,
}

fn is_same(left: &TypeParam, right: &TypeParam) -> bool {
    (left.index, left.is_method) == (right.index, right.is_method)
}

impl<'p, 'a> Declaration<'p, 'a> {
    /// 型引数のない関数
    pub(super) fn new(p: &'p Program<'a>) -> Self {
        Declaration {
            p,
            makers: vec![],
            is_trait: false,
            is_delegate: false,
        }
    }

    pub(super) fn of(p: &'p Program<'a>, callee: &Callee) -> Self {
        let bounds = callee.declared.iter().flat_map(|declared| &declared.bounds);
        Declaration {
            is_delegate: callee.is_delegate(),
            ..Declaration::with_bounds(p, bounds, callee.of_trait.is_some())
        }
    }

    /// トレイトの関数`func`
    pub(super) fn of_trait(p: &'p Program<'a>, func: &Function) -> Self {
        Declaration::with_bounds(p, func.bounds.iter(), true)
    }

    fn with_bounds<'b>(
        p: &'p Program<'a>,
        bounds: impl Iterator<Item = &'b Bound>,
        is_trait: bool,
    ) -> Self {
        let makers = bounds.filter_map(|bound| match bound.ty.get_type() {
            Type::Param(param) => {
                let found = p.find_trait(&bound.of_trait.get_type());
                let is_maker = found.is_none_or(|tr| makes_reference(p, &tr, &mut vec![]));
                is_maker.then_some(param)
            }
            _ => None,
        });
        Declaration {
            makers: makers.collect(),
            is_trait,
            ..Declaration::new(p)
        }
    }

    /// 宣言での型が`params`の引数のそれぞれから、`dest`型の値に入る可能性があるもの。型が分からない場合は`None`
    pub(super) fn given(&self, params: &[Option<Type>], dest: &Type) -> Vec<Given> {
        let dest = Parts::new(self.p, dest);
        let sources = params.iter().map(|ty| {
            let (target, is_ref) = match ty.as_ref()? {
                Type::Ptr(_, target) => (target.get_type(), true),
                ty => (ty.clone(), false),
            };
            Some((Parts::new(self.p, &target), is_ref))
        });
        let sources = sources.collect::<Vec<_>>();
        let mut known = sources.iter().flatten();
        let converts = self.is_delegate || known.any(|(source, _)| source.converts);
        let sources = sources.iter().map(|source| {
            let Some((source, is_ref)) = source else {
                return Given::ALL;
            };
            let holds_any = dest.is_unknown || dest.has_closure;
            let makes_any = converts || source.is_unknown || self.has_maker(source);
            let is_made = |ty: &Type| contains(&source.owned, ty);
            let borrow = holds_any
                || !dest.targets.is_empty() && (makes_any || dest.targets.iter().any(is_made));
            // トレイトの型引数は、参照を持つ、同じ型になることがある
            let makes_any = makes_any || self.is_trait;
            let is_param = |ty: &&Type| matches!(ty, Type::Param(_));
            let params = dest.owned.iter().chain(&dest.behind).filter(is_param);
            let mut wanted = dest.targets.iter().chain(params).peekable();
            let is_made = |ty: &Type| contains(&source.owned, ty) || contains(&source.behind, ty);
            let inner = holds_any || wanted.peek().is_some() && (makes_any || wanted.any(is_made));
            Given {
                borrow: *is_ref && borrow,
                inner,
            }
        });
        sources.collect()
    }

    fn has_maker(&self, source: &Parts) -> bool {
        source
            .owned
            .iter()
            .chain(&source.behind)
            .any(|ty| match ty {
                Type::Param(param) => self.makers.iter().any(|maker| is_same(maker, param)),
                _ => false,
            })
    }
}

/// `params`を受け取って`rettype`を返すクロージャが、引数の参照の先にある場所への参照を返す可能性がある、引数の番号。
/// 宣言が`fn(T) -> U`の場合は、`T`が参照でも、呼び出す側で、`T`型の値の持つ参照が`U`型の値に入ることが分かる
pub(super) fn borrowed_params(p: &Program, params: &[RRType], rettype: &RRType) -> Vec<usize> {
    let declaration = Declaration {
        is_delegate: true,
        ..Declaration::new(p)
    };
    let params = params.iter().map(|ty| Some(ty.get_type()));
    let params = params.collect::<Vec<_>>();
    let given = declaration.given(&params, &rettype.get_type());
    let given = params.iter().zip(given).enumerate();
    let given = given.filter(|(_, (ty, given))| match ty {
        Some(Type::Ptr(..)) => given.borrow,
        _ => given.inner,
    });
    given.map(|(i, _)| i).collect()
}

/// `tr`の関数で、`Self`型の値から、別の型の参照を作れるか
fn makes_reference(p: &Program, tr: &TraitDef, visited: &mut Vec<Type>) -> bool {
    if visited.contains(&tr.ty()) {
        return false;
    }
    visited.push(tr.ty());
    let is_self = |ty: &Type| match ty {
        Type::Param(param) => param.index == 0 && param.is_method,
        _ => true,
    };
    let makes = tr.functions.iter().any(|func| {
        let result = Parts::new(p, &func.rettype.get_type());
        let params = func.params().into_iter();
        let params = params.filter_map(|param| match param.borrow().ty.get_type() {
            Type::Ptr(RefKind::Mut, target) => Some(Parts::new(p, &target.get_type())),
            _ => None,
        });
        let is_unknown = result.is_unknown;
        is_unknown
            || params.chain([result]).any(|parts| {
                let mut types = parts.owned.iter().chain(&parts.behind);
                parts.has_closure || !parts.targets.is_empty() || !types.all(is_self)
            })
    });
    makes
        || tr.supertraits.iter().any(|(of_trait, _)| {
            let found = p.find_trait(&of_trait.get_type());
            found.is_none_or(|tr| makes_reference(p, &tr, visited))
        })
}

impl Parts {
    fn new(p: &Program, ty: &Type) -> Self {
        let mut parts = Parts::default();
        parts.add(p, ty, false);
        parts
    }

    /// `is_behind`は、`&T`の先にあるか
    fn add(&mut self, p: &Program, ty: &Type, is_behind: bool) {
        let count = self.owned.len() + self.behind.len();
        let types = if is_behind {
            &mut self.behind
        } else {
            &mut self.owned
        };
        if contains(types, ty) {
            return;
        }
        if count >= MAX_TYPES || ty.is_too_large() {
            self.is_unknown = true;
            return;
        }
        types.push(ty.clone());
        match ty {
            Type::Ptr(kind, target) => {
                let target = target.get_type();
                self.targets.push(target.clone());
                self.add(p, &target, is_behind || *kind == RefKind::Shared);
            }
            Type::Fn(_, params, rettype) | Type::Closure(params, rettype) => {
                self.has_closure = true;
                self.converts |= params.iter().any(|ty| may_hold(p, &ty.get_type()))
                    && may_hold(p, &rettype.get_type());
            }
            Type::Class(ClassKind::Struct, None, ..) => {
                let Some(fields) = p.struct_fields(ty) else {
                    return self.add_contents(p, ty, is_behind);
                };
                for field in fields {
                    let field = field.borrow().ty.get_type();
                    // `iter`が返すイテレータは、元の`Vec`を参照している
                    if is_iterator(ty) && matches!(field, Type::Vec(_)) {
                        self.targets.push(field.clone());
                        self.add(p, &field, true);
                    } else {
                        self.add(p, &field, is_behind);
                    }
                }
            }
            Type::Class(..)
            | Type::Owned(_)
            | Type::Dyn(_)
            | Type::Action(..)
            | Type::ForeignArray(_)
            | Type::Unknown
            | Type::Trait(..)
            | Type::RRIdent(_) => self.is_unknown = true,
            _ => self.add_contents(p, ty, is_behind),
        }
    }

    fn add_contents(&mut self, p: &Program, ty: &Type, is_behind: bool) {
        for ty in ty.contents() {
            self.add(p, &ty.get_type(), is_behind);
        }
    }
}

/// 宣言の型に、参照を持つことができるものが含まれるか
fn may_hold(p: &Program, ty: &Type) -> bool {
    let parts = Parts::new(p, ty);
    let is_param = |ty: &Type| matches!(ty, Type::Param(_));
    parts.is_unknown
        || parts.has_closure
        || !parts.targets.is_empty()
        || parts.owned.iter().any(is_param)
}

/// `types`に、`ty`があるか。標準ライブラリの`[T; _]`もあるので、配列の長さは区別しない
fn contains(types: &[Type], ty: &Type) -> bool {
    types.iter().any(|other| match (other, ty) {
        (Type::Array(left, _), Type::Array(right, _)) => left == right,
        (left, right) => left == right,
    })
}
