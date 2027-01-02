//! 型推論の途中で、まだ決まっていない部分のある型が、トレイトを実装している可能性があるかを調べる

use crate::analysis::typing::infer::type_inference_both;
use crate::program::Program;
use crate::program::traits::search::{MAX_DEPTH, Reason};
use crate::program::traits::{Bound, TraitImpl, bind, substitute};
use crate::program::types::{Float, Numeric, RRType, Type};
use std::rc::Rc;

/// 1つの型の条件を調べる回数の上限。超えた場合は、条件を満たす可能性があることにする
const MAX_STEPS: usize = 10_000;

/// 1つの型の関連型を推論する間に、分かったこと
#[derive(Default)]
struct Inference {
    /// 調べた型とトレイトの、関連型。同じ条件を、何度も調べないようにする
    found: Vec<(RRType, Type, Vec<RRType>)>,
}

/// 当てはまる`impl`と、その型引数
type Matched<'p, 'a> = (&'p Rc<TraitImpl<'a>>, Vec<Option<RRType>>);

impl<'a> Program<'a> {
    /// `ty`型が、`of_trait`を実装している可能性があるか。まだ決まっていない部分は、条件を満たすように決まることにする
    pub fn may_implement(&self, ty: &Type, of_trait: &Type) -> bool {
        self.may_implement_within(ty, of_trait, MAX_DEPTH, &mut 0)
    }

    /// `limit`は、条件をたどる深さの上限。`steps`は、調べた条件の数
    fn may_implement_within(
        &self,
        ty: &Type,
        of_trait: &Type,
        limit: usize,
        steps: &mut usize,
    ) -> bool {
        *steps += 1;
        if limit == 0 || *steps > MAX_STEPS || *ty == Type::Unknown || ty.is_too_large() {
            return true;
        }
        if !ty.is_undecided() && !of_trait.is_undecided() {
            // 調べきれないことは、型推論が終わってから報告する
            let found = self.check_implemented(ty, of_trait);
            return found.map_or_else(
                |causes| matches!(causes[0].reason, Reason::TooDeep),
                |_| true,
            );
        }
        !self.find_bounds(ty, of_trait, false).is_empty()
            || self
                .matched_impls(&RRType::new(ty.clone()), of_trait)
                .iter()
                .any(|found| self.may_satisfy(found, limit, steps))
            || self.uses_automatic_impl(ty, of_trait, false)
    }

    /// `ty`型に当てはまる可能性がある、`of_trait`の`impl`。条件を満たすかどうかは調べない
    fn matched_impls(&self, ty: &RRType, of_trait: &Type) -> Vec<Matched<'_, 'a>> {
        let mut found = self
            .impls_for(&ty.get_type(), of_trait)
            .into_iter()
            .filter(|im| !im.is_automatic())
            .filter_map(|im| Some((im, im.matches(ty, of_trait, false)?)))
            .collect::<Vec<_>>();
        if found.iter().any(|(im, _)| im.is_dyn) {
            // 全ての型に対する`impl`よりも優先する
            found.retain(|(im, _)| im.is_dyn);
        }
        found
    }

    /// `im`の条件を、全て満たす可能性があるか。関連型は調べない
    fn may_satisfy(&self, (im, args): &Matched, limit: usize, steps: &mut usize) -> bool {
        im.bounds.iter().all(|Bound { ty, of_trait, .. }| {
            self.may_implement_within(
                &substitute(ty, args).get_type(),
                &substitute(of_trait, args).get_type(),
                limit - 1,
                steps,
            )
        })
    }

    /// `ty`型の`of_trait`の関連型を、型推論が終わる前に調べる。まだ分からない部分は`Type::Unknown`になる。
    /// 当てはまる`impl`が1つに決まらない場合は`None`。1つに決まる場合は、`of_trait`の型引数も、その`impl`から決める。
    /// `is_last`の場合は、`ty`型の決まっていない部分を、当てはまる`impl`から決める
    pub fn infer_assoc_types(
        &self,
        ty: &RRType,
        of_trait: &Type,
        is_last: bool,
    ) -> Option<Vec<RRType>> {
        self.infer_assoc_types_within(ty, of_trait, is_last, MAX_DEPTH, &mut Inference::default())
    }

    fn infer_assoc_types_within(
        &self,
        ty: &RRType,
        of_trait: &Type,
        is_last: bool,
        limit: usize,
        inference: &mut Inference,
    ) -> Option<Vec<RRType>> {
        let actual = ty.get_type();
        if limit == 0
            || matches!(actual, Type::Unknown | Type::Never)
            || actual.is_too_large()
            || of_trait.is_too_large()
        {
            return None;
        }
        let trait_args = of_trait.type_args();
        let mut bounds = self.find_bounds(&actual, of_trait, false);
        if let Some((found, implementation)) = bounds.pop() {
            if !bounds.is_empty() {
                return None;
            }
            for (expect, actual) in found.type_args().iter().zip(&trait_args) {
                type_inference_both(self, expect, actual);
            }
            return Some(implementation.assoc);
        }
        let is_known = |(other, tr, _): &&(RRType, Type, _)| {
            other.is_same(ty)
                && tr.is_same_definition(of_trait)
                && (tr.type_args().iter().zip(&trait_args)).all(|(l, r)| l.is_same(r))
        };
        if let Some((_, _, assoc)) = inference.found.iter().find(is_known) {
            return Some(assoc.clone());
        }
        let mut impls = self.matched_impls(ty, of_trait);
        if impls.len() > 1 {
            let mut steps = 0;
            impls.retain(|found| self.may_satisfy(found, limit, &mut steps));
        }
        let (im, mut args) = impls.pop().filter(|_| impls.is_empty())?;
        if inference.found.len() > MAX_STEPS {
            return None;
        }
        if is_last {
            type_inference_both(self, &substitute(&im.self_ty, &args), ty);
        }
        for (expect, actual) in im.trait_params(of_trait) {
            type_inference_both(self, &substitute(&expect, &args), &actual);
        }
        let mut visited = im
            .bounds
            .iter()
            .map(|bound| {
                let has_args = !bound.of_trait.get_type().type_args().is_empty();
                bound.assoc.is_empty() && !has_args && !is_last
            })
            .collect::<Vec<_>>();
        while let Some(i) = im.next_bound(&args, &visited) {
            visited[i] = true;
            let bound = &im.bounds[i];
            let found = self.infer_assoc_types_within(
                &substitute(&bound.ty, &args),
                &substitute(&bound.of_trait, &args).get_type(),
                is_last,
                limit - 1,
                inference,
            );
            for ((_, expect), actual) in bound.assoc.iter().zip(found.unwrap_or_default()) {
                bind(&expect.get_type(), &actual, &mut args, false);
                type_inference_both(self, &substitute(expect, &args), &actual);
            }
        }
        let inherit = |origin: &Type, name: &str| {
            let found = self.infer_assoc_types_within(ty, origin, is_last, limit - 1, inference);
            Ok::<_, ()>(self.assoc_of(origin, name, &found.ok_or(())?))
        };
        let tr = self.find_trait(of_trait)?;
        let assoc = im.assoc_types(&tr, ty, of_trait, |ty| substitute(ty, &args), inherit);
        let assoc = assoc.ok()?;
        inference
            .found
            .push((ty.clone(), of_trait.clone(), assoc.clone()));
        Some(assoc)
    }

    /// 型の決まっていない数値リテラルの、メソッドを呼び出せる型。`i32`や`f64`のように、決めなくてもよい場合は`None`
    pub fn literal_type(&self, ty: &Type, of_trait: &Type) -> Option<Type> {
        let others = match ty {
            Type::Numeric(Numeric::Integer) => Numeric::ALL.map(Type::Numeric).to_vec(),
            Type::Float(Float::F) => vec![Type::Float(Float::F32)],
            _ => return None,
        };
        let is_implemented = |ty: &Type| {
            if of_trait.is_undecided() {
                // トレイトの型引数は、まだ決まっていない
                self.may_implement(ty, of_trait)
            } else {
                self.check_implemented(ty, of_trait).is_ok()
            }
        };
        let default = match ty {
            Type::Float(_) => Type::Float(Float::F64),
            _ => Type::Numeric(Numeric::I32),
        };
        if is_implemented(&default) {
            return None;
        }
        let long = Type::Numeric(Numeric::I64);
        let mut others = others.into_iter().filter(is_implemented);
        match (others.next(), others.next()) {
            (Some(other), None) => Some(other),
            // 使える型が2つ以上ある場合は、`i64`を優先する
            (Some(_), Some(_)) => is_implemented(&long).then_some(long),
            _ => None,
        }
    }
}
