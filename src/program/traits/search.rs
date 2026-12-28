//! 型が、トレイトを実装しているかを調べる

use crate::program::Program;
use crate::program::il_types::il_type_args;
use crate::program::traits::{StdTrait, TraitDef, TraitFn, TraitImpl, bind, substitute};
use crate::program::types::{RRType, Type};
use std::collections::HashMap;
use std::rc::Rc;

/// 条件をたどる深さの上限。Rustと同じ
pub(super) const MAX_DEPTH: usize = 128;

/// `Implementation::size`の上限。条件が2つ以上ある`impl`を何重にも使うと、急に大きくなる
const MAX_WITNESS_SIZE: usize = 200_000;

/// トレイトの関数を、使えるかどうかで分けたもの
#[derive(Default)]
pub(super) struct TraitFns<'a> {
    usable: Vec<TraitFn<'a>>,
    /// トレイトを取り込んでいないもの
    pub(super) hidden: Vec<Rc<TraitDef<'a>>>,
    /// 当てはまる`impl`はあるが、その条件を満たしていないもの
    unsatisfied: Vec<TraitFn<'a>>,
}

/// 満たしていない条件
pub struct Unsatisfied {
    pub ty: Type,
    pub of_trait: Type,
    pub reason: Reason,
}

/// 条件を満たしていない理由
pub enum Reason {
    /// 当てはまる`impl`がない
    NotImplemented,
    /// トレイトを実装しているが、関連型が違う
    Mismatch {
        name: String,
        expect: RRType,
        actual: RRType,
    },
    /// 当てはまる`impl`の条件に、上限を超える数の別の`impl`が必要になる
    TooDeep,
}

/// 条件を満たす型の、トレイトの実装
#[derive(Clone)]
pub struct Implementation {
    /// ILで、実装を表す型
    pub witness: Type,
    /// 関連型。トレイトの宣言と同じ順番に並ぶ
    pub assoc: Vec<RRType>,
    /// `witness`に含まれる型の数
    size: usize,
}

/// 1つの型の実装を探す間に、分かったこと
#[derive(Default)]
struct Search<'a> {
    /// 使った`impl`
    used: Vec<Rc<TraitImpl<'a>>>,
    /// 条件が2つ以上ある`impl`の、実装。同じ条件を、何度も調べないようにする
    found: HashMap<String, Implementation>,
}

impl<'a> Program<'a> {
    pub fn find_trait(&self, ty: &Type) -> Option<Rc<TraitDef<'a>>> {
        let tr = self.traits.iter().find(|tr| tr.is(ty))?;
        self.load_std(&tr.path);
        Some(Rc::clone(tr))
    }

    /// ILで、ある型が`of_trait`を実装していることを表すインターフェイス。`args`は、その型と関連型。
    /// 標準ライブラリのトレイトの場合は、プログラムに出力する
    pub fn il_interface(&self, of_trait: &RRType, args: &[RRType]) -> String {
        if let Some(tr) = self.find_trait(&of_trait.get_type()) {
            self.reach_trait(&tr);
        }
        format!("{}{}", of_trait.to_ilstr(), il_type_args(args))
    }

    /// `of_trait`と、その継承元のトレイト
    pub fn with_supertraits(&self, of_trait: &Type) -> Vec<Rc<TraitDef<'a>>> {
        let mut found = self.find_trait(of_trait).into_iter().collect::<Vec<_>>();
        let mut i = 0;
        while let Some(tr) = found.get(i).cloned() {
            for tr in tr
                .supertraits
                .iter()
                .filter_map(|(ty, _)| self.find_trait(&ty.get_type()))
            {
                if !found.iter().any(|other| Rc::ptr_eq(other, &tr)) {
                    found.push(tr);
                }
            }
            i += 1;
        }
        found
    }

    /// 標準ライブラリの`impl`は、トレイトか対象の型と同じモジュールに書いてあるので、トレイトのモジュールを読み込めば、全て見つかる
    pub(super) fn impls_of(&self, of_trait: &Type) -> impl Iterator<Item = &Rc<TraitImpl<'a>>> {
        if let Type::Trait(path, _) = of_trait {
            self.load_std(path);
        }
        self.trait_impls
            .iter()
            .filter(move |im| im.of_trait.is_type(of_trait))
    }

    /// `find_witness`で見つけた実装を表す型`witness`の、`impl`
    pub fn find_impl_of(&self, witness: &Type) -> Option<&Rc<TraitImpl<'a>>> {
        let mut impls = self.trait_impls.iter();
        impls.find(|im| im.own_witness().is_same_definition(witness))
    }

    /// `ty`型の宣言に対して、`#[derive(..)]`を使わずに自分で書いた、`of_trait`の`impl`。特定の型引数だけの場合も含む
    pub fn find_own_impl(&self, ty: &Type, of_trait: StdTrait) -> Option<&Rc<TraitImpl<'a>>> {
        self.trait_impls.iter().find(|im| {
            !im.is_derived
                && im.of_trait.is_type(&of_trait.ty())
                && im.self_ty.get_type().is_same_definition(ty)
        })
    }

    /// `ty`型に当てはまる、`of_trait`の`impl`と、その型引数。条件を満たすかどうかは調べない。
    /// `is_final`は、型推論が終わっているか
    pub(super) fn find_impl(
        &self,
        ty: &Type,
        of_trait: &Type,
        is_final: bool,
    ) -> Option<(&Rc<TraitImpl<'a>>, Vec<Option<RRType>>)> {
        let actual = RRType::new(ty.clone());
        let find = |is_automatic: bool| {
            let mut impls = self
                .impls_of(of_trait)
                .filter(|im| im.is_automatic() == is_automatic);
            impls.find_map(|im| Some((im, im.matches(&actual, is_final)?)))
        };
        find(false)
            .or_else(|| find(true).filter(|_| self.uses_automatic_impl(ty, of_trait, is_final)))
    }

    /// 型ごとの`impl`がない`ty`型に、全ての型に対する`impl`を使うか
    pub(super) fn uses_automatic_impl(&self, ty: &Type, of_trait: &Type, is_final: bool) -> bool {
        match StdTrait::from_type(of_trait) {
            Some(StdTrait::Copy) => match ty {
                Type::Tuple(types) => types.iter().all(|ty| {
                    let ty = ty.get_type();
                    self.is_copy(&ty) || !is_final && self.find_impl(&ty, of_trait, false).is_some()
                }),
                ty => ty.copyable(),
            },
            Some(StdTrait::Clone) => {
                self.is_copy(ty)
                    || !is_final && self.find_impl(ty, &StdTrait::Copy.ty(), false).is_some()
            }
            // `Display`だけを実装している型は、同じ文字列を表示する
            Some(StdTrait::Debug) => {
                self.implements(ty, StdTrait::Display)
                    || !is_final && self.find_impl(ty, &StdTrait::Display.ty(), false).is_some()
            }
            Some(StdTrait::Send) => self.find_local(ty).is_none(),
            // .NETの`enum`は、`impl`がなくても`==`で比較できる
            Some(StdTrait::Eq) => matches!(ty, Type::Enum(Some(_), ..)),
            _ => false,
        }
    }

    /// 自動的な`impl`の代わりに、`im`を書くことができないか。
    /// 組み込みの型のトレイトと、.NETの`enum`の`==`は、言語で決まっている
    pub(super) fn is_fixed(&self, im: &TraitImpl) -> bool {
        let ty = im.self_ty.get_type();
        ty.is_primitive()
            || ty == Type::Unit
            || im.of_trait.is_type(&StdTrait::Eq.ty()) && matches!(ty, Type::Enum(Some(_), ..))
    }

    /// `ty`型が`of_trait`を実装していることを表す、ILでの型。標準ライブラリの`impl`の場合は、プログラムに出力する。
    /// 実装していない場合は、その原因になった条件から順番に返す
    pub fn find_witness(
        &self,
        ty: &Type,
        of_trait: &Type,
    ) -> Result<Implementation, Vec<Unsatisfied>> {
        let mut search = Search::default();
        let found = self.find_witness_within(ty, of_trait, MAX_DEPTH, &mut search)?;
        if found.size > MAX_WITNESS_SIZE {
            return Err(vec![Unsatisfied {
                ty: ty.clone(),
                of_trait: of_trait.clone(),
                reason: Reason::TooDeep,
            }]);
        }
        search.used.iter().for_each(|im| self.reach_impl(im));
        Ok(found)
    }

    /// `ty`型が`of_trait`を実装しているかだけを調べる。実装していない場合は、`find_witness`と同じものを返す
    pub fn check_implemented(&self, ty: &Type, of_trait: &Type) -> Result<(), Vec<Unsatisfied>> {
        self.find_witness_within(ty, of_trait, MAX_DEPTH, &mut Search::default())
            .map(|_| ())
    }

    pub fn implements(&self, ty: &Type, of_trait: StdTrait) -> bool {
        self.check_implemented(ty, &of_trait.ty()).is_ok()
    }

    /// 移動せずに、コピーして使う型か
    pub fn is_copy(&self, ty: &Type) -> bool {
        ty.copyable() || self.implements(ty, StdTrait::Copy)
    }

    /// 型検査とコード生成をしている関数の、型引数の条件から分かる、`ty`型の`of_trait`の実装
    pub(super) fn find_bound(&self, ty: &Type, of_trait: &Type) -> Option<Implementation> {
        let bounds = self.bounds.borrow();
        // トレイトの関数では、最初の条件よりも、関連型の決まっている`where Self: A<O = i32>`を優先する
        let mut bounds = bounds.iter().rev().filter(|bound| bound.ty.is_type(ty));
        bounds.find_map(|bound| {
            let own_trait = bound.of_trait.get_type();
            let is_own = own_trait == *of_trait;
            let is_satisfied = is_own
                || self
                    .with_supertraits(&own_trait)
                    .iter()
                    .any(|tr| tr.is(of_trait));
            is_satisfied.then(|| Implementation {
                witness: Type::Param(bound.witness.clone()),
                // 継承元のトレイトには、関連型はない
                assoc: if is_own {
                    bound.assoc.iter().map(|(_, ty)| ty.clone()).collect()
                } else {
                    vec![]
                },
                size: 1,
            })
        })
    }

    /// `limit`は、条件をたどる深さの上限
    fn find_witness_within(
        &self,
        ty: &Type,
        of_trait: &Type,
        limit: usize,
        search: &mut Search<'a>,
    ) -> Result<Implementation, Vec<Unsatisfied>> {
        if let Some(found) = self.find_bound(ty, of_trait) {
            return Ok(found);
        }
        let unsatisfied = |reason| Unsatisfied {
            ty: ty.clone(),
            of_trait: of_trait.clone(),
            reason,
        };
        if limit == 0 || ty.is_too_large() {
            return Err(vec![unsatisfied(Reason::TooDeep)]);
        }
        let Some((im, mut args)) = self.find_impl(ty, of_trait, true) else {
            return Err(vec![unsatisfied(Reason::NotImplemented)]);
        };
        let key = (im.bounds.len() > 1).then(|| format!("{ty:?}: {of_trait:?}"));
        if let Some(found) = key.as_ref().and_then(|key| search.found.get(key)) {
            return Ok(found.clone());
        }
        search.used.push(Rc::clone(im));
        let mut size = 1;
        let mut witnesses = vec![None; im.bounds.len()];
        let mut visited = vec![false; im.bounds.len()];
        while let Some(i) = im.next_bound(&args, &visited) {
            visited[i] = true;
            let bound = &im.bounds[i];
            let (ty, of_trait) = (
                substitute(&bound.ty, &args).get_type(),
                bound.of_trait.get_type(),
            );
            let found = self
                .find_witness_within(&ty, &of_trait, limit - 1, search)
                .map_err(|mut causes| {
                    causes.push(unsatisfied(Reason::NotImplemented));
                    causes
                })?;
            for ((name, expect), actual) in bound.assoc.iter().zip(&found.assoc) {
                if !bind(&expect.get_type(), actual, &mut args, true) {
                    let reason = Reason::Mismatch {
                        name: name.clone(),
                        expect: substitute(expect, &args),
                        actual: actual.clone(),
                    };
                    return Err(vec![
                        Unsatisfied {
                            ty,
                            of_trait,
                            reason,
                        },
                        unsatisfied(Reason::NotImplemented),
                    ]);
                }
            }
            size = found.size.saturating_add(size);
            witnesses[i] = Some(RRType::new(found.witness));
        }
        size = args
            .iter()
            .flatten()
            .fold(size, |size, ty| size.saturating_add(ty.get_type().size()));
        // 型引数の誤りは、`check_trait_impl`で報告している
        let Some(params) = args.iter().cloned().chain(witnesses).collect() else {
            return Err(vec![unsatisfied(Reason::NotImplemented)]);
        };
        let assoc = self
            .find_trait(of_trait)
            .map(|tr| im.assoc_types(&tr))
            .unwrap_or_default();
        let found = Implementation {
            witness: im.witness(params),
            assoc: assoc.iter().map(|ty| substitute(ty, &args)).collect(),
            size,
        };
        if let Some(key) = key {
            search.found.insert(key, found.clone());
        }
        Ok(found)
    }

    /// `ty`型で使える、トレイトの`name`関数。`scope`は、関数を使う場所
    pub(super) fn find_trait_fns(
        &self,
        ty: &Type,
        name: &str,
        scope: &[String],
        is_method: bool,
    ) -> TraitFns<'a> {
        let find = |tr: &Rc<TraitDef<'a>>| {
            Some((
                Rc::clone(tr),
                tr.find_fn(name)
                    .filter(|func| *ty != Type::Never && (!is_method || !func.is_static))?,
            ))
        };
        // 条件に書いたトレイトは、取り込んでいなくても使える
        let mut usable: Vec<TraitFn> = vec![];
        for bound in self
            .bounds
            .borrow()
            .iter()
            .filter(|bound| bound.ty.is_type(ty))
        {
            for found in self
                .with_supertraits(&bound.of_trait.get_type())
                .iter()
                .filter_map(find)
            {
                if !usable.iter().any(|(tr, _)| Rc::ptr_eq(tr, &found.0)) {
                    usable.push(found);
                }
            }
        }
        if !usable.is_empty() {
            return TraitFns {
                usable,
                ..TraitFns::default()
            };
        }
        let mut found = TraitFns::default();
        for (tr, func) in self.traits.iter().filter_map(find) {
            let of_trait = tr.ty();
            if self.find_impl(ty, &of_trait, false).is_none() {
                continue;
            }
            match (
                self.is_trait_in_scope(&tr, scope),
                self.may_implement(ty, &of_trait),
            ) {
                (true, true) => found.usable.push((tr, func)),
                (false, true) => found.hidden.push(tr),
                (true, false) => found.unsatisfied.push((tr, func)),
                (false, false) => (),
            }
        }
        found
    }

    /// `find_trait_fn`で見つからない場合に、条件を満たしていないことを報告するための、トレイトの`name`関数
    pub fn find_unsatisfied_fn(
        &self,
        ty: &Type,
        name: &str,
        scope: &[String],
        is_method: bool,
    ) -> Option<TraitFn<'a>> {
        let found = self.find_trait_fns(ty, name, scope, is_method);
        found
            .unsatisfied
            .into_iter()
            .next()
            .filter(|_| found.hidden.is_empty())
    }

    /// `ty`型で使える、トレイトの`name`関数。複数ある場合は、エラーの説明を返す
    pub fn find_trait_fn(
        &self,
        ty: &Type,
        name: &str,
        scope: &[String],
        is_method: bool,
    ) -> Result<Option<TraitFn<'a>>, String> {
        let mut usable = self.find_trait_fns(ty, name, scope, is_method).usable;
        if usable.len() > 1 {
            let names = usable
                .iter()
                .map(|(tr, _)| format!("`{}::{name}`", tr.name))
                .collect::<Vec<_>>()
                .join(" and ");
            return Err(format!(
                "`{name}` of `{ty}` is ambiguous: {names} are applicable"
            ));
        }
        Ok(usable.pop())
    }
}
