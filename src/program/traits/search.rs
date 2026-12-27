//! 型が、トレイトを実装しているかを調べる

use crate::analysis::typing::infer::type_inference_both;
use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::il_types::il_type_args;
use crate::program::traits::{StdTrait, TraitDef, TraitFn, TraitImpl, bind, substitute};
use crate::program::types::{Float, Numeric, RRType, Type};
use crate::standard::is_std;
use std::rc::Rc;

/// 条件をたどる回数の上限
const MAX_DEPTH: usize = 32;

/// 使える関数と、トレイトを取り込んでいないので使えない関数
struct TraitFns<'a> {
    usable: Vec<TraitFn<'a>>,
    hidden: Vec<Rc<TraitDef<'a>>>,
}

/// 満たしていない条件
pub struct Unsatisfied {
    pub ty: Type,
    pub of_trait: Type,
    /// トレイトを実装しているが、関連型が違う場合の、その名前と、期待した型と、実際の型
    pub mismatch: Option<(String, Type, Type)>,
}

/// 条件を満たす型の、トレイトの実装
pub struct Implementation {
    /// ILで、実装を表す型
    pub witness: Type,
    /// 関連型。トレイトの宣言と同じ順番に並ぶ
    pub assoc: Vec<RRType>,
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
    fn impls_of(&self, of_trait: &Type) -> impl Iterator<Item = &Rc<TraitImpl<'a>>> {
        if let Type::Trait(path, _) = of_trait {
            self.load_std(path);
        }
        self.trait_impls
            .iter()
            .filter(move |im| im.of_trait.is_type(of_trait))
    }

    /// `ty`型に当てはまる、`of_trait`の`impl`と、その型引数。条件を満たすかどうかは調べない。
    /// `is_final`は、型推論が終わっているか
    fn find_impl(
        &self,
        ty: &Type,
        of_trait: &Type,
        is_final: bool,
    ) -> Option<(&Rc<TraitImpl<'a>>, Vec<Option<RRType>>)> {
        let find = |is_automatic: bool| {
            let mut impls = self
                .impls_of(of_trait)
                .filter(|im| im.is_automatic() == is_automatic);
            impls.find_map(|im| Some((im, im.matches(ty, is_final)?)))
        };
        find(false)
            .or_else(|| find(true).filter(|_| self.uses_automatic_impl(ty, of_trait, is_final)))
    }

    /// 型ごとの`impl`がない`ty`型に、全ての型に対する`impl`を使うか
    fn uses_automatic_impl(&self, ty: &Type, of_trait: &Type, is_final: bool) -> bool {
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
        let mut used = vec![];
        let found = self.find_witness_within(ty, of_trait, MAX_DEPTH, &mut used)?;
        used.iter().for_each(|im| self.reach_impl(im));
        Ok(found)
    }

    /// `ty`型が`of_trait`を実装しているかだけを調べる。実装していない場合は、`find_witness`と同じものを返す
    pub fn check_implemented(&self, ty: &Type, of_trait: &Type) -> Result<(), Vec<Unsatisfied>> {
        self.find_witness_within(ty, of_trait, MAX_DEPTH, &mut vec![])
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
    fn find_bound(&self, ty: &Type, of_trait: &Type) -> Option<Implementation> {
        let bounds = self.bounds.borrow();
        let mut bounds = bounds.iter().filter(|bound| bound.ty.is_type(ty));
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
            })
        })
    }

    /// `limit`は、条件をたどる回数の上限。`used`に、使った`impl`を加える
    fn find_witness_within(
        &self,
        ty: &Type,
        of_trait: &Type,
        limit: usize,
        used: &mut Vec<Rc<TraitImpl<'a>>>,
    ) -> Result<Implementation, Vec<Unsatisfied>> {
        if let Some(found) = self.find_bound(ty, of_trait) {
            return Ok(found);
        }
        let unsatisfied = || Unsatisfied {
            ty: ty.clone(),
            of_trait: of_trait.clone(),
            mismatch: None,
        };
        let found = self.find_impl(ty, of_trait, true);
        let Some((im, mut args)) = found.filter(|_| limit > 0) else {
            return Err(vec![unsatisfied()]);
        };
        used.push(Rc::clone(im));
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
                .find_witness_within(&ty, &of_trait, limit - 1, used)
                .map_err(|mut causes| {
                    causes.push(unsatisfied());
                    causes
                })?;
            for ((name, expect), actual) in bound.assoc.iter().zip(&found.assoc) {
                if !bind(&expect.get_type(), actual, &mut args, true) {
                    let mismatch = Some((
                        name.clone(),
                        substitute(expect, &args).get_type(),
                        actual.get_type(),
                    ));
                    return Err(vec![
                        Unsatisfied {
                            ty,
                            of_trait,
                            mismatch,
                        },
                        unsatisfied(),
                    ]);
                }
            }
            witnesses[i] = Some(RRType::new(found.witness));
        }
        // 型引数の誤りは、`check_trait_impl`で報告している
        let Some(params) = args.iter().cloned().chain(witnesses).collect() else {
            return Err(vec![unsatisfied()]);
        };
        let assoc = self
            .find_trait(of_trait)
            .map(|tr| im.assoc_types(&tr))
            .unwrap_or_default();
        Ok(Implementation {
            witness: im.witness(params),
            assoc: assoc.iter().map(|ty| substitute(ty, &args)).collect(),
        })
    }

    /// `ty`型の`of_trait`の関連型を、型推論が終わる前に調べる。まだ分からない部分は`Type::Unknown`になる。
    /// 実装しているかどうかが分からない場合は`None`
    pub fn infer_assoc_types(&self, ty: &Type, of_trait: &Type) -> Option<Vec<RRType>> {
        self.infer_assoc_types_within(ty, of_trait, MAX_DEPTH)
    }

    fn infer_assoc_types_within(
        &self,
        ty: &Type,
        of_trait: &Type,
        limit: usize,
    ) -> Option<Vec<RRType>> {
        if limit == 0 || matches!(ty, Type::Unknown | Type::Never) {
            return None;
        }
        if let Some(found) = self.find_bound(ty, of_trait) {
            return Some(found.assoc);
        }
        let (im, mut args) = self.find_impl(ty, of_trait, false)?;
        let mut visited = im
            .bounds
            .iter()
            .map(|bound| bound.assoc.is_empty())
            .collect::<Vec<_>>();
        while let Some(i) = im.next_bound(&args, &visited) {
            visited[i] = true;
            let bound = &im.bounds[i];
            let found = self.infer_assoc_types_within(
                &substitute(&bound.ty, &args).get_type(),
                &bound.of_trait.get_type(),
                limit - 1,
            );
            for ((_, expect), actual) in bound.assoc.iter().zip(found.unwrap_or_default()) {
                bind(&expect.get_type(), &actual, &mut args, false);
                type_inference_both(self, &substitute(expect, &args), &actual);
            }
        }
        Some(
            im.assoc_types(&*self.find_trait(of_trait)?)
                .iter()
                .map(|ty| substitute(ty, &args))
                .collect(),
        )
    }

    /// 型の決まっていない数値リテラルの、メソッドを呼び出せる型。`i32`や`f64`のように、決めなくてもよい場合は`None`
    pub fn literal_type(&self, ty: &Type, of_trait: &Type) -> Option<Type> {
        let others = match ty {
            Type::Numeric(Numeric::Integer) => Numeric::ALL.map(Type::Numeric).to_vec(),
            Type::Float(Float::F) => vec![Type::Float(Float::F32)],
            _ => return None,
        };
        let is_implemented = |ty: &Type| self.find_impl(ty, of_trait, true).is_some();
        if is_implemented(ty) {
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

    /// `ty`型で使える、トレイトの`name`関数。`scope`は、関数を使う場所
    fn find_trait_fns(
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
                hidden: vec![],
            };
        }
        let is_implemented = |tr: &TraitDef| self.find_impl(ty, &tr.ty(), false).is_some();
        let found = self
            .traits
            .iter()
            .filter_map(find)
            .filter(|(tr, _)| is_implemented(tr));
        let (usable, hidden): (Vec<_>, Vec<_>) =
            found.partition(|(tr, _)| self.is_trait_in_scope(tr, scope));
        TraitFns {
            usable,
            hidden: hidden.into_iter().map(|(tr, _)| tr).collect(),
        }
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

    /// トレイトの`name`関数を、`ty`型では使えない場合に、使えるようにする方法
    pub fn suggest_trait(
        &self,
        ty: &Type,
        name: &str,
        scope: &[String],
        is_method: bool,
    ) -> Option<String> {
        if let Some(tr) = self
            .find_trait_fns(ty, name, scope, is_method)
            .hidden
            .first()
        {
            let path = tr.import_path();
            return Some(if tr.vis.is_visible_from(scope) {
                format!("the trait must be in scope: `use {path};`")
            } else {
                format!("the trait `{path}` is private")
            });
        }
        let is_known = |tr: &&Rc<TraitDef>| {
            tr.find_fn(name)
                .is_some_and(|func| !is_method || !func.is_static)
                && tr.vis.is_visible_from(scope)
        };
        // 自分で定義したトレイトの場合は、同じ名前の関数があるだけで、関係がないこともある
        let is_suggested = |tr: &&Rc<TraitDef>| matches!(ty, Type::Param(_)) || is_std(&tr.path);
        self.traits
            .iter()
            .filter(is_known)
            .filter(is_suggested)
            .find_map(|tr| self.suggest_impl(ty, &tr.ty()))
    }

    /// 満たしていない条件`causes`を、満たせるようにする方法
    pub fn suggest_cause(&self, causes: &[Unsatisfied]) -> Option<String> {
        let Unsatisfied {
            ty,
            of_trait,
            mismatch,
        } = &causes[0];
        match mismatch {
            Some((name, expect, actual)) => Some(format!(
                "expected the associated type `{name}` of `{ty}` to be `{expect}`, found `{actual}`"
            )),
            None => self.suggest_impl(ty, of_trait),
        }
    }

    /// `ty`型の値を、2回以上使えるようにする方法
    pub fn suggest_copy(&self, ty: &Type) -> Option<String> {
        let is_param = matches!(ty, Type::Param(_));
        let is_copyable = is_param
            || self
                .struct_fields(ty)
                .unwrap_or_default()
                .iter()
                .all(|field| self.is_copy(&field.borrow().ty.get_type()));
        let by_copy = self
            .suggest_impl(ty, &StdTrait::Copy.ty())
            .filter(|_| is_copyable);
        let by_clone = || {
            self.implements(ty, StdTrait::Clone)
                .then(|| "use `.clone()` to pass a copy of the value".to_string())
        };
        if is_param {
            by_clone().or(by_copy)
        } else {
            by_copy.or_else(by_clone)
        }
    }

    /// 調べている場所での、`of_trait`の書き方
    fn usable_name(&self, of_trait: &Type) -> String {
        let hidden = self.find_trait(of_trait).filter(|tr| {
            is_std(&tr.path) && !self.is_trait_in_scope(tr, &self.current_mod.borrow())
        });
        hidden.map_or_else(|| of_trait.to_string(), |tr| tr.import_path())
    }

    /// `ty`型で`of_trait`を使えるようにする方法
    pub fn suggest_impl(&self, ty: &Type, of_trait: &Type) -> Option<String> {
        let of_std = StdTrait::from_type(of_trait);
        if of_std == Some(StdTrait::Step) && !matches!(ty, Type::Param(_)) {
            return Some("the ends of the range must be integers or `char`".to_string());
        }
        match ty {
            Type::Vec(_) | Type::Array(..) if of_std == Some(StdTrait::Iterator) => Some(
                "use `.iter()` or `.into_iter()` to get the iterator over the items".to_string(),
            ),
            Type::Param(_) => Some(format!(
                "add a bound to the generic parameter: `{ty}: {}`",
                self.usable_name(of_trait)
            )),
            Type::Class(ClassKind::Struct, None, path, name, ..) | Type::Enum(None, path, name)
                if !is_std(path) && of_std.is_some_and(StdTrait::is_derivable) =>
            {
                let needs_eq = of_std == Some(StdTrait::Ord) && !self.implements(ty, StdTrait::Eq);
                Some(format!(
                    "add `#[derive({}{of_trait})]` to `{name}`",
                    if needs_eq { "Eq, " } else { "" }
                ))
            }
            Type::Class(_, Some(_), ..)
            | Type::Enum(Some(_), ..)
            | Type::Tuple(_)
            | Type::Owned(_)
                if of_std == Some(StdTrait::Display) =>
            {
                Some("convert it to `string` with `.ToString()`".to_string())
            }
            Type::Class(..)
            | Type::Enum(..)
            | Type::Vec(_)
            | Type::Array(..)
            | Type::Tuple(_)
            | Type::Box(_)
            | Type::Owned(_)
                if of_std != Some(StdTrait::Copy) =>
            {
                let ty = ty
                    .to_string()
                    .replace("{integer}", "i32")
                    .replace("{float}", "f64");
                Some(format!(
                    "implement the trait: `impl {} for {ty} {{ .. }}`",
                    self.usable_name(of_trait)
                ))
            }
            _ => None,
        }
    }
}
