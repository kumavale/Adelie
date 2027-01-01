//! `dyn Shape`のように、値の型が実行時に決まる型
//!
//! `dyn Shape`も`Shape`を実装しているので、`impl Shape for dyn Shape`があることにして、メソッドの呼び出しなどを、
//! 他の型と同じように扱う

use crate::error::{Code, report_error};
use crate::program::Program;
use crate::program::assoc::AssocItem;
use crate::program::function::Function;
use crate::program::traits::{StdTrait, TraitDef, TraitImpl};
use crate::program::types::{DynTrait, RRType, Type, TypeParam};
use crate::syntax::token::Token;
use std::rc::Rc;

/// プログラムに書いた`dyn Shape`
#[derive(Clone, Debug)]
pub struct UsedDyn<'a> {
    of: DynTrait,
    /// 最初に書いた場所
    token: &'a [Token],
}

impl<'a> Program<'a> {
    /// プログラムに書いた、`dyn`の型`of`を記録する
    pub(in crate::program) fn use_dyn(&self, token: &'a [Token], of: &DynTrait) {
        let mut used = self.dyn_traits.borrow_mut();
        let is_same = |other: &UsedDyn| other.of.is_same_definition(of) && other.of.kind == of.kind;
        if !used.iter().any(is_same) {
            used.push(UsedDyn {
                of: of.clone(),
                token,
            });
        }
    }

    /// `dyn`で使ったトレイトの`impl`を作る。全てのトレイトの関数の型が決まってから、1回だけ呼び出す。
    /// `dyn`では使えないトレイトの場合は、エラーを報告する
    pub fn implement_dyn_traits(&mut self) {
        let used = self.dyn_traits.borrow().clone();
        let mut impls = vec![];
        for UsedDyn { of, token } in used {
            let Some(tr) = self.find_trait(&of.of_trait()) else {
                continue;
            };
            if let Some(reason) = self.dyn_incompatibility(&tr) {
                let at = self.at(token);
                let name = &tr.name;
                let args = if tr.params.is_empty() { "" } else { "<..>" };
                report_error(
                    at,
                    Code::InvalidDyn,
                    &format!("the trait `{name}` cannot be used with `dyn`, because {reason}"),
                );
                at.help(&format!(
                    "use a generic parameter with a bound instead, such as `fn f<T: {name}{args}>(x: T)`"
                ));
                continue;
            }
            impls.extend(self.dyn_impls(&tr, &of, token));
        }
        // 全ての型に対する`impl`よりも優先する
        self.trait_impls.change(|all| {
            all.splice(0..0, impls);
        });
    }

    /// `dyn`の型が、`tr`と、その継承元のトレイトを実装していることを表す`impl`
    fn dyn_impls(
        &self,
        tr: &TraitDef<'a>,
        of: &DynTrait,
        token: &'a [Token],
    ) -> Vec<Rc<TraitImpl<'a>>> {
        let names = (tr.params.iter().map(|param| param.name.clone()))
            .chain(tr.assoc.iter().map(|item| format!("Self::{}", item.name)));
        let generics = names
            .enumerate()
            .map(|(index, name)| TypeParam {
                name,
                index,
                is_method: false,
            })
            .collect::<Vec<_>>();
        let args = (generics.iter())
            .map(|param| RRType::new(Type::Param(param.clone())))
            .collect::<Vec<_>>();
        let of = DynTrait { args, ..of.clone() };
        let assoc = of.assoc_types().map(|(name, ty)| AssocItem {
            name: name.clone(),
            ty: ty.clone(),
            token,
            is_implied: false,
        });
        let assoc = assoc.collect::<Vec<_>>();
        let self_ty = RRType::new(Type::Dyn(Rc::new(of.clone())));
        let traits = self.with_supertraits(&self_ty, &of.of_trait());
        let impls = traits.into_iter().map(|(tr, of_trait)| {
            let own = assoc.iter().filter(|item| tr.has_assoc(&item.name));
            Rc::new(TraitImpl {
                of_trait: RRType::new(of_trait),
                self_ty: self_ty.clone(),
                generics: generics.clone(),
                bounds: vec![],
                assoc: own.cloned().collect(),
                assoc_types: vec![],
                functions: vec![],
                scope: vec![],
                is_derived: false,
                is_dyn: true,
                token,
            })
        });
        impls.collect()
    }

    /// `dyn`で使った、それぞれのトレイト。型引数は、宣言の型引数になる
    pub fn used_dyn_types(&self) -> Vec<Rc<DynTrait>> {
        let mut found: Vec<Rc<DynTrait>> = vec![];
        for im in self.trait_impls.iter().filter(|im| im.is_dyn) {
            if let Type::Dyn(of) = im.self_ty.get_type()
                && !found.iter().any(|other| other.is_same_definition(&of))
            {
                found.push(of);
            }
        }
        found
    }

    /// `dyn`の値に入れた値の関数を呼び出すためのメソッドがある、`of`と、その継承元のトレイト
    pub fn dyn_slots(&self, of: &Rc<DynTrait>) -> Vec<(Rc<TraitDef<'a>>, Type)> {
        let self_ty = RRType::new(Type::Dyn(Rc::clone(of)));
        self.with_supertraits(&self_ty, &of.of_trait())
    }

    /// `dyn`では使えないトレイトの場合は、その理由
    fn dyn_incompatibility(&self, tr: &TraitDef<'a>) -> Option<String> {
        let self_ty = RRType::new(Type::Unknown);
        let traits = self.with_supertraits(&self_ty, &tr.ty());
        traits.iter().find_map(|(found, _)| {
            let reason = if found.is(&StdTrait::Copy.ty()) {
                "a value whose type is not known cannot be copied".to_string()
            } else {
                let mut functions = found.functions.iter().filter(|func| !func.is_final);
                functions.find_map(|func| dyn_incompatible_fn(found, func))?
            };
            Some(if found.name == tr.name && found.path == tr.path {
                reason
            } else {
                format!("it requires `{}`: {reason}", found.name)
            })
        })
    }
}

/// `tr`の`func`を、`dyn`の値から呼び出せない場合は、その理由
fn dyn_incompatible_fn(tr: &TraitDef, func: &Function) -> Option<String> {
    let name = &func.name;
    let is_self =
        |ty: &Type| matches!(ty, Type::Param(param) if param.is_method && param.index == 0);
    let uses_self = |ty: &RRType| ty.with_type(|ty| ty.has(&is_self));
    let params = func.params();
    Some(if func.is_const {
        format!("it has the constant `{name}`")
    } else if func.is_static {
        format!("its function `{name}` does not take `self`")
    } else if func.generics.len() > tr.arity() {
        format!("its function `{name}` has generic parameters")
    } else if func.bounds.len() > 1 {
        format!("its function `{name}` has a bound for `Self`")
    } else if params.iter().any(|param| uses_self(&param.borrow().ty)) {
        format!("its function `{name}` takes another value of `Self`")
    } else if uses_self(&func.rettype) {
        format!("its function `{name}` returns `Self`")
    } else {
        return None;
    })
}
