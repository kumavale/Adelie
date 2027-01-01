//! 型がトレイトを実装していない場合の、エラーの説明

use crate::error::{Fix, Help, Place, list};
use crate::program::Program;
use crate::program::class::ClassKind;
use crate::program::krate::{describe_library, is_same_crate};
use crate::program::member::ITER;
use crate::program::namespace::is_block;
use crate::program::traits::search::{Reason, Unsatisfied};
use crate::program::traits::{StdTrait, TraitDef};
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use std::rc::Rc;

impl<'a> Program<'a> {
    /// トレイトの`name`関数を、`ty`型では使えない場合に、使えるようにする方法
    pub fn suggest_trait(
        &self,
        ty: &Type,
        name: &str,
        scope: &[String],
        is_method: bool,
    ) -> Option<Help> {
        if let Some(tr) = self
            .find_trait_fns(ty, name, scope, is_method)
            .hidden
            .first()
        {
            if tr.path.last().is_some_and(|name| is_block(name)) {
                let message = format!(
                    "it is a function of the trait `{}`, which can be used only in the block where it is written",
                    tr.name
                );
                return Some(message.into());
            }
            let Some(path) = self.import_path(&tr.path, &tr.name, scope) else {
                let message = format!(
                    "it is a function of the trait `{}`, but {} is not written in `adelie.toml`",
                    tr.name,
                    describe_library(&tr.path)
                );
                return Some(message.into());
            };
            return Some(if tr.vis.is_visible_from(scope) {
                let message = format!("the trait must be in scope: `use {path};`");
                Help::new(message, Fix::Import(path))
            } else {
                format!("the trait `{path}` is private").into()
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
            .find_map(|tr| {
                let of_trait = tr.instantiate(&RRType::new(ty.clone()), &[]);
                self.suggest_impl(ty, &of_trait)
            })
    }

    /// 満たしていない条件`causes`を、満たせるようにする方法
    pub fn suggest_cause(&self, causes: &[Unsatisfied]) -> Option<Help> {
        let Unsatisfied {
            ty,
            of_trait,
            reason,
        } = &causes[0];
        match reason {
            Reason::NotImplemented => self.suggest_impl(ty, of_trait),
            Reason::Mismatch {
                name,
                expect,
                actual,
            } => Some(
                format!(
                    "expected the associated type `{name}` of `{ty}` to be `{}`, found `{}`",
                    expect.get_type(),
                    actual.get_type()
                )
                .into(),
            ),
            Reason::TooDeep => {
                // 原因になった条件の型は、とても大きいことがある
                let Unsatisfied { ty, of_trait, .. } = &causes[causes.len() - 1];
                let of_trait = self.shown_trait(ty, of_trait);
                let message = format!(
                    "the implementation of `{of_trait}` for `{ty}` depends on too many other implementations"
                );
                Some(message.into())
            }
        }
    }

    /// `ty`型に、`Copy`を実装できる場合は、その方法
    pub fn suggest_copy_impl(&self, ty: &Type) -> Option<Help> {
        let is_copyable = matches!(ty, Type::Param(_))
            || self
                .struct_fields(ty)
                .unwrap_or_default()
                .iter()
                .all(|field| {
                    !field.borrow().is_indirect && self.is_copy(&field.borrow().ty.get_type())
                })
                // `Copy`と`Drop`は、両方を実装できない
                && !self.implements_drop(ty);
        self.suggest_impl(ty, &StdTrait::Copy.ty())
            .filter(|_| is_copyable)
    }

    /// `ty`型の値を、2回以上使えるようにする方法
    pub fn suggest_copy(&self, ty: &Type) -> Option<Help> {
        let by_copy = self.suggest_copy_impl(ty);
        let by_clone = || {
            self.implements(ty, StdTrait::Clone)
                .then(|| "use `.clone()` to pass a copy of the value".into())
        };
        if matches!(ty, Type::Param(_)) {
            by_clone().or(by_copy)
        } else {
            by_copy.or_else(by_clone)
        }
    }

    /// 調べている場所での、`ty`型が実装する`of_trait`の書き方
    fn usable_name(&self, ty: &Type, of_trait: &Type) -> String {
        let scope = self.current_mod.borrow();
        let hidden = self
            .find_trait(of_trait)
            .filter(|tr| is_std(&tr.path) && !self.is_trait_in_scope(tr, &scope))
            .and_then(|tr| self.import_path(&tr.path, &tr.name, &scope));
        match (hidden, self.shown_trait(ty, of_trait)) {
            (Some(name), Type::Trait(path, _, args)) => Type::Trait(path, name, args).to_string(),
            (_, of_trait) => of_trait.to_string(),
        }
    }

    /// 他のモジュールでは実装できない、標準ライブラリの中だけのトレイトの場合は、実装している型の一覧
    fn types_of_private(&self, of_trait: &Type) -> Option<String> {
        let tr = self.find_trait(of_trait).filter(|tr| is_std(&tr.path))?;
        let module = self.current_mod.borrow();
        let is_visible = |len: usize| {
            self.find_namespace(&tr.path[..len])
                .is_some_and(|ns| ns.borrow().vis.is_visible_from(&module))
        };
        if tr.vis.is_visible_from(&module) && (1..=tr.path.len()).all(is_visible) {
            return None;
        }
        let types = self
            .impls_of(of_trait)
            .map(|im| im.self_ty.get_type())
            .collect::<Vec<_>>();
        (!types.is_empty()).then(|| list(&types, "and"))
    }

    /// 値を順番に取り出すための、`iter`というメソッドがあるか
    fn has_iter(&self, ty: &Type) -> bool {
        let methods = self.find_methods(&RRType::new(ty.clone()), ITER, &[]);
        methods.is_ok_and(|methods| !methods.is_empty())
    }

    /// `ty`型で`of_trait`を使えるようにする方法
    pub fn suggest_impl(&self, ty: &Type, of_trait: &Type) -> Option<Help> {
        if let Some(types) = self.types_of_private(of_trait) {
            return Some(format!("it is implemented only for {types}").into());
        }
        let of_std = StdTrait::from_type(of_trait);
        if of_std == Some(StdTrait::Step) && !matches!(ty, Type::Param(_)) {
            return Some("the ends of the range must be integers or `char`".into());
        }
        if of_std == Some(StdTrait::Send)
            && let Some(help) = self.suggest_send(ty)
        {
            return Some(help.into());
        }
        match ty {
            Type::Vec(_) | Type::Array(..) if of_std == Some(StdTrait::Iterator) => {
                Some("use `.iter()` or `.into_iter()` to get the iterator over the items".into())
            }
            Type::Class(..) if of_std == Some(StdTrait::Iterator) && self.has_iter(ty) => {
                Some("use `.iter()` to get the iterator over the items".into())
            }
            Type::Param(param) => {
                let of_trait = with_literal_types(&self.usable_name(ty, of_trait));
                Some(Help::new(
                    format!("add a bound to the generic parameter: `{ty}: {of_trait}`"),
                    Fix::Bound {
                        param: param.name.clone(),
                        of_trait,
                    },
                ))
            }
            Type::Class(ClassKind::Struct, None, path, name, ..) | Type::Enum(None, path, name)
                if is_same_crate(path, &self.current_mod.borrow())
                    && let Some(of_std) = of_std
                    && (of_std.is_derivable() && of_std != StdTrait::From
                        || self.can_derive_operator(ty, of_std, of_trait)) =>
            {
                let needs_eq = of_std == StdTrait::Ord && !self.implements(ty, StdTrait::Eq);
                let needs_eq = if needs_eq { "Eq, " } else { "" };
                let traits = format!("{needs_eq}{}", of_std.location().1);
                let message = format!("add `#[derive({traits})]` to `{name}`");
                Some(match self.declaration_of(ty) {
                    Some(place) => Help::new(message, Fix::Derive(place, traits)),
                    None => message.into(),
                })
            }
            Type::Class(_, Some(_), ..)
            | Type::Enum(Some(_), ..)
            | Type::Tuple(_)
            | Type::Owned(_)
                if matches!(of_std, Some(StdTrait::Debug | StdTrait::Display)) =>
            {
                Some("convert it to `string` with `.ToString()`".into())
            }
            Type::Class(..)
            | Type::Enum(..)
            | Type::Vec(_)
            | Type::Array(..)
            | Type::Tuple(_)
            | Type::Box(_)
            | Type::Owned(_)
            | Type::Dyn(_)
                if of_std != Some(StdTrait::Copy)
                    && self.can_implement(ty, of_trait, &self.current_mod.borrow()) =>
            {
                let of_trait = self.usable_name(ty, of_trait);
                let header = with_literal_types(&format!("impl {of_trait} for {ty}"));
                Some(format!("implement the trait: `{header} {{ .. }}`").into())
            }
            _ => None,
        }
    }
}

impl Program<'_> {
    /// プログラムの中にある構造体か`enum`の、名前の場所
    fn declaration_of(&self, ty: &Type) -> Option<Place> {
        if let Some(cl) = self.find_class(ty) {
            return cl.borrow().declared_at.clone();
        }
        self.find_enum(ty)?.declared_at.clone()
    }

    /// `struct Meters(f64);`のような`ty`型に、`#[derive(..)]`で演算子のトレイト`of_trait`を実装できるか
    fn can_derive_operator(&self, ty: &Type, of_std: StdTrait, of_trait: &Type) -> bool {
        let Some(cl) = self.find_class(ty) else {
            return false;
        };
        let fields = self.struct_fields(ty).unwrap_or_default();
        let ([inner], true) = (&fields[..], cl.borrow().newtype.is_some()) else {
            return false;
        };
        let inner = inner.borrow().ty.get_type();
        let operand = match of_std {
            StdTrait::Mul | StdTrait::Div => &inner,
            _ => ty,
        };
        let args = of_trait.type_args();
        of_std.is_derivable_for_newtype()
            && (args.first()).is_none_or(|arg| operand.accepts(&arg.get_type()))
            && (self.check_implemented(&inner, &of_std.with_defaults(&inner))).is_ok()
    }
}

/// 型の決まっていないリテラルの型を、プログラムに書ける型に置き換える
pub fn with_literal_types(text: &str) -> String {
    text.replace("{integer}", "i32").replace("{float}", "f64")
}
