//! 型の名前の解決

use crate::error::{Code, Fix, Help, Location, duplicate_name, report_error, type_not_found};
use crate::program::Program;
use crate::program::assoc::AssocItem;
use crate::program::class::LangType;
use crate::program::names::Symbol;
use crate::program::namespace::FOREIGN_MODULE;
use crate::program::resolve::suggest::NameUse;
use crate::program::resolve::{Def, NameKind, ResolveError, wrong_arity};
use crate::program::traits::{StdTrait, TraitDef};
use crate::program::types::{DynTrait, FnKind, MUT_REF_USAGE, RRType, RefKind, Type};
use crate::syntax::ast::Path as ItemPath;
use crate::syntax::token::Token;
use std::rc::Rc;

/// 名前で指定した型。後から定義される場合もあるので、解析が終わってから、名前が示す型に置き換える
#[derive(Clone, Debug)]
pub struct NamedType<'a> {
    pub ty: RRType,
    /// 型ではなく、`T: Show`などの条件に書いたトレイトの場合は、それを実装する型
    pub implementor: Option<RRType>,
    pub path: ItemPath,
    /// `Vec<T>`の`T`。型引数を書いていない場合は空になる
    pub args: Vec<RRType>,
    /// `Iterator<Item = i32>`の`Item = i32`
    pub assoc: Vec<AssocItem<'a>>,
    /// 式の中の型のように、型引数を省略した場合は推論するか
    pub is_inferred: bool,
    /// `dyn Shape`に書いたトレイトの場合は、`+ Send`の有無
    pub dyn_kind: Option<FnKind>,
    pub token: &'a [Token],
}

impl<'a> Program<'a> {
    /// 名前で指定した型を、名前が指す型に置き換える
    pub fn resolve_type(&self, named_type: &NamedType<'a>) {
        self.find_named_type(named_type);
        // `impl`の対象の型のこともある
        self.trait_impls.forget();
    }

    fn find_named_type(
        &self,
        NamedType {
            ty,
            implementor,
            path,
            args,
            assoc,
            is_inferred,
            dyn_kind,
            token,
        }: &NamedType<'a>,
    ) {
        let at = self.at(token);
        let def = self.resolve(path, NameKind::Type);
        let check_args = |args: &[RRType]| {
            if args.iter().any(|arg| arg.get_type().is_mut_ref()) {
                report_error(
                    at,
                    Code::InvalidMutReference,
                    &format!(
                        "cannot use a `&mut` reference as a generic argument of `{}`",
                        path.name()
                    ),
                );
                at.help(MUT_REF_USAGE);
            }
        };
        if implementor.is_some() || dyn_kind.is_some() {
            let Some(tr) = self.named_trait(at, path, def) else {
                return;
            };
            let expect = tr.arities();
            if !expect.contains(&args.len()) {
                return wrong_arity(path.name(), &expect, args.len()).report(at);
            }
            if let Some(implementor) = implementor {
                ty.set_type(tr.instantiate(implementor, args));
            }
            check_args(args);
            self.check_assoc_items(&tr, assoc);
            if let Some(kind) = dyn_kind
                && let Some(of) = self.dyn_trait(at, &tr, args, assoc, *kind)
            {
                self.use_dyn(token, &of);
                ty.set_type(Type::Dyn(Rc::new(of)));
            }
            return;
        }
        let mut args = args.clone();
        if let Ok(def) = &def {
            let expect = def.arities();
            if let [expect] = expect[..]
                && *is_inferred
                && args.is_empty()
            {
                args.resize_with(expect, || RRType::new(Type::Unknown));
            }
            if !expect.contains(&args.len()) {
                return wrong_arity(path.name(), &expect, args.len()).report(at);
            }
        }
        let is_foreign_item = path.scope.iter().any(|name| name == FOREIGN_MODULE);
        let set_type = |found: Type| {
            ty.set_type(if is_foreign_item {
                found.into_foreign_arg()
            } else {
                found.into_owned()
            });
        };
        match def {
            Ok(Def::Class(cl)) => {
                let lang = cl.borrow().lang;
                let found = match lang {
                    Some(lang) => lang.ty(args[0].clone()),
                    None => cl.borrow().ty().instantiate(&args),
                };
                if lang == Some(LangType::Box)
                    && let boxed @ Type::Dyn(_) = args[0].get_type()
                {
                    let message = format!("a `Box` is not needed for `{boxed}`");
                    report_error(at, Code::OtherLanguageSyntax, &message);
                    at.help(&format!(
                        "write only `{boxed}`, because its values are already stored on the heap"
                    ));
                }
                if lang == Some(LangType::Shared) {
                    self.check_shared(at, &args[0].get_type());
                    // 所有していない型を、所有する型に戻さない
                    ty.set_type(found);
                } else {
                    set_type(found);
                }
                check_args(&args);
                self.check_foreign_args(at, &ty.get_type());
            }
            Ok(Def::Enum(ed)) => ty.set_type(ed.ty()),
            Ok(Def::Alias(alias)) => {
                self.resolve_alias(&alias);
                // 別名が表す型は、所有するかが既に決まっている
                let found = alias.instantiate(Some(&args));
                check_args(&args);
                if found.is_too_large() {
                    return report_error(
                        at,
                        Code::LimitExceeded,
                        &format!("the type `{}` is too large", path.name()),
                    );
                }
                ty.set_type(if is_foreign_item {
                    found.into_foreign_arg()
                } else {
                    found
                });
                self.check_foreign_args(at, &ty.get_type());
            }
            Ok(Def::LibraryType(types)) => {
                let library_ty = types
                    .into_iter()
                    .find(|ty| ty.arity() == args.len())
                    .unwrap();
                set_type(library_ty.instantiate(&args));
                check_args(&args);
                self.check_foreign_args(at, &ty.get_type());
            }
            Ok(Def::Trait(tr)) => {
                report_error(
                    at,
                    Code::WrongKindOfName,
                    &format!("expected type, found trait `{}`", tr.name),
                );
                at.help(&format!(
                    "use a generic parameter with a bound, such as `fn f<T: {0}>(x: T)`, or write `dyn {0}` for values whose types are decided at runtime",
                    tr.name
                ));
            }
            Ok(_) => report_error(
                at,
                Code::WrongKindOfName,
                &format!("expected type, found module `{}`", path.segments.join("::")),
            ),
            // 名前がない場合は、構文エラーを報告している
            Err(_) if path.name().is_empty() => (),
            // `E::A { .. }`のような`enum`の値は、型検査で調べる
            Err(_)
                if *is_inferred
                    && matches!(
                        self.find_def(path, NameKind::Value),
                        Ok(Def::Constructor(..) | Def::Variant(..))
                    ) => {}
            Err(e) => e.report(
                at,
                |at, _| type_not_found(at, path.name()),
                || {
                    // `E::A { .. }`のような`enum`の値のこともある
                    let usage = if *is_inferred {
                        NameUse::Pattern
                    } else {
                        NameUse::Type
                    };
                    self.suggest_name(path, usage)
                },
            ),
        }
    }

    /// 条件か`dyn`に書いた、`path`のトレイト。トレイトではない場合は、エラーを報告する
    fn named_trait(
        &self,
        at: Location,
        path: &ItemPath,
        def: Result<Def<'a>, ResolveError>,
    ) -> Option<Rc<TraitDef<'a>>> {
        match def {
            Ok(Def::Trait(tr)) => return Some(tr),
            Ok(def) => report_error(
                at,
                Code::WrongKindOfName,
                &format!(
                    "expected a trait, found {} `{}`",
                    def.kind_name(),
                    path.name()
                ),
            ),
            Err(_) if path.name().is_empty() => (),
            Err(mut e) => {
                // .NETの型は、トレイトとしては使えない
                let is_foreign = |help: &mut Help| {
                    let library = self.loaded_library();
                    let found = library.map_or(vec![], |library| library.suggest(path.name()));
                    (help.fixes.iter())
                        .any(|fix| matches!(fix, Fix::Import(path) if found.contains(path)))
                };
                e.help.take_if(is_foreign);
                let message = format!("cannot find the trait `{}` in this scope", path.name());
                e.report(
                    at,
                    |at, _| report_error(at, Code::NameNotFound, &message),
                    || self.suggest_name(path, NameUse::Trait),
                );
                if let Some(name) = path.name().strip_suffix("Assign")
                    && StdTrait::from_name(name).is_some_and(StdTrait::is_operator)
                    && self.traits.iter().all(|tr| tr.name != path.name())
                {
                    at.help(&format!(
                        "implement `std::ops::{name}` instead: it is also used for the assignment"
                    ));
                }
            }
        }
        None
    }

    /// `dyn Iterator<Item = i32>`の、トレイトの型引数と関連型を調べる。書いていないものがある場合は、エラーを報告する
    fn dyn_trait(
        &self,
        at: Location,
        tr: &TraitDef,
        args: &[RRType],
        assoc: &[AssocItem],
        kind: FnKind,
    ) -> Option<DynTrait> {
        let is_self = |ty: &Type| matches!(ty, Type::Param(param) if param.index == 0);
        let omitted = tr.params[args.len()..].iter();
        let uses_self = |default: &RRType| default.with_type(|ty| ty.has(&is_self));
        if let Some(param) = omitted
            .clone()
            .find(|param| param.default.as_ref().is_some_and(uses_self))
        {
            let message = format!(
                "the generic parameter `{}` of `dyn {}` must be written, because it is based on `Self` by default",
                param.name, tr.name
            );
            report_error(at, Code::InvalidDyn, &message);
            return None;
        }
        let Type::Trait(path, name, mut args) = tr.instantiate(&RRType::new(Type::Unknown), args)
        else {
            unreachable!()
        };
        for expect in &tr.assoc {
            let found = assoc.iter().find(|item| item.name == expect.name);
            let Some(found) = found else {
                let message = format!(
                    "the associated type `{}` of `dyn {}` is not specified",
                    expect.name, tr.name
                );
                report_error(at, Code::InvalidDyn, &message);
                at.help(&format!(
                    "write it after the name, such as `dyn {}<{} = i32>`",
                    tr.name, expect.name
                ));
                return None;
            };
            args.push(found.ty.clone());
        }
        Some(DynTrait {
            kind,
            path,
            name,
            args,
            assoc: tr.assoc.iter().map(|item| item.name.clone()).collect(),
        })
    }

    /// `ty`に、`Nullable<&T>`のように、参照を入れる.NETの型があれば、エラーにする
    fn check_foreign_args(&self, at: Location, ty: &Type) {
        let is_shared = |arg: &RRType| {
            let referred = arg.get_type().referred();
            referred.is_some_and(|(kind, _)| kind == RefKind::Shared)
        };
        if let Type::Class(_, Some(_), .., args) = ty
            && args.iter().any(is_shared)
        {
            let name = ty.to_string();
            let name = name.split('<').next().unwrap_or(&name);
            let message = format!(
                "cannot use a reference as a generic argument of `{name}`, because it is a .NET type"
            );
            return report_error(at, Code::InvalidGenericArg, &message);
        }
        for ty in ty.contents() {
            self.check_foreign_args(at, &ty.get_type());
        }
    }

    /// `Shared<T>`の`T`が、`System.IDisposable`を実装しているクラスかを調べる
    pub fn check_shared(&self, at: Location, ty: &Type) {
        if matches!(ty, Type::Owned(_) | Type::Unknown | Type::RRIdent(_)) {
            return;
        }
        report_error(
            at,
            Code::InvalidShared,
            &format!(
                "`{ty}` cannot be used in `Shared`, because it is not a .NET class that implements `IDisposable`"
            ),
        );
        if matches!(ty, Type::Class(_, Some(_), ..)) {
            at.help(&format!("write `{ty}` instead"));
        }
    }

    /// 条件に書いた`Iterator<Item = i32>`の、`Item = i32`が正しいかを調べる
    fn check_assoc_items(&self, tr: &TraitDef, assoc: &[AssocItem]) {
        for (i, item) in assoc.iter().enumerate() {
            let at = self.at(item.token);
            self.note(item.token, &item.name, || {
                Symbol::AssocType(tr.ty(), item.name.clone())
            });
            if !tr.has_assoc(&item.name) {
                report_error(
                    at,
                    Code::WrongTraitItem,
                    &format!(
                        "`{}` is not an associated type of the trait `{}`",
                        item.name, tr.name
                    ),
                );
            } else if assoc[..i].iter().any(|other| other.name == item.name) {
                duplicate_name(at, &item.name);
            } else if item.ty.get_type().is_mut_ref() {
                report_error(
                    at,
                    Code::InvalidMutReference,
                    &format!(
                        "cannot use a `&mut` reference as the associated type `{}`",
                        item.name
                    ),
                );
                at.help(MUT_REF_USAGE);
            }
        }
    }
}
