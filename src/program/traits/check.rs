//! トレイトの実装が、宣言に合っているかを調べる

use crate::error::{Code, duplicate_name, report_error};
use crate::program::Program;
use crate::program::assoc::AssocItem;
use crate::program::class::ClassKind;
use crate::program::function::Function;
use crate::program::krate::{describe_library, is_same_crate};
use crate::program::object::FindSymbol;
use crate::program::traits::search::Unsatisfied;
use crate::program::traits::send::describe_unsent;
use crate::program::traits::{Bound, StdTrait, TraitDef, TraitImpl, bind, interface_head};
use crate::program::types::{MUT_REF_USAGE, RRType, Type};
use crate::standard::is_std;
use std::rc::Rc;

impl<'a> Program<'a> {
    /// トレイトと、その`impl`が正しいかを調べる。型の名前の誤りは、既に報告している。
    /// 標準ライブラリのものは、テストで調べているので、毎回は調べない
    pub fn check_traits(&self, of_std: bool) {
        for tr in self.traits.iter().filter(|tr| is_std(&tr.path) == of_std) {
            for (ty, token) in &tr.supertraits {
                if self.is_own_supertrait(tr, &ty.get_type()) {
                    report_error(
                        self.at(token),
                        Code::CyclicSupertraits,
                        &format!("the trait `{}` is a supertrait of itself", tr.name),
                    );
                }
            }
        }
        if self.errors.borrow().any_deny() {
            return;
        }
        for im in self
            .trait_impls
            .iter()
            .filter(|im| is_std(&im.scope) == of_std && !im.is_dyn)
        {
            let of_trait = im.of_trait.get_type();
            let self_ty = im.self_ty.get_type();
            let tr = self.find_trait(&of_trait).unwrap();
            let others = match &self_ty {
                Type::Param(_) => self.trait_impls.of_trait(&of_trait).collect(),
                ty => self.trait_impls.of_type(ty, &of_trait),
            };
            let mut earlier = others
                .into_iter()
                .take_while(|other| !Rc::ptr_eq(other, im));
            let is_conflicting = |other: &&Rc<TraitImpl>| {
                !im.is_automatic()
                    && (!other.is_automatic() || !of_std && self.is_fixed(im))
                    // 全ての型に対する`impl`は、`dyn Shape`には使わない
                    && !(other.is_dyn && matches!(self_ty, Type::Param(_)))
                    && other.overlaps(im)
            };
            if let Some(other) = earlier.find(is_conflicting) {
                let (ty, other_ty) = (self_ty, other.self_ty.get_type());
                let of_trait = self.shown_trait(&ty, &of_trait);
                let other_trait = self.shown_trait(&other_ty, &other.of_trait.get_type());
                report_error(
                    self.at(im.token),
                    Code::ConflictingImpls,
                    &format!("conflicting implementations of the trait `{of_trait}` for `{ty}`"),
                );
                if other.is_dyn {
                    self.at(im.token)
                        .help(&format!("`{ty}` always implements the trait"));
                } else if tr.is(&StdTrait::From.ty()) && ty == Type::String {
                    self.at(im.token).help(
                        "implement `Display` instead: every type that implements it can be converted to `string`",
                    );
                } else if !is_same_crate(&other.scope, &im.scope) {
                    let library = describe_library(&other.scope);
                    let help = if of_trait == other_trait && ty == other_ty || is_std(&other.scope)
                    {
                        format!("it is implemented in {library}")
                    } else {
                        format!("`{other_trait}` is implemented for `{other_ty}` in {library}")
                    };
                    self.at(im.token).help(&help);
                } else if tr.is(&StdTrait::From.ty()) && other.is_derived && im.is_derived {
                    self.at(im.token).help(
                        "several values of the enum have a field of this type, so implement `From` without `derive` for the one to use",
                    );
                } else if other.is_derived && !im.is_derived {
                    self.at(im.token).help(&format!(
                        "it is also implemented by `#[derive({of_trait})]`"
                    ));
                } else if of_trait != other_trait {
                    self.at(im.token).help(&format!(
                        "`{other_trait}` is also implemented for `{other_ty}`"
                    ));
                } else if ty != other_ty {
                    self.at(im.token)
                        .help(&format!("it is also implemented for `{other_ty}`"));
                }
                continue;
            }
            self.check_trait_impl(im, &tr);
        }
    }

    fn check_trait_impl(&self, im: &TraitImpl<'a>, tr: &TraitDef<'a>) {
        let at = self.at(im.token);
        let self_ty = im.self_ty.get_type();
        if matches!(self_ty, Type::Ptr(..)) && !is_std(&im.scope) {
            return report_error(
                at,
                Code::CannotImplement,
                &format!("cannot implement a trait for the reference `{self_ty}`"),
            );
        }
        if let Some(of_trait) = StdTrait::from_type(&tr.ty())
            && of_trait.is_operator()
            && self_ty.has_builtin_operator(of_trait)
            && !is_std(&im.scope)
        {
            let operator = of_trait.operator();
            report_error(
                at,
                Code::CannotImplement,
                &format!("cannot change the meaning of `{operator}` of `{self_ty}`"),
            );
            return at.help(
                "implement the trait for the type of the other value, and write that value on the left of the operator",
            );
        }
        self.current_mod.replace(im.scope.clone());
        if !is_std(&im.scope) && !self.check_owner(im, tr) {
            return;
        }
        let of_std = StdTrait::from_type(&tr.ty());
        if matches!(of_std, Some(StdTrait::Index | StdTrait::IndexMut))
            && self.has_builtin_index(&self_ty)
            && !is_std(&im.scope)
        {
            return report_error(
                at,
                Code::CannotImplement,
                &format!("cannot change the meaning of `[ ]` of `{self_ty}`"),
            );
        }
        // 対象の型か、トレイトの型引数か、`I: Iterator<Item = T>`のような条件から決まる型引数
        let mut args = vec![None; im.generics.len()];
        let of_trait = im.of_trait.get_type();
        for ty in interface_head(&im.self_ty, &of_trait) {
            bind(&ty.get_type(), &ty, &mut args, true);
        }
        let mut visited = vec![false; im.bounds.len()];
        while let Some(i) = im.next_bound(&args, &visited) {
            visited[i] = true;
            im.bounds[i]
                .assoc
                .iter()
                .for_each(|(_, ty)| _ = bind(&ty.get_type(), ty, &mut args, true));
        }
        if let Some((param, _)) = im.generics.iter().zip(&args).find(|(_, arg)| arg.is_none()) {
            let name = &param.name;
            return report_error(
                at,
                Code::UnusedTypeParam,
                &if tr.params.is_empty() {
                    format!("the generic parameter `{name}` is not used in `{self_ty}`")
                } else {
                    format!(
                        "the generic parameter `{name}` is used in neither `{of_trait}` nor `{self_ty}`"
                    )
                },
            );
        }
        let missing = tr
            .functions
            .iter()
            .filter(|func| !func.has_body && im.functions.find(&func.name).is_none());
        let missing = missing
            .map(|func| format!("`{}`", func.name))
            .collect::<Vec<_>>()
            .join(", ");
        if !missing.is_empty() {
            report_error(
                at,
                Code::MissingTraitItems,
                &format!(
                    "not all functions of the trait `{}` are implemented, missing: {missing}",
                    tr.name
                ),
            );
        }
        let trait_args = self.impl_trait_args(im, tr);
        // 継承元のトレイトを実装していないことは、後で報告する
        let has_assoc_types = self.check_assoc_types(im, tr)
            && !(trait_args.iter()).any(|ty| ty.is_type(&Type::Unknown));
        for (i, func) in im.functions.iter().enumerate() {
            let at = self.at(func.token);
            let Some(expect) = tr.find_fn(&func.name) else {
                report_error(
                    at,
                    Code::WrongTraitItem,
                    &format!(
                        "`{}` is not a function of the trait `{}`",
                        func.name, tr.name
                    ),
                );
                continue;
            };
            if im.functions[..i]
                .iter()
                .any(|other| other.name == func.name)
            {
                duplicate_name(at, &func.name);
            }
            if expect.is_final {
                report_error(
                    at,
                    Code::WrongTraitItem,
                    &format!(
                        "`{}` of the trait `{}` cannot be overridden",
                        func.name, tr.name
                    ),
                );
                continue;
            }
            if has_assoc_types {
                self.check_signature(tr, &expect, func, &trait_args);
            }
        }
        self.bounds.replace(im.bounds.clone());
        for (ty, _) in &tr.supertraits {
            let ty = ty.map_params(&|param| trait_args.get(param.index).cloned());
            let ty = ty.get_type();
            if let Err(causes) = self.check_implemented(&self_ty, &ty) {
                let Unsatisfied {
                    ty: cause,
                    of_trait,
                    ..
                } = &causes[0];
                let of_trait = self.shown_trait(cause, of_trait);
                let ty = self.shown_trait(&self_ty, &ty);
                report_error(
                    at,
                    Code::TraitNotImplemented,
                    &format!("the trait `{of_trait}` is not implemented for `{cause}`"),
                );
                let advice = if im.is_derived && causes.len() == 1 {
                    format!(": `#[derive({ty}, {})]`", tr.name)
                } else {
                    String::new()
                };
                at.help(&format!(
                    "it is required, because `{ty}` is a supertrait of `{}`{advice}",
                    tr.name
                ));
            }
        }
        // `From`は、フィールドの型から作るだけなので、条件はない
        if im.is_derived && !tr.is(&StdTrait::From.ty())
            || tr.is(&StdTrait::Copy.ty()) && !im.is_automatic()
        {
            self.check_fields(im, tr);
        }
        if tr.is(&StdTrait::Drop.ty()) {
            self.check_drop(im);
        }
        if tr.is(&StdTrait::Send.ty()) && !is_std(&im.scope) {
            self.check_send(im);
        }
        self.bounds.take();
    }

    /// `im`を、書いてある場所のプログラムかライブラリで、実装してよいかを調べる
    fn check_owner(&self, im: &TraitImpl<'a>, tr: &TraitDef<'a>) -> bool {
        let self_ty = im.self_ty.get_type();
        let of_trait = im.of_trait.get_type();
        let at = self.at(im.token);
        if StdTrait::from_type(&tr.ty()).is_some_and(StdTrait::is_about_value)
            && let Some(path) = self_ty.definition_path()
            && !is_same_crate(path, &im.scope)
        {
            report_error(
                at,
                Code::CannotImplement,
                &format!("cannot implement `{}` for `{self_ty}`", tr.name),
            );
            let library = describe_library(path);
            at.help(&format!(
                "only {library} can implement it, because `{self_ty}` is defined there"
            ));
            return false;
        }
        if self.can_implement(&self_ty, &of_trait, &im.scope) {
            return true;
        }
        let of_trait = self.shown_trait(&self_ty, &of_trait);
        report_error(
            at,
            Code::CannotImplement,
            &format!("a library cannot implement the trait `{of_trait}` for `{self_ty}`"),
        );
        at.help(
            "either the trait or the type must be defined in this library, because another library \
             may have the same `impl`. Define a struct that contains the value",
        );
        false
    }

    /// `impl`に、トレイトの全ての関連型が正しく書かれているかを調べる
    fn check_assoc_types(&self, im: &TraitImpl<'a>, tr: &TraitDef<'a>) -> bool {
        let err_count = self.errors.borrow().err_count();
        let is_inherited = |name: &str| tr.inherited_assoc().any(|(item, _)| item.name == name);
        let is_own = |item: &AssocItem| !item.is_implied;
        for (i, item) in im.assoc.iter().enumerate().filter(|(_, item)| is_own(item)) {
            let at = self.at(item.token);
            if is_inherited(&item.name) {
                let origin = tr.origin(&item.name, &im.self_ty, &im.of_trait.get_type());
                let origin = self.shown_trait(&im.self_ty.get_type(), &origin.unwrap());
                let name = &item.name;
                report_error(
                    at,
                    Code::WrongTraitItem,
                    &format!(
                        "`{name}` is an associated type of the supertrait `{origin}`, so it cannot be specified here"
                    ),
                );
                at.help(&format!(
                    "remove it, and use `Self::{name}` as it is. It is the type specified in the `impl` of `{origin}`"
                ));
            } else if !tr.has_assoc(&item.name) {
                report_error(
                    at,
                    Code::WrongTraitItem,
                    &format!(
                        "`{}` is not an associated type of the trait `{}`",
                        item.name, tr.name
                    ),
                );
                if StdTrait::from_type(&tr.ty()).is_some_and(StdTrait::is_operator) {
                    at.help(&format!(
                        "the result of `{}` always has the same type as `Self`",
                        StdTrait::from_type(&tr.ty()).unwrap().operator()
                    ));
                }
            } else if im.assoc[..i].iter().any(|other| other.name == item.name) {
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
        let missing = tr
            .assoc
            .iter()
            .filter(|expect| !im.assoc.iter().any(|item| item.name == expect.name))
            .filter(|expect| !is_inherited(&expect.name));
        let missing = missing.map(|item| item.name.as_str()).collect::<Vec<_>>();
        if let Some(first) = missing.first() {
            let at = self.at(im.token);
            let names = missing
                .iter()
                .map(|name| format!("`{name}`"))
                .collect::<Vec<_>>()
                .join(", ");
            report_error(
                at,
                Code::MissingTraitItems,
                &format!(
                    "not all associated types of the trait `{}` are specified, missing: {names}",
                    tr.name
                ),
            );
            at.help(&format!(
                "write the type in the `impl`, such as `type {first} = i32;`"
            ));
        }
        self.errors.borrow().err_count() == err_count
    }

    /// 自動的に実装する場合と、`Copy`を実装する場合に、全てのフィールドの型が`tr`を実装しているかを調べる
    fn check_fields(&self, im: &TraitImpl<'a>, tr: &TraitDef<'a>) {
        let at = self.at(im.token);
        let self_ty = im.self_ty.get_type();
        let (fields, names) = match &self_ty {
            Type::Class(ClassKind::Struct, None, ..) => {
                let cl = self.find_class(&self_ty).unwrap();
                if cl.borrow().variants.is_some() && tr.is(&StdTrait::Default.ty()) {
                    // `#[default]`を付けた値には、フィールドがない
                    return;
                }
                (
                    self.struct_fields(&self_ty).unwrap_or_default(),
                    cl.borrow().field_names(),
                )
            }
            Type::Enum(None, ..) => (vec![], vec![]),
            _ => {
                report_error(
                    at,
                    Code::CannotImplement,
                    &format!("cannot implement `{}` for `{self_ty}`", tr.name),
                );
                return at.help(
                    "it can be implemented only for the structs and the enums in the program",
                );
            }
        };
        let of_std = StdTrait::from_type(&tr.ty()).filter(|of_std| of_std.is_operator());
        for (field, name) in fields.iter().zip(names) {
            let ty = field.borrow().ty.get_type();
            if tr.is(&StdTrait::Copy.ty()) && field.borrow().is_indirect {
                let action = if im.is_derived { "derive" } else { "implement" };
                let message = format!(
                    "cannot {action} `Copy` for `{self_ty}`, because the field `{name}` can contain another `{self_ty}`"
                );
                report_error(at, Code::UnsuitableField, &message);
                at.help("use `Clone` instead");
                continue;
            }
            // `Add`などは、同じ型の値と計算できればよい
            let of_trait = of_std.map_or_else(|| tr.ty(), |of_std| of_std.with_defaults(&ty));
            if let Err(causes) = self.check_implemented(&ty, &of_trait) {
                let action = if im.is_derived { "derive" } else { "implement" };
                report_error(
                    at,
                    Code::UnsuitableField,
                    &format!(
                        "cannot {action} `{}` for `{self_ty}`, because the type `{ty}` of the field `{name}` does not implement it",
                        tr.name
                    ),
                );
                if let Some(help) = self.suggest_cause(&causes) {
                    at.suggest(help);
                }
            }
        }
    }

    /// `Send`を実装できる型かを調べる。安全かどうかは、プログラムを書いた人にしか分からない
    fn check_send(&self, im: &TraitImpl<'a>) {
        let self_ty = im.self_ty.get_type();
        if self_ty.definition_path().is_none() {
            let at = self.at(im.token);
            report_error(
                at,
                Code::CannotImplement,
                &format!("cannot implement `Send` for `{self_ty}`"),
            );
            return at
                .help("it can be implemented only for the structs and the enums in the program");
        }
        if let Some(found) = self.find_referring(&self_ty, true) {
            let at = self.at(im.token);
            report_error(
                at,
                Code::UnsuitableField,
                &format!("cannot implement `Send` for `{self_ty}`, because it contains `{found}`"),
            );
            at.help(&describe_unsent(&found).map_or_else(
                || {
                    "references cannot be used by other threads. Store the value itself instead"
                        .to_string()
                },
                |(_, help)| help,
            ));
        }
    }

    /// 値を使い終わった時に、いつでも`drop`を呼び出せる型かを調べる
    fn check_drop(&self, im: &TraitImpl<'a>) {
        let at = self.at(im.token);
        let self_ty = im.self_ty.get_type();
        if !matches!(self_ty, Type::Class(ClassKind::Struct, None, ..)) {
            report_error(
                at,
                Code::CannotImplement,
                &format!("cannot implement `Drop` for `{self_ty}`"),
            );
            return at.help("it can be implemented only for the structs in the program, and the enums whose values have fields");
        }
        let args = self_ty.type_args();
        let is_param = |i: usize| {
            matches!(args[i].get_type(), Type::Param(_)) && !args[..i].contains(&args[i])
        };
        if !(0..args.len()).all(is_param) || !im.bounds.is_empty() {
            report_error(
                at,
                Code::CannotImplement,
                "`Drop` must be implemented for all generic arguments of the type",
            );
            return at.help("write `impl<T> Drop for S<T>`, without any bounds");
        }
        // 型引数によっては`Copy`を実装しない場合も、同じ値の`drop`を何度も呼び出すことになる
        let copy = StdTrait::Copy.ty();
        let impls = self.trait_impls.of_type(&self_ty, &copy);
        let is_copy = (impls.iter()).any(|im| im.self_ty.get_type().is_same_definition(&self_ty));
        if is_copy || self.is_copy(&self_ty) {
            report_error(
                at,
                Code::CannotImplement,
                &format!("cannot implement `Drop` for `{self_ty}`, because it implements `Copy`"),
            );
            at.help("the copies would be dropped more than once");
        }
    }

    /// `impl`の関数の型が、トレイトの宣言と同じかを調べる。`trait_args`は、`impl`の型と、トレイトの型引数と関連型
    fn check_signature(
        &self,
        tr: &TraitDef,
        expect: &Function,
        func: &Function,
        trait_args: &[RRType],
    ) {
        let at = self.at(func.token);
        // 宣言の関数の型引数を、`impl`の型とトレイトの型引数と関連型と、`impl`の関数の型引数に置き換える
        let convert = |ty: &RRType| {
            ty.map_params(&|param| match trait_args.get(param.index) {
                Some(ty) => Some(ty.clone()),
                None => Some(RRType::new(Type::Param(
                    func.generics.get(param.index - trait_args.len())?.clone(),
                ))),
            })
        };
        let expect_params = expect
            .params()
            .iter()
            .map(|param| convert(&param.borrow().ty))
            .collect::<Vec<_>>();
        let params = func
            .params()
            .iter()
            .map(|param| param.borrow().ty.clone())
            .collect::<Vec<_>>();
        let expect_rettype = convert(&expect.rettype);
        let is_same = expect.has_same_receiver(func)
            && expect.generics.len() == func.generics.len() + trait_args.len()
            && expect_params == params
            && expect.is_variadic == func.is_variadic
            && expect_rettype == func.rettype;
        if !is_same {
            report_error(
                at,
                Code::WrongTraitItem,
                &format!(
                    "the type of `{}` is different from the declaration in the trait `{}`",
                    func.name, tr.name
                ),
            );
            let expect = expect.describe(
                &expect.generics[trait_args.len()..],
                &expect_params,
                &expect_rettype,
            );
            let actual = func.describe(&func.generics, &params, &func.rettype);
            at.help(&if expect == actual {
                // 関連型のあるトレイトの条件は、省略できない
                "write the same bounds as the declaration".to_string()
            } else {
                format!("expected `{expect}`, found `{actual}`")
            });
            return;
        }
        let is_same_assoc = |expect: &Bound, bound: &Bound| {
            expect
                .assoc
                .iter()
                .zip(&bound.assoc)
                .all(|((_, expect), (_, ty))| convert(expect) == *ty)
        };
        let is_declared = |bound: &Bound| {
            expect.bounds.iter().any(|expect| {
                convert(&expect.ty) == bound.ty
                    && convert(&expect.of_trait) == bound.of_trait
                    && is_same_assoc(expect, bound)
            })
        };
        if let Some(bound) = func.bounds.iter().find(|bound| !is_declared(bound)) {
            report_error(
                at,
                Code::WrongTraitItem,
                &format!(
                    "the bound `{}` of `{}` is not in the declaration in the trait `{}`",
                    self.describe_bound(bound),
                    func.name,
                    tr.name
                ),
            );
        }
    }
}
