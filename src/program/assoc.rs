//! トレイトの関連型。`I: Iterator`を満たす型引数`I`の`I::Item`は、`I::Item`という名前の、見えない型引数で表す。
//!
//! 条件に書いたトレイトに関連型があるかどうかは、構文解析の後で、名前を調べるまで分からない。
//! 構文解析では仮の型にしておいて、`Program::complete_bounds`で、見えない型引数を追加して、仮の型を置き換える

use crate::error::{Code, Errors, Location, Place, report_error};
use crate::program::Program;
use crate::program::class::{Impl, ImplKind};
use crate::program::function::{Closure, Function};
use crate::program::names::{Context, Names, Symbol, is_cursor};
use crate::program::namespace::Module;
use crate::program::traits::{Bound, TraitDef, TraitImpl, interface_head};
use crate::program::types::{RRType, Type, TypeParam};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// まだ決まっていない関連型を表す、型引数の番号
const UNRESOLVED: usize = usize::MAX;

/// `I::Item`。`I`は、型引数の名前
#[derive(Clone, Debug, PartialEq)]
pub struct AssocType<'a> {
    pub ty: RRType,
    pub param: String,
    pub name: String,
    pub token: &'a [Token],
}

/// `type Item = i32;`か、`Iterator<Item = i32>`の`Item = i32`か、トレイトの宣言の`type Item;`
#[derive(Clone, Debug, PartialEq)]
pub struct AssocItem<'a> {
    pub name: String,
    pub ty: RRType,
    pub token: &'a [Token],
    /// `impl`に書かずに、`Self::Item`として使ったものか。継承元のトレイトの`impl`に書いた型になる
    pub is_implied: bool,
}

impl AssocItem<'_> {
    /// 名前を書いた場所
    pub fn name_place(&self) -> Option<Place> {
        Place::of(self.token.last().map(std::slice::from_ref)?)
    }
}

impl<'a> AssocType<'a> {
    /// `ty`は、`Program::complete_bounds`で置き換える仮の型になる
    pub fn new(param: &str, name: &str, token: &'a [Token]) -> Self {
        let ty = RRType::new(Type::Param(TypeParam {
            name: assoc_name(param, name),
            index: UNRESOLVED,
            is_method: true,
        }));
        AssocType {
            ty,
            param: param.to_string(),
            name: name.to_string(),
            token,
        }
    }

    fn full_name(&self) -> String {
        assoc_name(&self.param, &self.name)
    }

    fn is_unresolved(&self) -> bool {
        matches!(self.ty.get_type(), Type::Param(param) if param.index == UNRESOLVED)
    }

    /// エラーを報告した場合の型にする
    fn set_invalid(&self) {
        self.ty.set_type(Type::RRIdent(self.full_name()));
    }
}

/// `param`の関連型を表す、見えない型引数の名前。識別子には使えない文字を含むので、他の型引数の名前とは重ならない
pub fn assoc_name(param: &str, name: &str) -> String {
    format!("{param}::{name}")
}

/// 関連型を表す、見えない型引数の名前か
pub fn is_assoc_name(name: &str) -> bool {
    name.contains("::")
}

/// エラーの説明と、直す方法
type Message = (String, Option<String>);

/// `impl`の、関数以外の部分にあるもの
#[derive(Default)]
struct Outer<'o, 'a> {
    /// ILでの条件の実装を、`impl`の構造体が受け取る場合の、条件
    bounds: &'o [Bound],
    /// `bounds`にある、見えない型引数
    hidden: &'o [TypeParam],
    /// それぞれの関数が受け取る条件に含まれる、`I::Item`
    assoc_types: &'o [AssocType<'a>],
}

/// 関連型のあるトレイト
struct AssocNames {
    of_trait: Type,
    /// 関連型の名前と、それを宣言したトレイト。継承した関連型の場合は、継承元のトレイトになる
    names: Vec<(String, RRType)>,
}

/// 条件を完成させるために使う、トレイトの一覧
struct Completer {
    traits: Vec<AssocNames>,
    /// 継承元のトレイトの名前が見つからないので、関連型の全ては分からないトレイト
    incomplete: Vec<Type>,
    errors: Rc<RefCell<Errors>>,
    /// `Program::names`に加えるもの。記録しない場合は`None`
    names: Option<RefCell<Names>>,
}

impl<'a> Program<'a> {
    /// 継承元のトレイトの関連型を、継承したトレイトの関連型にもする。
    /// 継承元のトレイトの名前を調べた後で、トレイトの関連型を使う前に、1回だけ呼び出す
    pub fn inherit_assoc_types(&mut self) {
        let inherited = self.traits.iter().map(|tr| self.inherited_assoc_types(tr));
        let inherited = inherited.collect::<Vec<_>>();
        if inherited.iter().all(Vec::is_empty) {
            return;
        }
        self.change_traits(|traits| {
            for (tr, inherited) in traits.iter_mut().zip(inherited) {
                let tr = get_mut(tr);
                for (item, origin) in inherited {
                    tr.assoc.push(item);
                    tr.inherited.push(origin);
                }
            }
        });
    }

    /// `tr`の継承元のトレイトの関連型と、それを宣言したトレイト
    fn inherited_assoc_types(&self, tr: &TraitDef<'a>) -> Vec<(AssocItem<'a>, RRType)> {
        let mut inherited: Vec<(AssocItem, RRType)> = vec![];
        let Some((_, token)) = tr.supertraits.first() else {
            return inherited;
        };
        let self_ty = RRType::new(Type::Param(TypeParam {
            name: "Self".to_string(),
            index: 0,
            is_method: true,
        }));
        let traits = self.with_supertraits(&self_ty, &tr.ty());
        for (supertrait, origin) in traits.iter().filter(|(other, _)| !other.is(&tr.ty())) {
            for item in &supertrait.assoc {
                let name = &item.name;
                if let Some(own) = tr.assoc.iter().find(|own| own.name == *name) {
                    let at = self.at(own.token);
                    let message = format!(
                        "`{name}` is already an associated type of the supertrait `{origin}`"
                    );
                    report_error(at, Code::DuplicateName, &message);
                    at.help(&format!("remove it, and use `Self::{name}` as it is"));
                    return vec![];
                }
                if let Some((_, other)) = inherited.iter().find(|(item, _)| item.name == *name) {
                    let message = format!(
                        "the supertraits `{}` and `{origin}` have associated types with the same name `{name}`, which is not supported yet",
                        other.get_type()
                    );
                    report_error(self.at(token), Code::NotSupportedYet, &message);
                    return vec![];
                }
                // トレイトの関数は、自分の関連型の、次の型引数として受け取る
                let param = TypeParam {
                    name: assoc_name("Self", name),
                    index: tr.arity() + inherited.len(),
                    is_method: true,
                };
                let item = AssocItem {
                    ty: RRType::new(Type::Param(param)),
                    ..item.clone()
                };
                inherited.push((item, RRType::new(origin.clone())));
            }
        }
        // 関数の型引数は、継承した関連型の後ろに並べられない
        let mut functions = tr.functions.iter();
        if let Some((item, _)) = inherited.first()
            && let Some(func) = functions.find(|func| func.generics.len() > tr.arity())
        {
            let at = self.at(func.token);
            let message = format!(
                "`{}` cannot have generic parameters, because the trait `{}` inherits the associated type `{}`, which is not supported yet",
                func.name, tr.name, item.name
            );
            report_error(at, Code::NotSupportedYet, &message);
            at.help(&format!(
                "write a function outside the trait, with the bound `T: {}`",
                tr.name
            ));
        }
        inherited
    }

    /// `impl`に書かずに、`Self::Item`として使った関連型を、継承元のトレイトの`impl`に書いた型にする。
    /// `complete_bounds`の後で、`impl`の関数を使う前に、1回だけ呼び出す。分からないものがある場合は`false`を返す
    pub fn resolve_implied_assoc_types(&self) -> bool {
        let mut is_resolved = true;
        for im in self.trait_impls.iter() {
            let implied = im.assoc.iter().filter(|item| item.is_implied);
            let implied = implied.collect::<Vec<_>>();
            if implied.is_empty() {
                continue;
            }
            let Some(tr) = self.find_trait(&im.of_trait.get_type()) else {
                is_resolved = false;
                continue;
            };
            let args = self.impl_trait_args(im, &tr);
            let assoc = &args[1 + tr.params.len()..];
            for item in implied {
                let name = &item.name;
                let mut inherited = tr.inherited_assoc();
                if inherited.any(|(other, _)| other.name == *name) {
                    let found = self.assoc_of(&tr.ty(), name, assoc);
                    if found.is_type(&Type::Unknown) {
                        // 継承元のトレイトを実装していないことは、`check_traits`で報告する
                        is_resolved = false;
                    } else {
                        item.ty.set_same(&found);
                    }
                    continue;
                }
                let at = self.at(item.token);
                report_error(
                    at,
                    Code::NameNotFound,
                    &format!("cannot find the associated type `{name}` in this `impl`"),
                );
                at.help(&format!(
                    "write it in the `impl`, such as `type {name} = i32;`"
                ));
            }
        }
        is_resolved
    }

    /// 名前空間だけがトレイトを参照するようにしてから、`change`に渡す。並ぶ順番は、`self.traits`と同じになる
    fn change_traits(&mut self, change: impl FnOnce(&mut [Rc<TraitDef<'a>>])) {
        fn detach<'a>(
            module: &Module<'a>,
            traits: &[Rc<TraitDef<'a>>],
            owners: &mut Vec<(Module<'a>, Vec<usize>)>,
        ) {
            let own = std::mem::take(&mut module.borrow_mut().traits);
            let is_own = |i: &usize| own.iter().any(|tr| Rc::ptr_eq(tr, &traits[*i]));
            owners.push((
                module.clone(),
                (0..traits.len()).filter(is_own).collect::<Vec<_>>(),
            ));
            (module.borrow().children.iter()).for_each(|child| detach(child, traits, owners));
        }
        let mut owners = vec![];
        detach(&self.namespace, &self.traits, &mut owners);
        change(&mut self.traits);
        for (module, own) in owners {
            let own = own.iter().map(|i| Rc::clone(&self.traits[*i]));
            module.borrow_mut().traits = own.collect();
        }
    }

    /// 条件に書いたトレイトの関連型を表す、見えない型引数を追加する。
    /// 条件に書いたトレイトの名前を調べた後で、関数やトレイトを使う前に、1回だけ呼び出す
    pub fn complete_bounds(&mut self) {
        let traits = self.traits.iter().filter(|tr| !tr.assoc.is_empty());
        let traits = traits.map(|tr| AssocNames {
            of_trait: tr.ty(),
            names: tr.declared_assoc(),
        });
        let is_incomplete = |tr: &&Rc<TraitDef>| {
            let mut supertraits = tr.supertraits.iter();
            supertraits.any(|(ty, _)| matches!(ty.get_type(), Type::RRIdent(_)))
        };
        let incomplete = self.traits.iter().filter(is_incomplete).map(|tr| tr.ty());
        let completer = Completer {
            traits: traits.collect(),
            incomplete: incomplete.collect(),
            errors: Rc::clone(&self.errors),
            names: self.names.as_ref().map(|_| RefCell::default()),
        };
        self.change_traits(|traits| {
            let functions = traits.iter_mut().flat_map(|tr| &mut get_mut(tr).functions);
            functions
                .for_each(|func| completer.complete_function(get_mut(func), &Outer::default()));
        });
        completer.complete_module(&self.namespace);
        self.extensions
            .iter_mut()
            .for_each(|im| completer.complete_impl(im));
        self.trait_impls.change(|impls| {
            (impls.iter_mut()).for_each(|im| completer.complete_trait_impl(get_mut(im)));
        });
        if let (Some(names), Some(found)) = (&mut self.names, completer.names) {
            let found = found.into_inner();
            names.get_mut().symbols.extend(found.symbols);
            names.get_mut().contexts.extend(found.contexts);
        }
    }
}

/// 構文解析の直後なので、他の場所からは参照していない
fn get_mut<T>(rc: &mut Rc<T>) -> &mut T {
    Rc::get_mut(rc).expect("not shared before `complete_bounds`")
}

impl Completer {
    /// トレイトの関数は、先に完成させておく
    fn complete_module(&self, module: &Module) {
        let mut module = module.borrow_mut();
        module
            .functions
            .iter_mut()
            .for_each(|func| self.complete_function(get_mut(func), &Outer::default()));
        for cl in &module.classes {
            cl.borrow_mut()
                .impls
                .iter_mut()
                .for_each(|im| self.complete_impl(get_mut(im)));
        }
        module
            .children
            .iter()
            .for_each(|child| self.complete_module(child));
    }

    /// トレイトの`impl`ではないもの。条件は、それぞれの関数が受け取る
    fn complete_impl(&self, im: &mut Impl) {
        let Impl {
            bounds,
            functions,
            assoc_types,
            kind,
            ..
        } = im;
        debug_assert!(*kind == ImplKind::Inherent);
        let mut bounds = bounds.clone();
        self.add_hidden(&mut vec![], &mut bounds, true);
        // 誤りは、関数ごとではなく、1回だけ報告する
        let is_valid = self.resolve_outer(&mut bounds, assoc_types);
        let outer = Outer {
            assoc_types: if is_valid { assoc_types } else { &[] },
            ..Outer::default()
        };
        functions
            .iter_mut()
            .for_each(|func| self.complete_function(get_mut(func), &outer));
    }

    fn complete_trait_impl(&self, im: &mut TraitImpl) {
        let hidden = self.add_hidden(&mut im.generics, &mut im.bounds, false);
        self.resolve(&im.assoc_types, &im.bounds, &[]);
        let outer = Outer {
            bounds: &im.bounds,
            hidden: &hidden,
            assoc_types: &[],
        };
        for func in &mut im.functions {
            let func = get_mut(func);
            func.impl_bounds = im.bounds.clone();
            self.complete_function(func, &outer);
        }
    }

    fn complete_function(&self, func: &mut Function, outer: &Outer) {
        if func.bounds.is_empty() && outer.bounds.is_empty() && func.assoc_types.is_empty() {
            return;
        }
        let hidden = self.add_hidden(&mut func.generics, &mut func.bounds, true);
        self.resolve_outer(&mut func.bounds, outer.assoc_types);
        self.resolve(&func.assoc_types, &func.bounds, outer.bounds);
        for closure in &mut func.closures {
            let Closure { generics, .. } = get_mut(closure);
            for witness in outer
                .bounds
                .iter()
                .chain(&func.bounds)
                .map(|bound| &bound.witness)
            {
                generics
                    .iter_mut()
                    .filter(|param| param.name == witness.name)
                    .for_each(|param| *param = witness.clone());
            }
            generics.extend(outer.hidden.iter().chain(&hidden).cloned());
        }
    }

    /// `bound`のトレイトの、関連型の名前と、それを宣言したトレイト
    fn assoc_names(&self, bound: &Bound) -> Vec<(&String, Type)> {
        let is_same = |ty: &Type| (bound.of_trait).with_type(|other| other.is_same_definition(ty));
        let Some(found) = self.traits.iter().find(|tr| is_same(&tr.of_trait)) else {
            return vec![];
        };
        let args = interface_head(&bound.ty, &bound.of_trait.get_type());
        let names = found.names.iter().map(|(name, origin)| {
            let origin = origin.map_params(&|param| args.get(param.index).cloned());
            (name, origin.get_type())
        });
        names.collect()
    }

    /// `Item = T`と書いていない関連型を、見えない型引数にして、`generics`に追加する。追加したものを返す
    fn add_hidden(
        &self,
        generics: &mut Vec<TypeParam>,
        bounds: &mut [Bound],
        is_method: bool,
    ) -> Vec<TypeParam> {
        let mut hidden = vec![];
        for i in 0..bounds.len() {
            let names = self.assoc_names(&bounds[i]);
            if names.is_empty() {
                continue;
            }
            let assoc = names
                .into_iter()
                .map(|(name, origin)| {
                    // 同じ条件を2回書いた場合と、継承元のトレイトの条件も書いた場合は、同じ型になる
                    let is_same = |other: &&Bound| {
                        other.ty == bounds[i].ty
                            && (self.assoc_names(other).iter())
                                .any(|(other, declarer)| *other == name && *declarer == origin)
                    };
                    let written = [&bounds[i]]
                        .into_iter()
                        .chain(bounds.iter().filter(is_same))
                        .find_map(|bound| bound.find_assoc(name));
                    let ty = written.unwrap_or_else(|| {
                        let owner = bounds[i].witness.name.split(": ").next().unwrap();
                        let mut assoc_name = assoc_name(owner, name);
                        if generics.iter().any(|param| param.name == assoc_name) {
                            assoc_name = self::assoc_name(
                                &format!("<{owner} as {}>", bounds[i].of_trait.get_type()),
                                name,
                            );
                        }
                        let param = TypeParam {
                            name: assoc_name,
                            index: generics.len(),
                            is_method,
                        };
                        generics.push(param.clone());
                        hidden.push(param.clone());
                        RRType::new(Type::Param(param))
                    });
                    (name.clone(), ty)
                })
                .collect();
            bounds[i].assoc = assoc;
        }
        // 条件の実装は、型引数の後ろに並べる
        bounds
            .iter_mut()
            .for_each(|bound| bound.witness.index += hidden.len());
        hidden
    }

    /// `assoc_type`が表す型。条件の誤りを既に報告している場合は`None`、見つからない場合は、エラーの説明と、直す方法を返す
    fn find_assoc_type<'b>(
        &self,
        assoc_type: &AssocType,
        bounds: impl Iterator<Item = &'b Bound>,
    ) -> Result<Option<RRType>, Message> {
        let AssocType { param, name, .. } = assoc_type;
        let bounds = bounds
            .filter(
                |bound| matches!(bound.ty.get_type(), Type::Param(other) if other.name == *param),
            )
            .collect::<Vec<_>>();
        if let Some(names) = &self.names
            && is_cursor(name)
        {
            let assoc_types = bounds.iter().flat_map(|bound| {
                let of_trait = bound.of_trait.get_type();
                let names = bound.assoc.iter().map(|(name, _)| name.clone());
                names.map(move |name| (name.clone(), Symbol::AssocType(of_trait.clone(), name)))
            });
            let context = Context::AssocType(assoc_types.collect());
            names.borrow_mut().contexts.push(context);
        }
        if param == "Self"
            && let [own, others @ ..] = &bounds[..]
        {
            // トレイトの関数の`Self::O`。最初の条件は、`Self`が、そのトレイトを実装していることを表す。
            // `where Self: A<O = i32>`と書いた関数では、`Self::O`は`i32`と同じ型になる
            let full_name = assoc_name(param, name);
            let is_other = |ty: &RRType| !matches!(ty.get_type(), Type::Param(param) if param.name == full_name);
            let found = others
                .iter()
                .filter(|bound| bound.of_trait == own.of_trait)
                .filter_map(|bound| bound.find_assoc(name))
                .find(is_other)
                .or_else(|| own.find_assoc(name));
            let of_trait = own.of_trait.get_type();
            let is_incomplete = |ty: &Type| ty.is_same_definition(&of_trait);
            if found.is_none() && !self.incomplete.iter().any(is_incomplete) {
                return Err((
                    format!("cannot find the associated type `{name}` in this trait"),
                    Some(format!("declare it in the trait: `type {name};`")),
                ));
            }
            self.note(assoc_type, &of_trait);
            return Ok(found);
        }
        let mut found: Vec<(&Bound, RRType)> = vec![];
        for bound in &bounds {
            if let Some(ty) = bound.find_assoc(name)
                && !found.iter().any(|(_, other)| *other == ty)
            {
                found.push((bound, ty));
            }
        }
        if let [(bound, _), (other, _), ..] = &found[..] {
            let names = [bound, other].map(|bound| format!("`{}`", bound.of_trait.get_type()));
            return Err((
                format!(
                    "the associated type `{name}` of `{param}` is ambiguous: {} have it",
                    names.join(" and ")
                ),
                None,
            ));
        }
        if found.is_empty()
            && !bounds
                .iter()
                .any(|bound| matches!(bound.of_trait.get_type(), Type::RRIdent(_)))
        {
            let of_trait = (self.traits.iter())
                .find(|tr| tr.names.iter().any(|(other, _)| other == name))
                .map(|tr| &tr.of_trait);
            let help =
                of_trait.map(|ty| format!("add a bound to the generic parameter: `{param}: {ty}`"));
            return Err((
                format!("cannot find the associated type `{name}` of `{param}`"),
                help,
            ));
        }
        Ok(found.pop().map(|(bound, ty)| {
            self.note(assoc_type, &bound.of_trait.get_type());
            ty
        }))
    }

    /// `assoc_type`は、`of_trait`の関連型
    fn note(&self, assoc_type: &AssocType, of_trait: &Type) {
        if let Some(names) = &self.names
            && let [.., name] = assoc_type.token
            && let Some(place) = Place::of(std::slice::from_ref(name))
        {
            let symbol = Symbol::AssocType(of_trait.clone(), assoc_type.name.clone());
            names.borrow_mut().symbols.push((place, symbol));
        }
    }

    fn report(&self, assoc_type: &AssocType, (message, help): Message) {
        let at = Location::new(&self.errors, assoc_type.token);
        report_error(at, Code::NameNotFound, &message);
        if let Some(help) = help {
            at.help(&help);
        }
    }

    /// 仮の型を、条件から決まる型に置き換える。誤りがある場合は、報告して`false`を返す
    fn resolve(&self, assoc_types: &[AssocType], bounds: &[Bound], outer: &[Bound]) -> bool {
        let mut has_error = false;
        for assoc_type in assoc_types {
            match self.find_assoc_type(assoc_type, bounds.iter().chain(outer)) {
                // `I: Iterator<Item = Vec<I::Item>>`のように、自分自身を含む場合は、置き換えない
                Ok(Some(found)) if found.contains(&assoc_type.ty) => (),
                Ok(Some(found)) => assoc_type.ty.set_same(&found),
                Ok(None) => assoc_type.set_invalid(),
                Err(message) => {
                    has_error = true;
                    assoc_type.set_invalid();
                    self.report(assoc_type, message);
                }
            }
        }
        for assoc_type in assoc_types {
            let cause = if assoc_type.is_unresolved() {
                "defined by itself"
            } else if assoc_type.ty.with_type(Type::is_too_large) {
                "too large"
            } else {
                continue;
            };
            assoc_type.set_invalid();
            if !has_error {
                has_error = true;
                let name = assoc_type.full_name();
                let message = format!("the associated type `{name}` is {cause}");
                self.report(assoc_type, (message, None));
            }
        }
        !has_error
    }

    /// `impl`に書いた条件の中の、仮の型を置き換える。関数ごとに違う型引数になるので、条件の型を複製する
    fn resolve_outer(&self, bounds: &mut [Bound], assoc_types: &[AssocType]) -> bool {
        if assoc_types.is_empty() {
            return true;
        }
        let assoc_types = assoc_types
            .iter()
            .map(|other| AssocType {
                ty: RRType::new(other.ty.get_type()),
                ..other.clone()
            })
            .collect::<Vec<_>>();
        let copy = |ty: &RRType| {
            ty.map_params(&|param| {
                assoc_types
                    .iter()
                    .find(|other| param.index == UNRESOLVED && other.full_name() == param.name)
                    .map(|other| other.ty.clone())
            })
        };
        for bound in bounds.iter_mut() {
            // `T: Add`の`Add<T>`のように、トレイトの型引数に含まれることもある
            bound.ty = copy(&bound.ty);
            bound.of_trait = copy(&bound.of_trait);
            bound.assoc.iter_mut().for_each(|(_, ty)| *ty = copy(ty));
        }
        self.resolve(&assoc_types, bounds, &[])
    }
}
