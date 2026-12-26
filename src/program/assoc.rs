//! トレイトの関連型。`I: Iterator`を満たす型引数`I`の`I::Item`は、`I::Item`という名前の、見えない型引数で表す。
//!
//! 条件に書いたトレイトに関連型があるかどうかは、構文解析の後で、名前を調べるまで分からない。
//! 構文解析では仮の型にしておいて、`Program::complete_bounds`で、見えない型引数を追加して、仮の型を置き換える

use crate::error::{Errors, Location, e0000};
use crate::program::Program;
use crate::program::class::{Impl, ImplKind};
use crate::program::function::{Closure, Function};
use crate::program::namespace::Module;
use crate::program::traits::{Bound, TraitDef, TraitImpl};
use crate::program::types::{RRType, Type, TypeParam};
use crate::syntax::token::Token;
use std::cell::{Cell, RefCell};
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

/// 条件を完成させるために使う、関連型のあるトレイト
struct Completer {
    traits: Vec<(Type, Vec<String>)>,
    errors: Rc<RefCell<Errors>>,
}

impl<'a> Program<'a> {
    /// 条件に書いたトレイトの関連型を表す、見えない型引数を追加する。
    /// 条件に書いたトレイトの名前を調べた後で、関数やトレイトを使う前に、1回だけ呼び出す
    pub fn complete_bounds(&mut self) {
        let traits = self.traits.iter().filter(|tr| !tr.assoc.is_empty());
        let traits = traits
            .map(|tr| {
                (
                    tr.ty(),
                    tr.assoc.iter().map(|item| item.name.clone()).collect(),
                )
            })
            .collect();
        let completer = Completer {
            traits,
            errors: Rc::clone(&self.errors),
        };
        // 関数を変更できるように、名前空間だけがトレイトを参照するようにする
        let order = std::mem::take(&mut self.traits)
            .iter()
            .map(Rc::as_ptr)
            .collect::<Vec<_>>();
        let mut found = vec![];
        completer.complete_module(&self.namespace, &mut found);
        self.traits = order
            .iter()
            .map(|ptr| {
                Rc::clone(
                    found
                        .iter()
                        .find(|tr| std::ptr::addr_eq(Rc::as_ptr(tr), *ptr))
                        .unwrap(),
                )
            })
            .collect();
        self.extensions
            .iter_mut()
            .for_each(|im| completer.complete_impl(im));
        self.trait_impls
            .iter_mut()
            .for_each(|im| completer.complete_trait_impl(get_mut(im)));
    }
}

/// 構文解析の直後なので、他の場所からは参照していない
fn get_mut<T>(rc: &mut Rc<T>) -> &mut T {
    Rc::get_mut(rc).expect("not shared before `complete_bounds`")
}

impl Completer {
    /// `traits`に、見つけたトレイトを加える
    fn complete_module<'a>(&self, module: &Module<'a>, traits: &mut Vec<Rc<TraitDef<'a>>>) {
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
        for tr in &mut module.traits {
            get_mut(tr)
                .functions
                .iter_mut()
                .for_each(|func| self.complete_function(get_mut(func), &Outer::default()));
        }
        traits.extend(module.traits.iter().cloned());
        module
            .children
            .iter()
            .for_each(|child| self.complete_module(child, traits));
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
        for assoc_type in assoc_types.iter() {
            if let Err(message) = self.find_assoc_type(assoc_type, bounds.iter()) {
                self.report(assoc_type, message);
            }
        }
        let outer = Outer {
            assoc_types,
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
        self.resolve(&func.assoc_types, &func.bounds, outer.bounds);
        self.resolve_outer(&mut func.bounds, outer.assoc_types);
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

    fn assoc_names(&self, of_trait: &RRType) -> Option<&[String]> {
        self.traits
            .iter()
            .find(|(ty, _)| of_trait.is_type(ty))
            .map(|(_, names)| names.as_slice())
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
            let Some(names) = self.assoc_names(&bounds[i].of_trait) else {
                continue;
            };
            let assoc = names
                .iter()
                .map(|name| {
                    // 同じ条件を2回書いた場合は、同じ型になる
                    let is_same = |other: &&Bound| {
                        other.ty == bounds[i].ty && other.of_trait == bounds[i].of_trait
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
        AssocType { param, name, .. }: &AssocType,
        bounds: impl Iterator<Item = &'b Bound>,
    ) -> Result<Option<RRType>, Message> {
        let bounds = bounds
            .filter(
                |bound| matches!(bound.ty.get_type(), Type::Param(other) if other.name == *param),
            )
            .collect::<Vec<_>>();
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
            let of_trait = self
                .traits
                .iter()
                .find(|(_, names)| names.iter().any(|other| other == name));
            let help = of_trait
                .map(|(ty, _)| format!("add a bound to the generic parameter: `{param}: {ty}`"));
            return Err((
                format!("cannot find the associated type `{name}` of `{param}`"),
                help,
            ));
        }
        Ok(found.pop().map(|(_, ty)| ty))
    }

    fn report(&self, assoc_type: &AssocType, (message, help): Message) {
        let at = Location::new(&self.errors, assoc_type.token);
        e0000(at, &message);
        if let Some(help) = help {
            at.help(&help);
        }
    }

    /// 仮の型を、条件から決まる型に置き換える
    fn resolve(&self, assoc_types: &[AssocType], bounds: &[Bound], outer: &[Bound]) {
        let mut has_error = false;
        for assoc_type in assoc_types {
            match self.find_assoc_type(assoc_type, bounds.iter().chain(outer)) {
                Ok(Some(found)) => assoc_type.ty.set_same(&found),
                Ok(None) => assoc_type
                    .ty
                    .set_type(Type::RRIdent(assoc_type.full_name())),
                Err(message) => {
                    has_error = true;
                    assoc_type
                        .ty
                        .set_type(Type::RRIdent(assoc_type.full_name()));
                    self.report(assoc_type, message);
                }
            }
        }
        // `I: Iterator<Item = I::Item>`
        if let Some(assoc_type) = assoc_types
            .iter()
            .find(|assoc_type| assoc_type.is_unresolved())
            .filter(|_| !has_error)
        {
            let name = assoc_type.full_name();
            self.report(
                assoc_type,
                (
                    format!("the associated type `{name}` is defined by itself"),
                    None,
                ),
            );
            assoc_type.ty.set_type(Type::RRIdent(name));
        }
    }

    /// `impl`に書いた条件の中の、仮の型を置き換える。関数ごとに違う型引数になるので、条件の型を複製する
    fn resolve_outer(&self, bounds: &mut [Bound], assoc_types: &[AssocType]) {
        for i in 0..if assoc_types.is_empty() {
            0
        } else {
            bounds.len()
        } {
            let convert = |ty: &RRType| {
                let is_found = Cell::new(false);
                let converted = ty.map_params(&|param| {
                    let assoc_type = assoc_types.iter().find(|other| {
                        param.index == UNRESOLVED && other.full_name() == param.name
                    })?;
                    is_found.set(true);
                    self.find_assoc_type(assoc_type, bounds.iter())
                        .ok()
                        .flatten()
                });
                if is_found.get() {
                    converted
                } else {
                    ty.clone()
                }
            };
            let ty = convert(&bounds[i].ty);
            let assoc = bounds[i]
                .assoc
                .iter()
                .map(|(name, ty)| (name.clone(), convert(ty)))
                .collect();
            (bounds[i].ty, bounds[i].assoc) = (ty, assoc);
        }
    }
}
