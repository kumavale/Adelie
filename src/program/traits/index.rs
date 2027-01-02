//! プログラムの全ての`impl`から、調べている型とトレイトに当てはまる可能性があるものだけを、すぐに見つける

use crate::program::traits::TraitImpl;
use crate::program::types::{Float, Numeric, Type};
use std::cell::RefCell;
use std::collections::HashMap;
use std::mem::{Discriminant, discriminant};
use std::ops::Deref;
use std::rc::Rc;

/// プログラムの全ての`impl`。同じ型に当てはまるものが複数ある場合は、前にあるものを優先する
#[derive(Default)]
pub struct TraitImpls<'a> {
    impls: Vec<Rc<TraitImpl<'a>>>,
    index: RefCell<Index>,
}

/// 型引数を除いた、型やトレイトの、モジュールと名前
type Definition = (Vec<String>, String);

/// 調べた時に作る、`impl`の番号の表
#[derive(Default)]
struct Index {
    traits: HashMap<Definition, Rc<ImplsOfTrait>>,
    /// `TraitImpl::own_witness`の型
    witnesses: HashMap<Definition, usize>,
}

/// 1つのトレイトの、`impl`の番号。それぞれ、小さい順に並べる
#[derive(Default)]
struct ImplsOfTrait {
    all: Vec<usize>,
    /// 全ての型に対する、`impl<T> Show for T`
    generic: Vec<usize>,
    others: HashMap<Head, Vec<usize>>,
}

/// 型の種類と名前。違う場合は、型引数を調べなくても、`impl`が当てはまらない
#[derive(PartialEq, Eq, Hash)]
enum Head {
    Named(Definition),
    /// .NETでの名前が同じ型は、同じ型になる。型の決まっていないリテラルは、`i32`か`f64`になる
    Builtin(&'static str),
    /// クロージャは、`fn`型の`impl`にも当てはまる
    Fn,
    Other(Discriminant<Type>),
}

impl Head {
    fn new(ty: &Type) -> Self {
        match ty {
            Type::Fn(..) | Type::Closure(..) => Head::Fn,
            _ => match (definition(ty), ty.dotnet_name()) {
                (Some(definition), _) => Head::Named(definition),
                (None, Some(name)) => Head::Builtin(name),
                (None, None) => Head::Other(discriminant(ty)),
            },
        }
    }
}

fn definition(ty: &Type) -> Option<Definition> {
    match ty {
        Type::Class(_, _, path, name, ..)
        | Type::Enum(_, path, name)
        | Type::Trait(path, name, _) => Some((path.clone(), name.clone())),
        _ => None,
    }
}

impl<'a> Deref for TraitImpls<'a> {
    type Target = [Rc<TraitImpl<'a>>];

    fn deref(&self) -> &Self::Target {
        &self.impls
    }
}

impl<'a> TraitImpls<'a> {
    /// `impl`を追加したり、変更したりする
    pub fn change(&mut self, change: impl FnOnce(&mut Vec<Rc<TraitImpl<'a>>>)) {
        change(&mut self.impls);
        self.forget();
    }

    /// 名前で指定した型を、名前が指す型に置き換えた後に呼び出す
    pub fn forget(&self) {
        self.index.take();
    }

    /// `of_trait`の`impl`
    pub fn of_trait(&self, of_trait: &Type) -> impl Iterator<Item = &Rc<TraitImpl<'a>>> {
        let found = self.index_of(of_trait);
        (0..found.all.len()).map(move |i| &self.impls[found.all[i]])
    }

    /// `of_trait`の`impl`から、`ty`型には当てはまらないことがすぐに分かるものを除く
    pub fn of_type(&self, ty: &Type, of_trait: &Type) -> Vec<&Rc<TraitImpl<'a>>> {
        let found = self.index_of(of_trait);
        let numbers = if matches!(
            ty,
            Type::Unknown | Type::Numeric(Numeric::Integer) | Type::Float(Float::F)
        ) {
            // 型推論で、どの型に決まるかが分からない
            found.all.clone()
        } else {
            let others = found.others.get(&Head::new(ty));
            let mut numbers = [&found.generic[..], others.map_or(&[], Vec::as_slice)].concat();
            numbers.sort_unstable();
            numbers
        };
        numbers.into_iter().map(|i| &self.impls[i]).collect()
    }

    /// 実装を表す型`witness`の、`impl`
    pub fn of_witness(&self, witness: &Type) -> Option<&Rc<TraitImpl<'a>>> {
        let mut index = self.index.borrow_mut();
        if index.witnesses.is_empty() {
            for (i, im) in self.impls.iter().enumerate() {
                let definition = definition(&im.own_witness());
                definition.map(|definition| index.witnesses.entry(definition).or_insert(i));
            }
        }
        let i = index.witnesses.get(&definition(witness)?)?;
        Some(&self.impls[*i])
    }

    fn index_of(&self, of_trait: &Type) -> Rc<ImplsOfTrait> {
        let Some(key) = definition(of_trait) else {
            return Rc::default();
        };
        let mut index = self.index.borrow_mut();
        if index.traits.is_empty() {
            index.traits = self.classify();
        }
        index.traits.get(&key).cloned().unwrap_or_default()
    }

    fn classify(&self) -> HashMap<Definition, Rc<ImplsOfTrait>> {
        let mut traits: HashMap<_, ImplsOfTrait> = HashMap::new();
        for (i, im) in self.impls.iter().enumerate() {
            let Some(of_trait) = im.of_trait.with_type(definition) else {
                continue;
            };
            let found = traits.entry(of_trait).or_default();
            found.all.push(i);
            let same = im.self_ty.with_type(|ty| match ty {
                Type::Param(_) => &mut found.generic,
                _ => found.others.entry(Head::new(ty)).or_default(),
            });
            same.push(i);
        }
        let traits = traits.into_iter();
        traits.map(|(key, found)| (key, Rc::new(found))).collect()
    }
}
