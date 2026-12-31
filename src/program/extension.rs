//! `enum`、言語に組み込まれている型、`impl Stack<i32>`のような特定の型だけの、`impl`の関数。
//! ILでは、`self`を1つ目の引数、`impl`の型引数を関数の型引数として受け取る、普通の関数になる

use crate::error::{Code, Failure, duplicate_name};
use crate::program::Program;
use crate::program::class::Impl;
use crate::program::function::Function;
use crate::program::object::FindSymbol;
use crate::program::traits::{applies, can_be_same};
use crate::program::types::Type;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// 関数の対象の型と、その`impl`の型引数の数
type Extended = (Type, usize);

/// e.g. `Stack<i32>` and `Stack<f64>`
fn join_types<'t>(types: impl Iterator<Item = &'t Type>) -> String {
    let types = types.map(|ty| format!("`{ty}`")).collect::<Vec<_>>();
    types.join(" and ")
}

impl<'a> Program<'a> {
    /// `ty`型の、`ident`という名前の関数。`ty`がまだ決まっていないために、1つに決まらない場合は、そのうちの1つを返す
    pub fn find_extension(&self, ty: &Type, ident: &str) -> Option<&Rc<Function<'a>>> {
        self.find_extensions(ty, ident).into_iter().next()
    }

    fn find_extensions(&self, ty: &Type, ident: &str) -> Vec<&Rc<Function<'a>>> {
        let find = |is_final| {
            let impls = self.extensions_of(ty, is_final);
            impls
                .filter_map(|im| im.functions.find(ident))
                .collect::<Vec<_>>()
        };
        let found = find(false);
        if found.len() < 2 {
            return found;
        }
        // 型の決まっていない数値リテラルは、`i32`か`f64`として扱う
        match find(true) {
            decided if decided.is_empty() => found,
            decided => decided,
        }
    }

    /// `ty`型の`impl`。`is_final`ではない場合は、`Stack<_>`のように、まだ決まっていない部分は、どの型にも当てはまる
    pub fn extensions_of(&self, ty: &Type, is_final: bool) -> impl Iterator<Item = &Impl<'a>> {
        let name = ty.dotnet_name();
        let is_extended = move |im: &&Impl| {
            let self_ty = im.self_ty.get_type();
            // まだ決まっていない数値リテラルの型は、`i32`や`f64`として扱う
            if name.is_some() {
                return self_ty.dotnet_name() == name;
            }
            match (&self_ty, ty) {
                // 標準ライブラリの`impl<T> Vec<T>`と`impl<T> [T; _]`
                (Type::Vec(_), Type::Vec(_)) | (Type::Array(..), Type::Array(..)) => true,
                (Type::Class(..), Type::Class(..)) => {
                    applies(&self_ty, ty, im.extension_params.unwrap_or(0), is_final)
                }
                _ => self_ty == *ty,
            }
        };
        self.extensions.iter().filter(is_extended)
    }

    /// `ty`型の、`ident`という名前の関数が、1つに決まらない場合の説明
    pub fn describe_ambiguity(&self, ty: &Type, ident: &str) -> Option<Failure> {
        if ty.arity() == 0 {
            return None;
        }
        let found = self.find_extensions(ty, ident);
        if found.len() < 2 {
            return None;
        }
        let types = found.iter().filter_map(|func| func.extends.as_ref());
        let message = format!(
            "cannot decide which `{ident}` to use, because the type `{ty}` is not known yet, and it is defined for {}",
            join_types(types)
        );
        Some(Failure::new(Code::UnknownType, message))
    }

    /// `ident`という名前の関数が、`ty`型にはないが、`Stack<i32>`のような、型引数の違う型にはある場合の説明
    pub fn suggest_extension(&self, ty: &Type, ident: &str) -> Option<String> {
        let functions = self.extensions.iter().filter_map(|im| {
            let func = im.functions.find(ident)?;
            func.extends.as_ref()
        });
        let types = functions.filter(|other| {
            matches!((other, ty), (Type::Class(..), Type::Class(..)))
                && other.is_same_definition(ty)
        });
        let types = join_types(types);
        (!types.is_empty()).then(|| format!("it is defined only for {types}"))
    }

    /// `impl Stack<i32>`の関数と、同じ型に使える、同じ名前の関数がないかを調べる
    pub fn check_extensions(&self) {
        let mut found: HashMap<_, Vec<Extended>> = HashMap::new();
        for im in &self.extensions {
            let ty = im.self_ty.get_type();
            let Type::Class(_, _, path, name, ..) = &ty else {
                continue;
            };
            let Some(cl) = self.find_class(&ty) else {
                continue;
            };
            let count = im.extension_params.unwrap_or(0);
            let mut names = HashSet::new();
            for func in &im.functions {
                let at = self.at(func.token);
                // 1つの`impl`に同じ名前がある場合は、構文解析で報告している
                if !names.insert(&func.name) {
                    continue;
                }
                if cl.borrow().find_variant(&func.name).is_some() {
                    duplicate_name(at, &func.name);
                    continue;
                }
                let of_all = cl.borrow().find_fn(&func.name).map(|_| cl.borrow().ty());
                let key = (path.clone(), name.clone(), func.name.clone());
                let others = found.entry(key).or_default();
                let mut same = others.iter().filter(|(other, other_count)| {
                    can_be_same((&ty, count), (other, *other_count))
                });
                let other = of_all.or_else(|| same.next().map(|(other, _)| other.clone()));
                if let Some(other) = other {
                    duplicate_name(at, &func.name);
                    at.help(&if other == ty {
                        format!("it is already defined for `{ty}`")
                    } else {
                        format!(
                            "it is already defined for `{other}`, and some types are both `{other}` and `{ty}`"
                        )
                    });
                    continue;
                }
                others.push((ty.clone(), count));
            }
        }
    }
}
