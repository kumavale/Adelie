//! 項目の登録と、全ての項目を読み終わった後の検査

use crate::dotnet::assembly::assembly_name;
use crate::error::{Location, e0000, e0005};
use crate::program::Program;
use crate::program::assoc::is_assoc_name;
use crate::program::class::{Class, ClassKind, LangType};
use crate::program::namespace::{FOREIGN_MODULE, Visibility};
use crate::program::resolve::{Def, NameKind};
use crate::program::types::Type;
use crate::standard::is_std;
use crate::syntax::item::{Item, ItemKind};
use crate::syntax::parser::{Link, Parser};
use std::cell::RefCell;
use std::collections::HashSet;
use std::rc::Rc;

impl<'a> Parser<'a> {
    /// `#[link(name="...")]`で指定した`.dll`があるかを調べる
    pub(super) fn check_links(&self, program: &Program<'a>) {
        let Some(first) = self.links.first() else {
            return;
        };
        if let Err(message) = program.linked() {
            e0000(Location::new(&self.errors, first.token), message);
            return;
        }
        for Link { name, token, .. } in self.links.iter().filter(|link| link.is_empty) {
            let at = Location::new(&self.errors, token);
            if program.dir.join(name).is_file() {
                continue;
            }
            match program.library() {
                Ok(library) if library.assemblies().has_assembly(assembly_name(name)) => (),
                Ok(_) => {
                    e0000(at, &format!("file not found: `{name}`"));
                    at.help(&format!(
                        "the path is relative to the directory of `{}`",
                        self.source.file.path
                    ));
                }
                Err(message) => e0000(at, message),
            }
        }
    }

    /// 型引数のある構造体の`impl`は、全ての型引数に対して書かなければならない
    pub(super) fn check_impls(&self) {
        for (self_ty, generics, token) in &self.generic_impls {
            let ty = self_ty.get_type();
            let args = ty.type_args();
            // 他の型の場合や、名前が見つからない場合は、既にエラーを報告している
            if !matches!(ty, Type::Class(_, None, ..))
                || args.is_empty()
                || args
                    .iter()
                    .any(|arg| matches!(arg.get_type(), Type::RRIdent(_)))
            {
                continue;
            }
            let at = Location::new(&self.errors, token);
            let names = args.iter().filter_map(|arg| {
                if let Type::Param(param) = arg.get_type() {
                    Some(param.name)
                } else {
                    None
                }
            });
            let names = names
                .filter(|name| !is_assoc_name(name))
                .collect::<HashSet<_>>();
            if names.len() != args.len() {
                let Type::Class(_, _, _, name, ..) = &ty else {
                    unreachable!()
                };
                let params = (0..args.len())
                    .map(|i| {
                        if args.len() == 1 {
                            "T".to_string()
                        } else {
                            format!("T{}", i + 1)
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                e0000(
                    at,
                    &format!(
                        "cannot write `impl` for the specific type `{ty}` of a generic struct"
                    ),
                );
                at.help(&format!(
                    "write it for all types: `impl<{params}> {name}<{params}>`"
                ));
            } else if let Some(param) = generics.iter().find(|param| !names.contains(&param.name)) {
                e0000(
                    at,
                    &format!(
                        "the generic parameter `{}` is not used in `{ty}`",
                        param.name
                    ),
                );
            }
        }
    }

    /// 自分自身を直接含む構造体と`enum`は、大きさが決まらない
    pub(super) fn check_recursive_structs(&self, program: &Program<'a>) {
        for (ty, token) in &self.structs {
            if program.embeds_itself(ty) {
                let at = Location::new(&self.errors, token);
                let kind = if program
                    .find_class(ty)
                    .is_some_and(|cl| cl.borrow().variants.is_some())
                {
                    "enum"
                } else {
                    "struct"
                };
                e0000(
                    at,
                    &format!(
                        "the {kind} `{}` contains itself, so its size is infinite",
                        token[0].kind
                    ),
                );
                at.help("put the value in `Box` or `Vec`");
            }
        }
    }

    pub(super) fn check_main(&self, program: &Program<'a>) {
        let namespace = program.namespace.borrow();
        // 構文エラーで`main`まで解析できなかった場合は、表示しない
        if namespace.find_fn("main").is_none() && !self.errors.borrow().any_deny() {
            let message = format!("`main` function not found in `{}`", self.source.file.path);
            e0000(self.at(0..0), &message);
        }
    }

    /// `impl`の関数を、対象の型に登録する。`impl`は、対象の型より前や、別のモジュールに書いてもよい
    pub(super) fn register_impls(&mut self, program: &mut Program<'a>) {
        for (mut impl_item, token) in std::mem::take(&mut self.impls) {
            let at = Location::new(&self.errors, &token[1..]);
            match program.find_def(&impl_item.path, NameKind::Type) {
                Ok(Def::Class(cl))
                    if is_std(&cl.borrow().path) && !is_std(&impl_item.path.scope) =>
                {
                    e0000(
                        at,
                        &format!(
                            "cannot write `impl` for `{}`, which is defined in the standard library",
                            cl.borrow().name
                        ),
                    );
                }
                Ok(Def::Class(cl)) if cl.borrow().reference.is_some() == impl_item.is_foreign => {
                    for func in impl_item.functions.iter().filter(|func| !func.is_ctor) {
                        if cl.borrow().find_fn(&func.name).is_some()
                            || cl.borrow().find_variant(&func.name).is_some()
                        {
                            e0005(Location::new(&self.errors, token), &func.name);
                        }
                    }
                    cl.borrow_mut().impls.push(Rc::new(impl_item));
                }
                Ok(Def::Class(cl)) => {
                    let name = &cl.borrow().name;
                    e0000(
                        at,
                        &format!(
                            "`impl` for `{name}` must be {} `extern` blocks",
                            if impl_item.is_foreign {
                                "outside"
                            } else {
                                "inside"
                            }
                        ),
                    );
                }
                Ok(Def::Enum(ed)) if ed.reference.is_some() => e0000(
                    at,
                    &format!(
                        "cannot write `impl` for `{}`, which is a .NET type",
                        ed.ty()
                    ),
                ),
                Ok(Def::Enum(ed)) if is_std(&ed.path) && !is_std(&impl_item.path.scope) => {
                    e0000(
                        at,
                        &format!(
                            "cannot write `impl` for `{}`, which is defined in the standard library",
                            ed.name
                        ),
                    );
                }
                Ok(Def::Enum(ed)) => {
                    impl_item.self_ty.set_type(ed.ty());
                    for func in &mut impl_item.functions {
                        if ed.fields.iter().any(|field| field.name == func.name)
                            || program.find_extension(&ed.ty(), &func.name).is_some()
                        {
                            e0005(Location::new(&self.errors, token), &func.name);
                        }
                        Rc::get_mut(func).unwrap().extends = Some(ed.ty());
                    }
                    program.extensions.push(impl_item);
                }
                Ok(Def::LibraryType(types)) => e0000(
                    at,
                    &format!(
                        "cannot write `impl` for `{}`, which is a .NET type",
                        types[0]
                    ),
                ),
                // 型が見つからない場合のエラーは、`Program::resolve_type`で報告する
                _ => (),
            }
        }
    }

    /// 解析した要素を、プログラムの名前空間に登録する
    pub(super) fn register_items(&self, program: &mut Program<'a>, items: Vec<Item<'a>>) {
        for item in items {
            self.register_item(program, item);
        }
    }

    fn register_item(&self, program: &mut Program<'a>, item: Item<'a>) {
        let namespace = Rc::clone(&program.current_namespace);
        let mut ns = namespace.borrow_mut();
        let report_duplicated =
            |name: &str| e0005(Location::new(&self.errors, &item.token[..2]), name);
        match item.kind {
            ItemKind::Class(mut cl) => {
                cl.vis = item.vis;
                if is_std(&cl.path) {
                    cl.lang = item
                        .attrs
                        .iter()
                        .filter(|attr| attr.find_item("lang").is_some())
                        .find_map(|attr| LangType::from_name(attr.find_value("name")?));
                }
                let is_nested = |cl: &Class| matches!(cl.kind, ClassKind::NestedClass(_));
                for cl in std::mem::take(&mut cl.nested_class).into_iter().chain([cl]) {
                    // 入れ子のクラスは、同じ名前の普通のクラスがあってもよい
                    let has_same_class = ns.classes.iter().any(|other| {
                        other.borrow().name == cl.name
                            && is_nested(&other.borrow()) == is_nested(&cl)
                    });
                    if has_same_class
                        || !is_nested(&cl)
                            && (ns.find_enum(&cl.name).is_some()
                                || ns.find_trait(&cl.name).is_some()
                                || ns.find_child(&cl.name).is_some())
                    {
                        report_duplicated(&cl.name);
                    }
                    let is_foreign = cl.reference.is_some();
                    let cl = Rc::new(RefCell::new(cl));
                    ns.push_class(Rc::clone(&cl));
                    if is_foreign {
                        program.foreign_classes.push(cl);
                    }
                }
            }
            ItemKind::Enum(mut ed) => {
                ed.vis = item.vis;
                if ns.find_item(&ed.name, NameKind::Type).is_some() {
                    report_duplicated(&ed.name);
                }
                ns.push_enum(ed);
            }
            ItemKind::Fn(mut f) => {
                f.vis = item.vis;
                if ns.find_fn(&f.name).is_some() {
                    report_duplicated(&f.name);
                }
                ns.push_fn(*f);
            }
            ItemKind::Trait(mut tr) => {
                tr.vis = item.vis;
                if ns.find_item(&tr.name, NameKind::Type).is_some() {
                    report_duplicated(&tr.name);
                }
                let tr = Rc::new(tr);
                ns.traits.push(Rc::clone(&tr));
                program.traits.push(tr);
            }
            ItemKind::Impl | ItemKind::Use => (),
            ItemKind::Mod(name, items) => {
                let is_foreign = ns.is_foreign;
                // .NETの名前空間は、複数の`extern`に分けて書ける
                if !is_foreign && ns.find_item(&name, NameKind::Type).is_some() {
                    report_duplicated(&name);
                }
                drop(ns);
                self.register_mod(program, &name, item.vis, items, is_foreign);
            }
            ItemKind::ForeignMod(items) => {
                drop(ns);
                program.references.extend(
                    item.attrs
                        .into_iter()
                        .filter(|attr| attr.find_item("link").is_some()),
                );
                self.register_mod(program, FOREIGN_MODULE, Visibility::PUBLIC, items, true);
            }
        }
    }

    pub(super) fn register_mod(
        &self,
        program: &mut Program<'a>,
        name: &str,
        vis: Visibility,
        items: Vec<Item<'a>>,
        is_foreign: bool,
    ) {
        program.enter_namespace(name);
        program.current_namespace.borrow_mut().is_foreign = is_foreign;
        program.current_namespace.borrow_mut().vis = vis;
        self.register_items(program, items);
        program.leave_namespace();
    }
}
