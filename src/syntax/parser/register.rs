//! 項目の登録と、全ての項目を読み終わった後の検査

use crate::analysis::typing::try_op::Fallible;
use crate::dotnet::assembly::assembly_name;
use crate::error::{Location, e0000, e0005};
use crate::program::Program;
use crate::program::assoc::is_assoc_name;
use crate::program::class::LangType;
use crate::program::function::Function;
use crate::program::library::MAX_ANCESTORS;
use crate::program::namespace::{FOREIGN_MODULE, Visibility};
use crate::program::recursion::Endless;
use crate::program::resolve::{Def, NameKind};
use crate::program::traits::StdTrait;
use crate::program::types::Type;
use crate::standard::is_std;
use crate::syntax::item::{Attribute, Item, ItemKind};
use crate::syntax::parser::{DerivedClass, Link, Parser};
use std::cell::RefCell;
use std::collections::BTreeSet;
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

    /// 変数の名前が、`enum`の値の名前と重なっていないかを調べる。`let None = x;`で、
    /// 全ての値が当てはまる変数を宣言してしまわないようにする
    pub(super) fn check_variable_names(&self, program: &Program<'a>) {
        for (path, token) in &self.uppercase_variables {
            let def = program.find_def(path, NameKind::Value);
            let kind = match &def {
                Ok(Def::Constructor(cl, _)) if cl.borrow().newtype.is_some() => Some("a struct"),
                Ok(Def::Variant(..) | Def::Constructor(..)) => Some("a value of an enum"),
                Ok(Def::Fn(func)) if func.is_const => Some("a constant"),
                _ => None,
            };
            if let Some(kind) = kind {
                let at = Location::new(&self.errors, token);
                let name = path.name();
                e0000(at, &format!("`{name}` is {kind}, not a variable"));
                at.help("use another name for the variable, or `match` to compare the value");
            }
        }
    }

    /// `impl`の型引数は、対象の型から決まらなければならない
    pub(super) fn check_impls(&self) {
        for (self_ty, generics, token) in &self.generic_impls {
            let ty = self_ty.get_type();
            let args = ty.type_args();
            // 他の型の場合や、名前が見つからない場合は、既にエラーを報告している
            if !matches!(ty, Type::Class(_, None, ..) | Type::Enum(None, ..))
                || args
                    .iter()
                    .any(|arg| matches!(arg.get_type(), Type::RRIdent(_)))
            {
                continue;
            }
            let at = Location::new(&self.errors, token);
            let mut names = BTreeSet::new();
            let mut rest = args.clone();
            while let Some(arg) = rest.pop() {
                match arg.get_type() {
                    Type::Param(param) => _ = names.insert(param.name),
                    ty => rest.extend(ty.contents().into_iter().cloned()),
                }
            }
            if let Some(param) = generics.iter().find(|param| !names.contains(&param.name)) {
                e0000(
                    at,
                    &format!(
                        "the generic parameter `{}` is not used in `{ty}`",
                        param.name
                    ),
                );
            } else if let Some(name) = names.iter().find(|name| is_assoc_name(name)) {
                e0000(
                    at,
                    &format!("cannot use the associated type `{name}` in the type of an `impl`"),
                );
                at.help("add a generic parameter for it, such as `T` of `impl<I: Iterator<Item = T>, T>`");
            }
        }
    }

    /// `extern`の中で宣言したクラスが、自分自身を継承していないかを調べる。
    /// 誤っているものは、この後で継承元を調べ続けないように、継承していないことにする
    pub(super) fn check_inheritance(&self) {
        for DerivedClass { ty, base, name } in &self.derived_classes {
            let mut ancestors = vec![];
            let mut next = Some(base.get_type());
            let message = loop {
                let Some(ancestor) = next else {
                    break None;
                };
                if ancestor.is_same_definition(ty) {
                    break Some("inherits from itself");
                }
                // 継承元のクラスが、自分自身を継承している。そのクラスの方に報告する
                if (ancestors.iter()).any(|other| ancestor.is_same_definition(other)) {
                    break None;
                }
                if ancestors.len() == MAX_ANCESTORS {
                    break Some("has too many base classes");
                }
                next = ancestor.base();
                ancestors.push(ancestor);
            };
            if let Some(message) = message {
                e0000(
                    Location::new(&self.errors, name),
                    &format!("the class `{}` {message}", name[0].kind),
                );
                base.set_type(Type::Unknown);
            }
        }
    }

    /// 自分自身を直接含む構造体と`enum`は、値を別の場所に入れるようにする。
    /// 値を作れないものと、型引数が大きくなり続ける、同じ型を含むものは、エラーにする
    pub(super) fn check_recursive_structs(&self, program: &Program<'a>) {
        let report = |ty: &Type, message: &dyn Fn(&str) -> String, help: &str| {
            let mut structs = self.structs.iter();
            let Some((_, token)) = structs.find(|(other, _)| other.is_same_definition(ty)) else {
                return;
            };
            let cl = program.find_class(ty);
            let is_enum = cl.is_some_and(|cl| cl.borrow().variants.is_some());
            let kind = if is_enum { "enum" } else { "struct" };
            let at = Location::new(&self.errors, token);
            e0000(at, &message(&format!("the {kind} `{}`", token[0].kind)));
            at.help(help);
        };
        let types = self.structs.iter().map(|(ty, _)| ty.clone());
        let types = types.collect::<Vec<_>>();
        let recursive = program.separate_recursive_fields(&types);
        for (ty, reason) in program.find_endless(&recursive) {
            let (reason, help) = match reason {
                Endless::Field { name, ty } => (
                    format!("its field `{name}` always needs another `{ty}`"),
                    format!("use `Option<{ty}>` or `Vec<{ty}>` for the field"),
                ),
                Endless::Variants => (
                    "all of its variants need another recursive value".to_string(),
                    "add a variant that does not contain the enum".to_string(),
                ),
            };
            let message =
                |name: &str| format!("a value of {name} can never be created, because {reason}");
            report(&ty, &message, &help);
        }
        for ty in types.iter().filter(|ty| program.expands_itself(ty)) {
            let message = |name: &str| {
                format!("{name} contains itself with generic arguments that grow without end")
            };
            let help = "use the same generic arguments as the declaration";
            report(ty, &message, help);
        }
    }

    pub(super) fn check_main(&self, program: &Program<'a>) {
        // 構文エラーで`main`まで解析できなかった場合や、戻り値の型が誤っている場合は、表示しない
        if self.errors.borrow().any_deny() {
            return;
        }
        if let Some(main) = program.main() {
            let at = Location::new(&self.errors, self.main_rettype);
            self.check_result(program, &main, at, "`main`");
        } else if program.tests.is_none() {
            let message = format!("`main` function not found in `{}`", self.source.file.path);
            e0000(self.at(0..0), &message);
        }
        for test in program.tests.iter().flatten() {
            let func = program.test_fn(test);
            let at = Location::new(&self.errors, func.token);
            self.check_result(program, &func, at, &format!("the test `{}`", test.name));
        }
    }

    /// エントリーポイントから呼び出す関数の、戻り値の型を調べる。`name`は、エラーに表示する名前
    fn check_result(&self, program: &Program<'a>, func: &Function<'a>, at: Location, name: &str) {
        let rettype = func.rettype.get_type();
        match Fallible::from_type(&rettype) {
            _ if rettype == Type::Unit => (),
            Some(Fallible::Result) if rettype.type_args()[0].is_type(&Type::Unit) => {
                let error = rettype.type_args()[1].get_type();
                if !program.implements(&error, StdTrait::Display) {
                    e0000(
                        at,
                        &format!("the trait `Display` is not implemented for `{error}`"),
                    );
                    at.help(&format!(
                        "the error that {name} returns is shown with `Display`"
                    ));
                }
            }
            _ => e0000(
                at,
                &format!("{name} can only return `()` or `Result<(), E>`"),
            ),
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
                Ok(Def::Class(cl))
                    if !impl_item.is_foreign && impl_item.extension_params.is_some() =>
                {
                    let cl = cl.borrow();
                    let args = impl_item.path.generics_from_end(0);
                    // 型引数の数が違う場合のエラーは、`Program::resolve_type`で報告する
                    if let Some(args) = args.filter(|args| args.len() == cl.generics.len()) {
                        let ty = cl.ty().instantiate(args);
                        for func in &mut impl_item.functions {
                            Rc::get_mut(func).unwrap().extends = Some(ty.clone());
                        }
                        program.extensions.push(impl_item);
                    }
                }
                Ok(Def::Class(cl)) if cl.borrow().reference.is_some() == impl_item.is_foreign => {
                    for func in impl_item.functions.iter().filter(|func| !func.is_ctor) {
                        if cl.borrow().find_fn(&func.name).is_some()
                            || cl.borrow().find_variant(&func.name).is_some()
                        {
                            e0005(Location::new(&self.errors, func.token), &func.name);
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
                            e0005(Location::new(&self.errors, func.token), &func.name);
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
                Ok(Def::Alias(alias)) => {
                    let name = &alias.name;
                    e0000(
                        at,
                        &format!("cannot write `impl` for the type alias `{name}`"),
                    );
                    at.help("write the name of the type itself");
                }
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
                if ns.find_item(&cl.name, NameKind::Type).is_some()
                    || cl.newtype.is_some() && ns.find_fn(&cl.name).is_some()
                {
                    report_duplicated(&cl.name);
                }
                // 入れ子のクラスの重複は、`Parser::parse_item_class`で調べている
                let mut pending = vec![cl];
                while let Some(mut cl) = pending.pop() {
                    pending.append(&mut cl.nested_class);
                    let is_foreign = cl.reference.is_some() || cl.is_nested();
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
                if ns.find_item(&f.name, NameKind::Value).is_some() {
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
            ItemKind::Alias(mut alias) => {
                alias.vis = item.vis;
                if ns.find_item(&alias.name, NameKind::Type).is_some() {
                    report_duplicated(&alias.name);
                }
                let alias = Rc::new(alias);
                ns.aliases.push(Rc::clone(&alias));
                program.aliases.push(alias);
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
                // 正しくない指定は報告済みなので、.NETのライブラリを読み込む時に、別のエラーの原因にならないようにする
                let is_valid = |attr: &Attribute| {
                    let name = attr.find_item("link").and(attr.find_value("name"));
                    name.is_some_and(|name| self.links.iter().any(|link| link.name == *name))
                };
                program
                    .references
                    .extend(item.attrs.into_iter().filter(is_valid));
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
