//! モジュール、型、関数ごとに、型検査とコード生成を行う

use crate::analysis::borrow::check_borrows;
use crate::analysis::flow::{Check, check_flow};
use crate::analysis::object::expand_objects;
use crate::analysis::typing::closure::closure_returns_unit;
use crate::analysis::typing::index::choose_index_fns;
use crate::analysis::typing::infer::infer_function;
use crate::analysis::typing::try_op::{Fallible, is_result};
use crate::codegen::call::{push_il_call_runtime, push_il_static, report_result_type};
use crate::codegen::check::{check_dropped, push_il_result};
use crate::codegen::control::{REMOVE_SEMICOLON, is_discarded, suggest_rettype};
use crate::codegen::debug::{at_span, body_span};
use crate::codegen::drops::{
    begin_function, declare_owned, end_function, enter_statement, expand, leave_scope,
};
use crate::codegen::dyn_trait::gen_dyn;
use crate::codegen::equality::gen_equality;
use crate::codegen::gen_il;
use crate::codegen::glue::gen_glue;
use crate::codegen::il::{Il, IlClass, IlClassKind, IlEnum, IlFunc, IlFuncKind, IlManifest};
use crate::codegen::inst::{IlField, Inst};
use crate::codegen::operator::new_box;
use crate::codegen::pattern::variant_tag;
use crate::codegen::reference::push_il_reborrow;
use crate::codegen::shared::gen_shared_fns;
use crate::codegen::size::{check_sizes, use_type};
use crate::codegen::stack::{MAX_STACK, max_stack};
use crate::codegen::trait_item::{gen_trait, gen_trait_functions, gen_trait_impl, within_function};
use crate::codegen::unit::push_il_unit;
use crate::dotnet::assembly::{Framework, WINDOWS_DESKTOP, assembly_name};
use crate::dotnet::{Dependencies, GUI_ASSEMBLIES, LinkedFile, default_frameworks};
use crate::error::{Code, Fix, Result, mismatched_types, report_error};
use crate::program::callee::Callee;
use crate::program::class::{Class, EnumDef, VARIANT_TAG, slot_name};
use crate::program::drops::NeedsDrop;
use crate::program::function::{Capture, Closure, Function};
use crate::program::il_types::{
    SHARED_DELEGATE, STATIC_CLASS, il_class_name, il_name, il_type_name,
};
use crate::program::namespace::{NameSpace, is_block};
use crate::program::object::{Object, ObjectKind, SymbolTable};
use crate::program::traits::{Bound, StdTrait};
use crate::program::types::{RRType, Type, TypeParam};
use crate::program::{Declaration, Program, Reached};
use crate::standard::{STD_MODULE, is_std};
use crate::syntax::ast::{Access, Node, NodeKind};
use crate::syntax::pattern::MatchKind;
use crate::testing::{self, TestFn};
use std::cell::RefCell;
use std::collections::HashSet;
use std::rc::Rc;

/// プログラム全体のILを生成する。エラーがある場合は、`program.errors`に報告して、途中までの結果を返す
pub fn gen_program(program: &Program) -> Il {
    let mut il = Il {
        manifest: gen_manifest(program),
        enums: vec![],
        classes: vec![],
        resource: Rc::clone(&program.resource.data),
    };
    gen_namespace(program, &mut il, &program.namespace.borrow(), &[]);
    let extended = program
        .extensions
        .iter()
        .flat_map(|im| &im.functions)
        .filter(|func| !is_std(&func.path));
    let funcs = gen_functions(program, &mut il, extended, |func| func.il_name());
    if !funcs.is_empty() {
        il.classes.push(gen_static_class(funcs));
    }
    program
        .traits
        .iter()
        .filter(|tr| !is_std(&tr.path))
        .for_each(|tr| gen_trait(program, &mut il, tr));
    program
        .trait_impls
        .iter()
        .filter(|im| !is_std(&im.scope))
        .for_each(|im| gen_trait_impl(program, &mut il, im));
    (program.used_dyn_types().iter()).for_each(|of| gen_dyn(program, &mut il, of));
    // 出力しないので、残りは生成しない。標準ライブラリの中には、プログラムの間違いによるエラーはない
    if program.errors.borrow().any_deny() {
        return il;
    }
    gen_std(program, &mut il);
    if !program.errors.borrow().any_deny() {
        check_sizes(program);
    }
    let adapters = program.adapters.take();
    if !adapters.is_empty() {
        il.classes.push(gen_static_class(
            adapters.iter().map(|adapter| adapter.gen_il()).collect(),
        ));
    }
    let shared_fns = program.shared_fns.take();
    if !shared_fns.is_empty() {
        il.classes.push(gen_shared_fns(&shared_fns));
    }
    let uses_drop = program.uses_drop.get();
    il.classes
        .iter_mut()
        .for_each(|class| expand(class, uses_drop));
    il.remove_unused_std();
    let used_assemblies = il.used_assemblies();
    if let Some(library) = program.loaded_library() {
        let mut used = used_assemblies
            .iter()
            .filter(|name| library.assemblies().has_assembly(name))
            .collect::<Vec<_>>();
        used.sort();
        used.iter()
            .for_each(|name| il.manifest.push_asm(name, None));
    }
    let uses_windows_desktop = frameworks(program, &used_assemblies)
        .iter()
        .any(|framework| framework.name == WINDOWS_DESKTOP);
    for func in il.classes.iter_mut().flat_map(|class| &mut class.funcs) {
        func.is_sta_thread = func.is_entrypoint && uses_windows_desktop;
    }
    il
}

/// `used_assemblies`を使うプログラムの実行に必要なフレームワーク
fn frameworks(program: &Program, used_assemblies: &HashSet<String>) -> Vec<Framework> {
    program
        .loaded_library()
        .and_then(|library| library.frameworks(used_assemblies))
        .unwrap_or_else(|| default_frameworks(used_assemblies))
}

/// 生成したILを実行するために必要なもの
pub fn dependencies(program: &Program, il: &Il) -> Dependencies {
    let used_assemblies = il.used_assemblies();
    Dependencies {
        frameworks: frameworks(program, &used_assemblies),
        is_gui: GUI_ASSEMBLIES
            .iter()
            .any(|name| used_assemblies.contains(*name)),
        assemblies: program
            .linked()
            .unwrap_or_default()
            .iter()
            .map(|linked| LinkedFile {
                path: linked.path.clone(),
                version: linked.meta.assembly_version(),
            })
            .collect(),
        natives: vec![],
        embedded: program.resource.files.clone(),
        licenses: None,
    }
}

fn gen_manifest(program: &Program) -> IlManifest {
    let mut manifest = IlManifest::new(&program.name);

    // 内部で使用
    manifest.push_asm("System.Runtime", None);
    manifest.push_asm("System.Console", None);
    manifest.push_asm("System.Collections", None);
    manifest.push_asm("adelie_std", None);

    // externブロックで使用
    for link in &program.references {
        manifest.push_asm(assembly_name(&link.name), link.public_key_token);
    }

    manifest
}

fn gen_namespace<'a>(
    program: &Program<'a>,
    il: &mut Il,
    namespace: &NameSpace<'a>,
    path: &[String],
) {
    if namespace.is_foreign || namespace.name == STD_MODULE {
        return;
    }
    for cl in &namespace.classes {
        let cl = cl.borrow();
        let funcs = gen_functions(
            program,
            il,
            cl.impls.iter().flat_map(|im| &im.functions),
            |func| func.name.clone(),
        );
        let funcs = [funcs, gen_equality(program, &cl)].concat();
        il.classes
            .push(gen_struct(&cl, funcs, gen_glue(program, &cl)));
    }
    il.enums
        .extend(namespace.enums.iter().map(|ed| gen_enum(ed, path)));

    let mut funcs = gen_functions(program, il, &namespace.functions, |func| {
        il_name(path, &func.name)
    });
    if path.is_empty() {
        funcs.extend(gen_entrypoint(program));
    }
    // `use`だけがあるブロックには、出力するものがない
    if !is_block(&namespace.name) || !funcs.is_empty() {
        il.classes.push(gen_static_class(funcs));
    }

    for child in &namespace.children {
        let child = child.borrow();
        gen_namespace(
            program,
            il,
            &child,
            &[path, std::slice::from_ref(&child.name)].concat(),
        );
    }
}

/// `main`以外の関数が必要な場合の、エントリーポイント
fn gen_entrypoint(program: &Program) -> Option<IlFunc> {
    let insts = match &program.tests {
        Some(tests) => gen_tests(program, tests)?,
        None => gen_fallible_main(program)?,
    };
    Some(IlFunc {
        // 名前には使えない文字を入れて、プログラムの関数と同じ名前にならないようにする
        name: "<main>".to_string(),
        kind: IlFuncKind::Normal,
        is_static: true,
        is_entrypoint: true,
        is_sta_thread: false,
        is_inline: false,
        generics: vec![],
        rettype: Type::Unit.to_il_rettype(),
        params: vec![],
        locals: vec![],
        insts,
        slots: vec![],
    })
}

/// `main`が`Result<(), E>`を返す場合は、`main`を呼び出して、`Err`の場合はエラーを表示する
fn gen_fallible_main(program: &Program) -> Option<Vec<Inst>> {
    let main = program.main()?;
    let error = result_error(&main)?;
    within_function(program, &main, || {
        let at = program.at(main.token);
        push_il_call_runtime(at, program, "init_console", &[]).ok()?;
        push_il_static(program, Inst::Call, &Callee::new(&main, None));
        push_il_call_runtime(at, program, "finish_main", &[&error]).ok()?;
        Some(program.drain_il_insts())
    })
}

/// `adelie test`では、プログラムの引数にした番号のテストを呼び出す
fn gen_tests(program: &Program, tests: &[TestFn]) -> Option<Vec<Inst>> {
    let mut insts = vec![];
    for (i, test) in tests.iter().enumerate() {
        let func = program.test_fn(test);
        let error = result_error(&func);
        insts.extend(within_function(program, &func, || {
            let at = program.at(func.token);
            let label = format!("IL_test{i}");
            if i == 0 {
                push_il_call_runtime(at, program, "init_console", &[]).ok()?;
            }
            program.push_il(Inst::LdcI4(i.try_into().ok()?));
            push_il_call_runtime(at, program, "test::is_selected", &[]).ok()?;
            program.push_il(Inst::Brfalse(label.clone()));
            push_il_static(program, Inst::Call, &Callee::new(&func, None));
            program.push_il(Inst::LdcI4(testing::PASSED));
            if let Some(error) = &error {
                push_il_call_runtime(at, program, "test::finish_result", &[error]).ok()?;
            } else {
                push_il_call_runtime(at, program, "test::finish", &[]).ok()?;
            }
            program.push_il_label(&label);
            Some(program.drain_il_insts())
        })?);
    }
    insts.push(Inst::Ret);
    Some(insts)
}

/// `Result<(), E>`を返す関数の場合は、`E`の型
fn result_error(func: &Function) -> Option<Type> {
    match &func.rettype.get_type().type_args()[..] {
        [_, error] => Some(error.get_type()),
        _ => None,
    }
}

/// 標準ライブラリのうち、使ったもの。それを生成する時に、さらに別のものを使うこともある
fn gen_std(program: &Program, il: &mut Il) {
    let mut structs = vec![];
    let mut methods = vec![];
    let mut static_funcs = vec![];
    while let Some(reached) = program.next_reached() {
        match reached {
            Reached::Class(cl) => {
                let glue = gen_glue(program, &cl.borrow());
                let equality = gen_equality(program, &cl.borrow());
                structs.push((cl, equality, glue));
            }
            Reached::Enum(ed) => il.enums.push(gen_enum(&ed, &ed.path)),
            Reached::Fn(func) => {
                static_funcs.extend(gen_functions(program, il, [&func], |func| func.il_name()))
            }
            Reached::AssociatedFn(cl, func) => methods.push((
                cl,
                gen_functions(program, il, [&func], |func| func.name.clone()),
            )),
            Reached::FinalFn(tr, func) => {
                static_funcs.extend(gen_functions(program, il, [&func], |func| {
                    tr.il_default_name(&func.name)
                }))
            }
            Reached::Trait(tr) => gen_trait(program, il, &tr),
            Reached::TraitImpl(im) => gen_trait_impl(program, il, &im),
        }
    }
    il.classes
        .extend(structs.into_iter().map(|(cl, equality, glue)| {
            let funcs = methods
                .iter()
                .filter(|(owner, _)| Rc::ptr_eq(owner, &cl))
                .flat_map(|(_, funcs)| funcs.clone())
                .chain(equality)
                .collect();
            gen_struct(&cl.borrow(), funcs, glue)
        }));
    if !static_funcs.is_empty() {
        il.classes.push(gen_static_class(static_funcs));
    }
}

/// 型に属さない関数を入れるクラス。ILでは、同じ名前のクラスは1つにまとまる
pub(super) fn gen_static_class(funcs: Vec<IlFunc>) -> IlClass {
    IlClass {
        name: STATIC_CLASS.to_string(),
        generics: vec![],
        kind: IlClassKind::Static,
        interfaces: vec![],
        fields: vec![],
        funcs,
        glue: vec![],
    }
}

/// 型や関数の宣言に書く型引数
pub(super) fn gen_generics(generics: &[TypeParam]) -> Vec<String> {
    generics
        .iter()
        .map(|param| format!("'{}'", param.name))
        .collect()
}

/// 条件の実装を受け取る型引数。`convert`は、条件に含まれる型引数を番号で表す関数
pub(super) fn gen_bounds(
    program: &Program,
    bounds: &[Bound],
    convert: impl Fn(&RRType) -> RRType,
) -> Vec<String> {
    let interface = |bound: &Bound| {
        program.il_interface(
            &bound.of_trait,
            &bound.trait_args().iter().map(&convert).collect::<Vec<_>>(),
        )
    };
    bounds
        .iter()
        .map(|bound| format!("({}) '{}'", interface(bound), bound.witness.name))
        .collect()
}

/// `glue`は、`gen_glue`で生成した関数
fn gen_struct(cl: &Class, mut funcs: Vec<IlFunc>, glue: Vec<IlFunc>) -> IlClass {
    let mut fields = gen_fields(&cl.field);
    if let Some(variants) = &cl.variants {
        fields.push(format!(".field public int32 '{VARIANT_TAG}'"));
        fields.extend(
            cl.slots()
                .0
                .iter()
                .enumerate()
                .map(|(i, ty)| format!(".field public {} '{}'", ty.to_ilstr(), slot_name(i))),
        );
        funcs.extend((0..variants.len()).map(|index| gen_constructor(cl, index)));
    }
    if cl.newtype.is_some() {
        funcs.push(gen_constructor(cl, 0));
    }
    if fields.is_empty() {
        // フィールドのない構造体を、`try`のある関数の間で渡すと、.NET 11.0の最適化の不具合で異常終了することがある。
        // 何もなくても1バイトになるので、大きさは変わらない
        fields.push(".field private uint8 '<empty>'".to_string());
    }
    IlClass {
        name: il_class_name(&cl.path, &cl.name, cl.generics.len()),
        generics: gen_generics(&cl.generics),
        kind: IlClassKind::Struct,
        interfaces: vec![],
        fields,
        funcs,
        glue,
    }
}

/// フィールドの値を受け取って、`Class::variant`の`index`番目の値を作る関数
fn gen_constructor(cl: &Class, index: usize) -> IlFunc {
    let variant = cl.variant(index);
    let ty = cl.ty();
    let value = "0".to_string();
    let mut insts = vec![];
    let names: Vec<String> = if cl.variants.is_some() {
        insts.extend([
            Inst::Ldloca(value.clone()),
            Inst::LdcI4(index as i32),
            Inst::Stfld(variant_tag(&ty)),
        ]);
        cl.slots().1[index].iter().map(|i| slot_name(*i)).collect()
    } else {
        cl.field_names()
    };
    for (i, (field, name)) in variant.fields.iter().zip(names).enumerate() {
        let stored = field.borrow().stored_ty();
        insts.extend([Inst::Ldloca(value.clone()), Inst::Ldarg(i)]);
        if field.borrow().is_indirect {
            insts.push(new_box(&stored.get_type()));
        }
        insts.push(Inst::Stfld(IlField {
            ty: stored.to_declared().to_ilstr(),
            owner: ty.to_il_owner(),
            name,
        }));
    }
    insts.push(Inst::Ldloc(value));
    IlFunc {
        name: variant.constructor.name.clone(),
        kind: IlFuncKind::Normal,
        is_static: true,
        is_entrypoint: false,
        is_sta_thread: false,
        // 展開しないと、`Option`を返す`Iterator::next`を繰り返す場合などに、遅くなる
        is_inline: true,
        generics: vec![],
        rettype: ty.to_il_rettype(),
        params: variant
            .fields
            .iter()
            .map(|field| typed_name(&field.borrow()))
            .collect(),
        locals: vec![format!("{} 'value'", ty.to_ilstr())],
        insts,
        slots: vec![],
    }
}

fn gen_fields(field: &SymbolTable) -> Vec<String> {
    field
        .objs
        .iter()
        .map(|obj| obj.borrow())
        .map(|obj| {
            format!(
                ".field public {} '{}'",
                obj.stored_ty().to_ilstr(),
                obj.name
            )
        })
        .collect()
}

/// 変数の宣言に使う、型と名前
fn typed_name(obj: &Object) -> String {
    let ty = if obj.cell.is_some() {
        obj.ty.get_type().to_il_cell()
    } else if obj.holds_address() {
        obj.ty.get_type().to_il_address()
    } else {
        obj.ty.to_ilstr()
    };
    format!("{ty} '{}'", obj.name)
}

fn gen_enum(ed: &EnumDef, path: &[String]) -> IlEnum {
    let name = il_type_name(path, &ed.name);
    let mut fields = vec![".field public specialname rtspecialname int32 '<>value__'".to_string()];
    for field in &ed.fields {
        fields.push(format!(
            ".field public static literal valuetype '{}' '{}' = int32({})",
            name, field.name, field.value
        ));
    }
    IlEnum { name, fields }
}

/// 関数を生成する。その中のクロージャは、`il`に追加する
pub(super) fn gen_functions<'f, 'a: 'f>(
    program: &Program<'a>,
    il: &mut Il,
    funcs: impl IntoIterator<Item = &'f Rc<Function<'a>>>,
    name: impl Fn(&Function) -> String,
) -> Vec<IlFunc> {
    gen_trait_functions(program, il, funcs, name, |_| false)
}

/// 生成した関数の中のクロージャ。クロージャを生成する時に、その中のクロージャが見つかることもある
pub(super) fn gen_closures(program: &Program) -> Vec<IlClass> {
    let next = || program.created_closures.borrow_mut().pop();
    std::iter::from_fn(next)
        .filter_map(|closure| gen_closure(program, closure))
        .collect()
}

fn gen_closure<'a>(program: &Program<'a>, closure: Rc<Closure<'a>>) -> Option<IlClass> {
    program.current_closure.replace(Some(Rc::clone(&closure)));
    let mut fields = closure
        .captures
        .iter()
        .map(|capture| {
            let obj = capture.obj.borrow();
            program.localize_il(format!(
                ".field public {} '{}'",
                obj.ty.get_type().to_il_cell(),
                obj.capture_name()
            ))
        })
        .collect::<Vec<_>>();
    if closure.is_shared() {
        fields.push(program.localize_il(format!(
            ".field public static {} '{SHARED_DELEGATE}'",
            closure.ty.get_type().to_ilstr()
        )));
    }
    program
        .returns_unit
        .set(closure_returns_unit(program, &closure));
    let func = gen_function(program, &closure.func, "invoke".to_string());
    program.current_closure.replace(None);
    let bounds = program.bounds.borrow();
    let generics = closure
        .generics
        .iter()
        .map(
            |param| match bounds.iter().find(|bound| bound.witness == *param) {
                Some(bound) => gen_bounds(program, std::slice::from_ref(bound), |ty| {
                    closure.to_declared(ty)
                })
                .remove(0),
                None => gen_generics(std::slice::from_ref(param)).remove(0),
            },
        )
        .collect();
    Some(IlClass {
        name: closure.func.name.clone(),
        generics,
        kind: IlClassKind::Closure,
        interfaces: vec![],
        fields,
        funcs: vec![func?],
        glue: vec![],
    })
}

/// 関数の本体`body`の先頭にある、`(a, b): (i32, i32)`のような仮引数`param`の値を変数に入れる文を取り出す
fn take_param_pattern<'a>(body: &mut Node<'a>, param: &Rc<RefCell<Object>>) -> Option<Node<'a>> {
    let NodeKind::Block { stmts } = &mut body.kind else {
        return None;
    };
    let NodeKind::LetPattern {
        kind: MatchKind::Param,
        init,
        ..
    } = &stmts.first()?.kind
    else {
        return None;
    };
    let is_same = matches!(&init.kind, NodeKind::Variable { obj } if Rc::ptr_eq(obj, param));
    is_same.then(|| stmts.remove(0))
}

/// エラーがある場合は`None`を返す。他の関数のエラーも表示するために、ここでは終了しない
pub(super) fn gen_function(program: &Program, func: &Function, name: String) -> Option<IlFunc> {
    let err_count = program.errors.borrow().err_count();
    let has_error = || program.errors.borrow().err_count() != err_count;
    func.symbol_table.borrow_mut().repair_offset();
    let locals = func
        .symbol_table
        .borrow()
        .objs
        .iter()
        .filter(|obj| obj.borrow().kind == ObjectKind::Local)
        .map(Rc::clone)
        .collect::<Vec<_>>();

    // 値を返す場合は、`gen_entrypoint`で作る関数がエントリーポイントになる
    let is_entrypoint = program.tests.is_none()
        && (program.main()).is_some_and(|main| std::ptr::addr_eq(&*main, func))
        && func.rettype.is_type(&Type::Unit);

    begin_function(program);
    let mut body = func.statements.borrow().clone();
    let rettype: Result<RRType> = program.with_body(|| {
        if is_entrypoint {
            push_il_call_runtime(program.at(func.token), program, "init_console", &[])?;
        }
        for param in &func.symbol_table.borrow().objs {
            if !param.borrow().is_param() {
                continue;
            }
            declare_owned(program, &param.borrow());
            // パターンの変数は、後ろの仮引数より後に後始末する
            if let Some(pattern) = take_param_pattern(&mut body, param) {
                enter_statement(program);
                gen_il(pattern, program, Access::Value)?;
                leave_scope(program);
            }
        }
        let span = body_span(program, &body);
        let ty = at_span(program, span, || gen_il(body, program, Access::Value))?.get_type();
        let expect = func.rettype.get_type();
        if ty.erased_as(&expect).is_some() {
            let ty = push_il_result(program, func.result_token(), &expect, &ty);
            return Ok(RRType::new(ty));
        }
        if matches!(ty, Type::Ptr(..)) && expect.accepts(&ty) {
            push_il_reborrow(program, &expect, &ty);
            return Ok(RRType::new(expect));
        }
        Ok(RRType::new(ty))
    });
    let slots = end_function(program);
    if program.returns_unit.get() && rettype.as_ref().is_ok_and(|ty| ty.is_type(&Type::Unit)) {
        push_il_unit(program);
    }
    let insts = program.drain_il_insts();
    if has_error() {
        return None;
    }
    let (expect, actual) = (
        func.rettype.get_type(),
        rettype.expect("codegen failed without errors").get_type(),
    );
    if actual != Type::Never && expect != actual {
        let at = program.at(func.result_token());
        let is_discarded = actual == Type::Unit && is_discarded(program, at.token(), &expect);
        if program.current_closure.borrow().is_some() {
            report_result_type(at, &expect, &actual);
        } else {
            mismatched_types(at, &expect, &actual);
            if actual == Type::Unit
                && Fallible::from_type(&expect) == Some(Fallible::Result)
                && expect.type_args()[0].is_type(&Type::Unit)
            {
                at.help("write `Ok(())` at the end of the function");
            } else if expect == Type::Unit && !is_result(&actual) {
                let is_main = program
                    .main()
                    .is_some_and(|main| main.rettype.is_same(&func.rettype));
                at.help(&if is_main {
                    "add `;` to discard the value".to_string()
                } else {
                    format!(
                        "add `;` to discard the value, or {}",
                        suggest_rettype(&actual)
                    )
                });
                at.fix(Fix::Append(";".to_string()));
            }
        }
        if is_discarded {
            at.help(REMOVE_SEMICOLON);
        }
        return None;
    }
    for obj in &func.symbol_table.borrow().objs {
        use_type(program.at(func.token), program, &obj.borrow().ty);
    }
    if max_stack(&insts) > MAX_STACK {
        let at = program.at(func.token);
        report_error(
            at,
            Code::LimitExceeded,
            "this function needs too many values at the same time",
        );
        at.help("store the arguments of the nested calls in variables");
        return None;
    }

    let is_self_value = func.self_value().is_some();
    let receiver = match &func.extends {
        _ if func.is_static => None,
        _ if func.is_trait_fn || is_self_value => {
            Some(typed_name(&func.symbol_table.borrow().objs[0].borrow()))
        }
        Some(ty) => Some(format!("{} 'self'", ty.to_il_self())),
        None => None,
    };
    let params = func.params();
    let params = params.iter().map(|obj| typed_name(&obj.borrow()));
    Some(IlFunc {
        name,
        kind: IlFuncKind::Normal,
        is_static: func.is_static || func.extends.is_some() || func.is_trait_fn || is_self_value,
        is_entrypoint,
        is_sta_thread: false,
        is_inline: func.is_inline,
        generics: [
            gen_generics(&func.generics),
            gen_bounds(program, &func.bounds, RRType::to_declared),
        ]
        .concat(),
        rettype: if program.returns_unit.get() {
            Type::Unit.to_ilstr()
        } else {
            program.localize_il(func.rettype.get_type().to_il_rettype())
        },
        params: receiver
            .into_iter()
            .chain(params)
            .map(|param| program.localize_il(param))
            .collect(),
        locals: locals
            .iter()
            .map(|obj| program.localize_il(typed_name(&obj.borrow())))
            .collect(),
        insts,
        slots,
    })
}

/// 関数と、その中のクロージャの型検査。エラーがある場合は`None`を返す
pub(super) fn check_function(program: &Program, func: &Function) -> Option<()> {
    let err_count = program.errors.borrow().err_count();
    let count_errors = || program.errors.borrow().err_count() - err_count;
    let result = || (count_errors() == 0).then_some(());
    expand_objects(program, func);
    result()?;
    check_flow(program, func, Check::Assignment);
    result()?;
    program.closure_errors.set(0);
    program.has_invalid_closure.set(false);
    program.mismatches.take();
    program.growing_types.take();
    let is_inferred = infer_function(program, func).is_ok();
    let declared = program.declared.take();
    if is_inferred
        && result().is_none()
        && count_errors() == program.closure_errors.get()
        && !program.has_invalid_closure.get()
        && !declared
            .iter()
            .any(|declaration| declaration.obj.borrow().ty.get_type().has_unknown())
    {
        // 外側の関数の誤りが、クロージャのエラーの原因になっていることもあるので、両方を報告する
        gen_function(program, func, String::new());
    }
    result()?;
    for Declaration { obj, token, .. } in declared {
        let obj = obj.borrow();
        let ty = obj.ty.get_type();
        if ty.has_unknown() {
            if obj.is_operand() && count_errors() > 0 {
                // 同じ値を入れる変数を、既に報告している
                continue;
            }
            let name = match &*obj {
                obj if obj.is_ignored() => "`_`".to_string(),
                obj if obj.is_operand() => "this value".to_string(),
                obj => format!("`{}`", obj.name),
            };
            program.report_unknown(
                program.at(&token),
                &obj.ty,
                &format!("type annotations needed for {name}"),
            );
        } else if obj.cell.is_some() && ty.is_mut_ref() {
            // クロージャが参照する変数は、クラスのフィールドになる
            report_error(
                program.at(&token),
                Code::InvalidMutReference,
                &format!(
                    "cannot capture the `&mut` reference `{}` in a closure",
                    obj.name
                ),
            );
            if obj.is_self() {
                program.at(&token).help(
                    "copy the field into a variable before creating the closure: `let x = self.x;`",
                );
            }
        } else if obj.cell.is_some()
            && (program.needs_drop(&ty) != NeedsDrop::Dispose
                || program.find_droppable_param(&ty).is_some())
        {
            // クロージャをいつまで使うのか分からないので、変数を使い終わる時が決まらない。
            // `Dispose`だけが必要な場合は、変数を宣言したスコープの終わりに破棄する
            let _ = check_dropped(
                program.at(&token),
                program,
                &ty,
                Code::DropInClosure,
                &format!("use `{}` in a closure", obj.name),
                |method| format!("the type `{ty}` needs `{method}`"),
                "use a reference in the closure instead, such as `let r = &x;`, or pass the value to a function",
            );
        }
    }
    result()?;
    choose_index_fns(program, func);
    result()?;
    check_flow(program, func, Check::Move);
    check_borrows(program, func);
    check_captures(program);
    result()
}

/// 別のスレッドで呼び出すクロージャが、別のスレッドで使えない変数を使わないかを調べる
fn check_captures(p: &Program) {
    let closures = p.closures.borrow().clone();
    let sent = closures.iter().filter(|closure| p.is_sent(closure));
    let mut reported = vec![];
    for Capture { obj, token } in sent.flat_map(|closure| &closure.captures) {
        let obj = obj.borrow();
        let ty = obj.ty.get_type();
        if reported.contains(&obj.cell) || p.implements(&ty, StdTrait::Send) {
            continue;
        }
        // 外側のクロージャも、同じ変数を使う
        reported.push(obj.cell);
        let at = p.at(token);
        report_error(
            at,
            Code::ThreadUnsafe,
            &format!(
                "cannot use `{}` on another thread, because `Send` is not implemented for `{ty}`",
                obj.name
            ),
        );
        if let Some(help) = p.suggest_impl(&ty, &StdTrait::Send.ty()) {
            at.suggest(help);
        }
    }
}
