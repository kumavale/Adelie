//! `dyn Shape`の、ILでの表し方
//!
//! `dyn Shape`は、抽象クラスになる。値を入れる時は、値の型ごとに、それを継承した、値を持つクラスのインスタンスを作る。
//! どちらのクラスも、`Shape`と、その継承元のトレイトの関数ごとに、入れた値の関数を呼び出すメソッドを持つ。
//! `impl Shape for dyn Shape`を表す構造体の関数は、このメソッドを呼び出す。`dyn Shape`の値であることが分かっている場合は、
//! 構造体を通さずに、直接呼び出す。.NETは、呼び出す場所ごとに値の型を記録し、ほとんどが同じ型の場合は、
//! そのメソッドの処理を、呼び出す場所に埋め込む
//!
//! `&dyn Shape`は、他の参照と同じように、値のコピーを`dyn Shape`にして、`ref`に入れたものになる

use crate::codegen::check::check_type;
use crate::codegen::drops::drop_place;
use crate::codegen::il::{DYN_CONTENT, Il, IlClass, IlClassKind, IlFunc, IlFuncKind};
use crate::codegen::inst::{IlField, IlMethod, Inst};
use crate::codegen::reference::{push_il_deref, push_il_new_ref};
use crate::codegen::trait_item::{gen_trait_fn, il_rettype, il_trait_method, overriding};
use crate::error::{Code, Location, Result, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::function::Function;
use crate::program::il_types::{il_class_name, il_type_args};
use crate::program::traits::{
    StdTrait, TraitDef, TraitImpl, interface_args, interface_head, is_same_type, to_il_trait_type,
};
use crate::program::types::{DynTrait, RRType, Type};
use std::rc::Rc;

/// `dyn_slots`の`index`番目のトレイトの、`func`を呼び出すメソッドの名前。型引数の違う、同じトレイトを継承することもある
fn slot_name(tr: &TraitDef, func: &Function, index: usize) -> String {
    format!("{}.{index}", tr.il_default_name(&func.name))
}

/// `dyn`の値から呼び出す、`tr`の関数
fn dyn_functions<'t, 'a>(tr: &'t TraitDef<'a>) -> impl Iterator<Item = &'t Rc<Function<'a>>> {
    tr.functions.iter().filter(|func| !func.is_final)
}

/// ILで、`self_ty`型が実装する`tr`のインターフェイスに渡す型引数。`tr`は、`of`のトレイトか、その継承元のトレイトで、
/// `of_trait`は、その型引数を決めたもの
fn trait_args(
    of: &DynTrait,
    self_ty: &RRType,
    (tr, of_trait): &(Rc<TraitDef>, Type),
) -> Vec<RRType> {
    let assoc = tr.assoc.iter().map(|item| {
        let mut types = of.assoc_types();
        let found = types.find(|(name, _)| **name == item.name);
        found.expect("inherited from the supertraits").1.clone()
    });
    let mut args = interface_head(self_ty, of_trait);
    args.extend(assoc);
    args
}

/// メソッドの、`self`以外の仮引数
fn slot_params(func: &Function, trait_args: &[RRType]) -> Vec<String> {
    let params = func.params();
    let types = params.iter().map(|param| {
        let ty = to_il_trait_type(&param.borrow().ty, trait_args);
        ty.to_ilstr()
    });
    types.collect()
}

/// `dyn Shape`のメソッド
fn slot_method(of: &Rc<DynTrait>, name: String, func: &Function, args: &[RRType]) -> IlMethod {
    IlMethod {
        is_instance: true,
        rettype: il_rettype(&func.rettype, |ty| to_il_trait_type(ty, args)),
        owner: Type::Dyn(Rc::clone(of)).to_ilstr(),
        name,
        type_args: String::new(),
        params: slot_params(func, args),
    }
}

/// トレイトの関数`callee`を`dyn`の値で呼び出す場合は、その値のメソッド
pub(super) fn find_slot(p: &Program, callee: &Callee) -> Option<IlMethod> {
    let of_trait = callee.of_trait.as_ref()?;
    let Type::Dyn(of) = callee.trait_args().first()?.get_type() else {
        return None;
    };
    let func = (p.find_trait(of_trait)?.find_fn(&callee.name)).filter(|func| !func.is_final)?;
    let of_trait = callee.actual_trait()?;
    let index = (p.dyn_slots(&of).iter()).position(|(_, ty)| *ty == of_trait)?;
    // メソッドは、`dyn`のクラスの型引数で指定する
    let declared = Rc::new(DynTrait {
        args: interface_args(of.args.len()),
        ..(*of).clone()
    });
    let slot = &p.dyn_slots(&declared)[index];
    let args = trait_args(
        &declared,
        &RRType::new(Type::Dyn(Rc::clone(&declared))),
        slot,
    );
    Some(slot_method(
        &of,
        slot_name(&slot.0, &func, index),
        &func,
        &args,
    ))
}

/// インスタンスのメソッド
fn gen_method(name: String, kind: IlFuncKind, rettype: String, params: Vec<String>) -> IlFunc {
    IlFunc {
        name,
        kind,
        is_static: false,
        is_entrypoint: false,
        is_sta_thread: false,
        is_inline: false,
        generics: vec![],
        rettype,
        params,
        locals: vec![],
        insts: vec![],
        slots: vec![],
    }
}

/// `dyn`のクラスに宣言するメソッド
fn gen_slot(kind: IlFuncKind, name: String, func: &Function, args: &[RRType]) -> IlFunc {
    let rettype = il_rettype(&func.rettype, |ty| to_il_trait_type(ty, args));
    gen_method(name, kind, rettype, slot_params(func, args))
}

/// `library/std.il`の`droppable`を実装する関数。`drop`は、値の後始末をする命令
fn gen_dyn_glue(drop: Vec<Inst>) -> Vec<IlFunc> {
    let gen_fn = |name: &str, rettype: &str, insts: Vec<Inst>| IlFunc {
        insts,
        ..gen_method(
            name.to_string(),
            IlFuncKind::Virtual,
            rettype.to_string(),
            vec![],
        )
    };
    vec![
        gen_fn("<drop>", "void", drop),
        gen_fn("<has drop>", "bool", vec![Inst::LdcI4(1)]),
    ]
}

/// `dyn Shape`を表すクラスと、入れた値を持つクラス
pub(super) fn gen_dyn(program: &Program, il: &mut Il, of: &Rc<DynTrait>) {
    let count = of.args.len();
    let slots = program.dyn_slots(of);
    // 値を持つクラスの型引数は、`dyn`のクラスの型引数の後ろに、値の型と、その`impl`が続く
    let mut params = interface_args(count + 2);
    let witness = params.pop().unwrap();
    let content = params.pop().unwrap();
    let dyn_ty = Type::Dyn(Rc::clone(of));
    let self_ty = RRType::new(dyn_ty.clone());
    let owner = format!(
        "class '{}'{}",
        of.il_value_name(),
        il_type_args(&[&params[..], &[content.clone(), witness.clone()]].concat())
    );
    let field = IlField {
        ty: content.to_ilstr(),
        owner,
        name: DYN_CONTENT.to_string(),
    };
    let (mut declared, mut funcs) = (vec![], vec![]);
    for (index, slot) in slots.iter().enumerate() {
        let tr = &slot.0;
        let dyn_args = trait_args(of, &self_ty, slot);
        let args = trait_args(of, &content, slot);
        for func in dyn_functions(tr) {
            let name = slot_name(tr, func, index);
            declared.push(gen_slot(IlFuncKind::Slot, name.clone(), func, &dyn_args));
            let mut insts = vec![
                Inst::Ldarg(0),
                if func.self_value().is_some() {
                    Inst::Ldfld(field.clone())
                } else {
                    Inst::Ldflda(field.clone())
                },
            ];
            insts.extend((1..=func.params().len()).map(Inst::Ldarg));
            insts.push(Inst::Constrained(witness.to_ilstr()));
            let method = il_trait_method(program, tr, func, &args, String::new());
            insts.push(Inst::Call(method));
            funcs.push(IlFunc {
                insts,
                ..gen_slot(IlFuncKind::SlotOverride, name, func, &dyn_args)
            });
        }
    }
    let names = (0..count).map(|i| format!("'T{i}'")).collect::<Vec<_>>();
    il.classes.push(IlClass {
        name: of.il_name(),
        generics: names.clone(),
        kind: IlClassKind::Dyn,
        interfaces: vec![],
        fields: vec![],
        funcs: declared,
        glue: gen_dyn_glue(vec![]),
    });
    let base = if count == 0 {
        // `extends`の後ろに`class`を書くと、型引数のない型は読み込めない
        format!("'{}'", of.il_name())
    } else {
        dyn_ty.to_ilstr()
    };
    let of_trait = of.of_trait();
    let interface = program.il_interface(
        &RRType::new(of_trait.clone()),
        &trait_args(of, &content, &slots[0]),
    );
    let mut drops = vec![];
    let place = vec![Inst::Ldarg(0), Inst::Ldflda(field)];
    drop_place(program, &content.get_type(), place, &mut drops);
    il.classes.push(IlClass {
        name: of.il_value_name(),
        generics: [
            names,
            vec!["'Value'".to_string(), format!("({interface}) 'Impl'")],
        ]
        .concat(),
        kind: IlClassKind::DynValue {
            base,
            content: content.to_ilstr(),
        },
        interfaces: vec![],
        fields: vec![format!(
            ".field public {} '{DYN_CONTENT}'",
            content.to_ilstr()
        )],
        funcs,
        glue: gen_dyn_glue(drops.concat()),
    });
}

/// `impl Shape for dyn Shape`を表す構造体。それぞれの関数は、`dyn Shape`のメソッドを呼び出す
pub(super) fn gen_dyn_impl<'a>(program: &Program<'a>, il: &mut Il, im: &TraitImpl<'a>) {
    let self_ty = &im.self_ty;
    let Type::Dyn(of) = self_ty.get_type() else {
        unreachable!()
    };
    let slots = program.dyn_slots(&of);
    let traits = program.with_supertraits(self_ty, &im.of_trait.get_type());
    let mut funcs = vec![];
    let mut interfaces = vec![];
    for (i, (tr, of_trait)) in traits.iter().enumerate() {
        let args = trait_args(&of, self_ty, &traits[i]);
        interfaces.push(program.il_interface(&RRType::new(of_trait.clone()), &args));
        let index = (slots.iter())
            .position(|(_, ty)| ty == of_trait)
            .expect("the supertraits of a supertrait");
        for func in dyn_functions(tr) {
            let mut insts = vec![Inst::Ldarg(0)];
            if func.self_value().is_none() {
                insts.push(Inst::Ldobj(self_ty.to_ilstr()));
            }
            insts.extend((1..=func.params().len()).map(Inst::Ldarg));
            let method = slot_method(&of, slot_name(tr, func, index), func, &args);
            insts.push(Inst::Callvirt(method));
            funcs.push(gen_trait_fn(
                program,
                func,
                &args,
                format!("{}.{i}", tr.il_default_name(&func.name)),
                overriding(program, tr, func, &args),
                insts,
            ));
        }
    }
    let Type::Class(_, _, path, name, _, args) = im.own_witness() else {
        unreachable!()
    };
    il.classes.push(IlClass {
        name: il_class_name(&path, &name, args.len()),
        generics: (0..args.len()).map(|i| format!("'T{i}'")).collect(),
        kind: IlClassKind::Struct,
        interfaces,
        fields: vec![],
        funcs,
        glue: vec![],
    });
}

/// スタックにある`actual`型の値を、`expect`型の`dyn Shape`か`&dyn Shape`に変換する。`()`型の値も積んでおく必要がある。
/// `content`と`of`は、`Type::erased_as`の結果
pub(super) fn push_il_erased(
    at: Location,
    p: &Program,
    expect: &Type,
    actual: &Type,
    (content, of): (Type, Rc<DynTrait>),
) -> Result<()> {
    let of_trait = of.of_trait();
    let dyn_ty = Type::Dyn(Rc::clone(&of));
    let found = match p.find_witness(&content, &of_trait) {
        Ok(found) => found,
        // 値を書き忘れた場合
        Err(_) if content == Type::Unit => {
            check_type(at, expect, actual);
            return Err(());
        }
        Err(causes) => {
            let shown = p.shown_trait(&content, &of_trait);
            report_error(
                at,
                Code::TraitNotImplemented,
                &format!("the trait `{shown}` is not implemented for `{content}`"),
            );
            if let Type::Box(boxed) = &content
                && p.find_witness(&boxed.get_type(), &of_trait).is_ok()
            {
                at.help(&format!(
                    "`{dyn_ty}` does not need a `Box`. Use the value itself"
                ));
                return Err(());
            }
            let help = p.suggest_cause(&causes);
            at.suggest(help.unwrap_or_else(|| {
                format!("it is required to convert the value into `{dyn_ty}`").into()
            }));
            return Err(());
        }
    };
    for ((name, expect), actual) in of.assoc_types().zip(&found.assoc) {
        let (expect, actual) = (expect.get_type(), actual.get_type());
        if !is_same_type(&expect, &actual) {
            report_error(
                at,
                Code::TraitNotImplemented,
                &format!(
                    "expected the associated type `{name}` of `{content}` to be `{expect}`, found `{actual}`"
                ),
            );
            at.help(&format!(
                "it is required to convert the value into `{dyn_ty}`"
            ));
            return Err(());
        }
    }
    let sent = Type::Dyn(Rc::clone(&of));
    if p.find_local(&sent).is_none()
        && let Err(causes) = p.check_implemented(&content, &StdTrait::Send.ty())
    {
        report_error(
            at,
            Code::ThreadUnsafe,
            &format!(
                "`{content}` cannot be converted into `{dyn_ty}`, because it does not implement `Send`"
            ),
        );
        if let Some(help) = p.suggest_cause(&causes) {
            at.suggest(help);
        }
        return Err(());
    }
    if matches!(actual, Type::Ptr(..)) {
        push_il_deref(p, actual);
    }
    let types = [
        &of.args[..],
        &[RRType::new(content.clone()), RRType::new(found.witness)],
    ]
    .concat();
    let owner = format!("class '{}'{}", of.il_value_name(), il_type_args(&types));
    let param = format!("!{}", of.args.len());
    p.push_il(Inst::Newobj(IlMethod::constructor(&owner, &[&param])));
    if matches!(expect, Type::Ptr(..)) {
        push_il_new_ref(p, &dyn_ty);
    }
    Ok(())
}
