//! トレイトと、その実装のコード生成

use crate::codegen::constant::gen_constant;
use crate::codegen::dyn_trait::gen_dyn_impl;
use crate::codegen::il::{Il, IlClass, IlClassKind, IlFunc, IlFuncKind};
use crate::codegen::inst::{IlMethod, Inst};
use crate::codegen::item::{
    check_function, gen_bounds, gen_closures, gen_function, gen_functions, gen_generics,
    gen_static_class,
};
use crate::codegen::size::begin_sizes;
use crate::program::Program;
use crate::program::function::Function;
use crate::program::il_types::{STATIC_CLASS, il_class_name, il_type_name};
use crate::program::object::FindSymbol;
use crate::program::traits::{
    Bound, TraitDef, TraitImpl, interface_args, interface_head, to_il_trait_type,
};
use crate::program::types::{RRType, Type};
use std::rc::Rc;

/// ILで、トレイトの関数が受け取る`self`の型。受け取らない場合は`None`
fn il_trait_self(func: &Function, self_ty: &RRType) -> Option<String> {
    let is_value = func.self_value().is_some();
    (!func.is_static).then(|| format!("{}{}", self_ty.to_ilstr(), if is_value { "" } else { "&" }))
}

/// ILでの、関数の戻り値の型。`rettype`は宣言での型で、`convert`は、型引数を置き換える関数。
/// 戻り値を`Self`だと宣言した関数は、`Self`が`()`の場合も、`void`ではなく値を返す
pub(super) fn il_rettype(rettype: &RRType, convert: impl Fn(&RRType) -> RRType) -> String {
    if rettype.get_type().has_value() {
        convert(rettype).to_ilstr()
    } else {
        rettype.get_type().to_il_rettype()
    }
}

/// トレイトの関数を実装する、本体が`insts`の関数。`trait_args`は、`Self`とトレイトの型引数と関連型が表す型
pub(super) fn gen_trait_fn(
    program: &Program,
    func: &Function,
    trait_args: &[RRType],
    name: String,
    kind: IlFuncKind,
    insts: Vec<Inst>,
) -> IlFunc {
    let convert = |ty: &RRType| to_il_trait_type(ty, trait_args);
    let receiver = il_trait_self(func, &trait_args[0]).map(|ty| format!("{ty} 'self'"));
    let params = func
        .params()
        .iter()
        .map(|obj| {
            let obj = obj.borrow();
            format!("{} '{}'", convert(&obj.ty).to_ilstr(), obj.name)
        })
        .collect::<Vec<_>>();
    IlFunc {
        name,
        kind,
        is_static: true,
        is_entrypoint: false,
        is_sta_thread: false,
        is_inline: false,
        generics: [
            gen_generics(&func.generics[trait_args.len()..]),
            gen_bounds(program, &func.bounds[1..], convert),
        ]
        .concat(),
        rettype: il_rettype(&func.rettype, convert),
        params: receiver.into_iter().chain(params).collect(),
        locals: vec![],
        insts,
        slots: vec![],
    }
}

/// トレイトを表すインターフェイスと、本体のある関数
pub(super) fn gen_trait<'a>(program: &Program<'a>, il: &mut Il, tr: &TraitDef<'a>) {
    let trait_args = interface_args(tr.arity());
    let own_assoc = &trait_args[1 + tr.params.len()..];
    let declare = |func: &Rc<Function>| {
        gen_trait_fn(
            program,
            func,
            &trait_args,
            func.name.clone(),
            IlFuncKind::Abstract,
            vec![],
        )
    };
    let funcs = tr
        .functions
        .iter()
        .filter(|func| !func.is_final)
        .map(declare)
        .collect();
    il.classes.push(IlClass {
        name: il_type_name(&tr.path, &tr.name),
        generics: [
            vec!["'Self'".to_string()],
            tr.params
                .iter()
                .map(|param| format!("'{}'", param.name))
                .collect(),
            tr.assoc
                .iter()
                .map(|item| format!("'{}'", item.ty.get_type()))
                .collect(),
        ]
        .concat(),
        kind: IlClassKind::Interface,
        interfaces: tr
            .supertraits
            .iter()
            .map(|(ty, _)| {
                let ty = to_il_trait_type(ty, &trait_args);
                let mut args = interface_head(&trait_args[0], &ty.get_type());
                let supertrait = program.find_trait(&ty.get_type());
                for item in supertrait.iter().flat_map(|supertrait| &supertrait.assoc) {
                    args.push(program.assoc_of(&tr.ty(), &item.name, own_assoc));
                }
                program.il_interface(&ty, &args)
            })
            .collect(),
        fields: vec![],
        funcs,
        glue: vec![],
    });
    let defaults = tr
        .functions
        .iter()
        .filter(|func| func.has_body && !func.is_final);
    let defaults = gen_functions(program, il, defaults, |func| tr.il_default_name(&func.name));
    if !defaults.is_empty() {
        il.classes.push(gen_static_class(defaults));
    }
}

/// ILで、トレイトの関数を指定する時に書く、引数の型。`convert`は、型引数を番号で表す関数
fn il_trait_params(func: &Function, convert: impl Fn(&RRType) -> RRType) -> Vec<String> {
    let self_ty = convert(&RRType::new(Type::Param(func.generics[0].clone())));
    let params = func
        .params()
        .iter()
        .map(|obj| convert(&obj.borrow().ty).to_ilstr())
        .collect::<Vec<_>>();
    il_trait_self(func, &self_ty)
        .into_iter()
        .chain(params)
        .collect()
}

/// `impl`にある、トレイトの関数。`trait_args`は、`impl`の型と、トレイトの型引数と関連型。`type_args`は、名前の後ろに書く型引数
pub(super) fn il_trait_method(
    program: &Program,
    tr: &TraitDef,
    func: &Function,
    trait_args: &[RRType],
    type_args: String,
) -> IlMethod {
    let interface_args = interface_args(trait_args.len());
    let convert = |ty: &RRType| to_il_trait_type(ty, &interface_args);
    IlMethod {
        is_instance: false,
        rettype: convert(&func.rettype).get_type().to_il_rettype(),
        owner: program.il_interface(&RRType::new(tr.ty()), trait_args),
        name: func.name.clone(),
        type_args,
        params: il_trait_params(func, convert),
    }
}

/// トレイトの関数の、`Self`とトレイトの型引数と関連型と、`Self`の実装以外の型引数の数
fn own_arity(tr: &TraitDef, func: &Function) -> usize {
    func.generics.len() - tr.arity() + func.bounds.len() - 1
}

/// `tr`の`func`を実装することを表す
pub(super) fn overriding(
    program: &Program,
    tr: &TraitDef,
    func: &Function,
    trait_args: &[RRType],
) -> IlFuncKind {
    let generics = match own_arity(tr, func) {
        0 => String::new(),
        count => format!("<[{count}]>"),
    };
    IlFuncKind::Override(il_trait_method(program, tr, func, trait_args, generics))
}

/// トレイトの関数の引数をそのまま渡して、別の関数を`insts`で呼び出す本体
fn gen_forwarding(func: &Function, insts: Vec<Inst>) -> Vec<Inst> {
    let args = (0..func.params().len() + !func.is_static as usize).map(Inst::Ldarg);
    args.chain(insts).collect()
}

/// トレイトの`impl`を表す構造体。継承元のトレイトの関数も実装する
pub(super) fn gen_trait_impl<'a>(program: &Program<'a>, il: &mut Il, im: &TraitImpl<'a>) {
    if im.is_dyn {
        return gen_dyn_impl(program, il, im);
    }
    let self_ty = &im.self_ty;
    let traits = program.with_supertraits(self_ty, &im.of_trait.get_type());
    let ((tr, _), supertraits) = traits.split_first().unwrap();
    let trait_args = &program.impl_trait_args(im, tr)[..];
    let own_args = |tr: &TraitDef, func: &Function| {
        (0..own_arity(tr, func))
            .map(|i| format!("!!{i}"))
            .collect::<Vec<_>>()
    };

    let returns_self = |func: &Function| {
        tr.functions
            .find(&func.name)
            .is_some_and(|declared| declared.rettype.get_type().has_value())
    };
    let mut funcs = gen_trait_functions(
        program,
        il,
        &im.functions,
        |func| func.name.clone(),
        returns_self,
    );
    for func in &mut funcs {
        let (declared, own) = (
            tr.functions.find(&func.name).unwrap(),
            im.functions.find(&func.name).unwrap(),
        );
        func.kind = overriding(program, tr, declared, trait_args);
        // 条件は、宣言と同じ順番にする。`impl`では省略してもよい
        func.generics.truncate(own.generics.len());
        for bound in &declared.bounds[1..] {
            let convert = |ty: &RRType| to_il_trait_type(ty, trait_args).to_declared();
            let (ty, of_trait) = (convert(&bound.ty), convert(&bound.of_trait));
            let assoc = bound
                .assoc
                .iter()
                .map(|(name, ty)| (name.clone(), convert(ty)))
                .collect();
            let witness = own
                .bounds
                .iter()
                .find(|own| own.ty.to_declared() == ty && own.of_trait.to_declared() == of_trait)
                .map(|own| own.witness.clone());
            let bound = Bound {
                ty,
                of_trait,
                assoc,
                witness: witness.unwrap_or_else(|| bound.witness.clone()),
            };
            func.generics
                .extend(gen_bounds(program, &[bound], RRType::clone));
        }
    }
    // 宣言の本体を使う関数
    for func in tr
        .functions
        .iter()
        .filter(|func| !func.is_final && im.functions.find(&func.name).is_none())
    {
        // `Self`とトレイトの型引数と関連型と、関数の型引数と、`Self`の実装と、関数の条件の実装の順番になる
        let mut args = own_args(tr, func);
        args.insert(
            func.generics.len() - trait_args.len(),
            im.own_witness().to_ilstr(),
        );
        args.splice(0..0, trait_args.iter().map(RRType::to_ilstr));
        let call = Inst::Call(IlMethod {
            is_instance: false,
            rettype: func.rettype.to_declared().get_type().to_il_rettype(),
            owner: format!("'{STATIC_CLASS}'"),
            name: tr.il_default_name(&func.name),
            type_args: format!("<{}>", args.join(", ")),
            params: il_trait_params(func, RRType::to_declared),
        });
        let kind = overriding(program, tr, func, trait_args);
        funcs.push(gen_trait_fn(
            program,
            func,
            trait_args,
            func.name.clone(),
            kind,
            gen_forwarding(func, vec![call]),
        ));
    }
    program.bounds.replace(im.bounds.clone());
    let mut interfaces = vec![program.il_interface(&im.of_trait, trait_args)];
    for (i, (tr, of_trait)) in supertraits.iter().enumerate() {
        let found = program
            .find_witness(&self_ty.get_type(), of_trait)
            .ok()
            .expect("checked by `check_traits`");
        let trait_args = &[interface_head(self_ty, of_trait), found.assoc].concat()[..];
        interfaces.push(program.il_interface(&RRType::new(of_trait.clone()), trait_args));
        let witness = found.witness.to_ilstr();
        for func in tr.functions.iter().filter(|func| !func.is_final) {
            let args = own_args(tr, func);
            let generics = if args.is_empty() {
                String::new()
            } else {
                format!("<{}>", args.join(", "))
            };
            let insts = vec![
                Inst::Constrained(witness.clone()),
                Inst::Call(il_trait_method(program, tr, func, trait_args, generics)),
            ];
            // 型引数の違う、同じトレイトを継承することもある
            let name = format!("{}.{i}", tr.il_default_name(&func.name));
            funcs.push(gen_trait_fn(
                program,
                func,
                trait_args,
                name,
                overriding(program, tr, func, trait_args),
                gen_forwarding(func, insts),
            ));
        }
    }
    program.bounds.take();

    let Type::Class(_, _, path, name, _, args) = im.own_witness() else {
        unreachable!()
    };
    il.classes.push(IlClass {
        name: il_class_name(&path, &name, args.len()),
        generics: [
            gen_generics(&im.generics),
            gen_bounds(program, &im.bounds, RRType::to_declared),
        ]
        .concat(),
        kind: IlClassKind::Struct,
        interfaces,
        fields: vec![],
        funcs,
        glue: vec![],
    });
}

/// `returns_value`は、トレイトの宣言では、値を返すことになっているか
pub(super) fn gen_trait_functions<'f, 'a: 'f>(
    program: &Program<'a>,
    il: &mut Il,
    funcs: impl IntoIterator<Item = &'f Rc<Function<'a>>>,
    name: impl Fn(&Function) -> String,
    returns_value: impl Fn(&Function) -> bool,
) -> Vec<IlFunc> {
    let mut il_funcs = vec![];
    for func in funcs {
        if func.is_const {
            il_funcs.extend(gen_constant(program, il, func, name(func)));
            continue;
        }
        within_function(program, func, || {
            let returns_unit = func.rettype.is_type(&Type::Unit) && returns_value(func);
            // コード生成は型検査が成功していることを前提にしている
            if check_function(program, func).is_some() {
                program.returns_unit.set(returns_unit);
                begin_sizes(program, Some(func));
                il_funcs.extend(gen_function(program, func, name(func)));
                il.classes.extend(gen_closures(program));
                begin_sizes(program, None);
                program.returns_unit.set(false);
            }
        });
    }
    il_funcs
}

/// `func`の型検査とコード生成をする`f`を、そのための準備をしてから呼び出す
pub(super) fn within_function<'a, T>(
    program: &Program<'a>,
    func: &Function<'a>,
    f: impl FnOnce() -> T,
) -> T {
    // `impl`は、対象の型とは別のモジュールに書いてもよい
    program.current_mod.replace(func.path.clone());
    program.closures.replace(func.closures.clone());
    program
        .bounds
        .replace([func.impl_bounds.as_slice(), &func.bounds].concat());
    let extends_reference = (func.extends.as_ref()).is_some_and(|ty| !ty.is_valuetype());
    program
        .takes_self_value
        .set(extends_reference && func.self_value().is_none());
    let result = f();
    program.callables.take();
    program.pending_closures.take();
    program.projections.take();
    program.conversions.take();
    program.created_closures.take();
    program.bounds.take();
    result
}
