//! 定数
//!
//! 数値や文字列などの定数は、使う場所に値を直接書く。配列や構造体などの定数は、
//! - 値を使う場所では、変更してもよいように、値を作る関数を呼び出して、新しい値を作る
//! - 要素を読んだり、参照を渡したりする場所では、最初に使った時に1度だけ作った値を共有する

use crate::analysis::constant::{ConstantKind, evaluate, find_dependencies};
use crate::codegen::call::{gen_il_call, push_il_static};
use crate::codegen::il::{Il, IlClass, IlClassKind, IlFunc, IlFuncKind};
use crate::codegen::inst::{IlField, Inst};
use crate::codegen::item::{check_function, gen_function};
use crate::codegen::trait_item::within_function;
use crate::codegen::variable::integer_inst;
use crate::error::{Code, Result, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::constant::{Constant, ConstantValue};
use crate::program::drops::NeedsDrop;
use crate::program::function::{Function, FunctionId};
use crate::program::il_types::il_name;
use crate::program::namespace::NameSpace;
use crate::program::types::{ArrayLen, Float, MAX_ARRAY_LEN, RRType, Type};
use crate::syntax::ast::Access;
use crate::syntax::token::Token;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// 定数と、それを書いた`impl`の対象の型
type Owned<'a> = (Rc<Function<'a>>, Option<Type>);

/// 計算している定数
struct Pending<'a> {
    func: Rc<Function<'a>>,
    kind: ConstantKind,
    /// 値を計算するために必要な、他の定数
    dependencies: Vec<Rc<Function<'a>>>,
    /// `dependencies`のうち、既に計算したものの数
    finished: usize,
}

impl<'a> Pending<'a> {
    /// 書けない式がある場合は`None`
    fn new(p: &Program<'a>, func: Rc<Function<'a>>, kind: ConstantKind) -> Option<Self> {
        let dependencies = find_dependencies(p, &func.statements.borrow(), kind)?;
        Some(Pending {
            func,
            kind,
            dependencies,
            finished: 0,
        })
    }
}

/// 全ての定数と、`[T; N]`の長さ`lens`の値を計算する。
/// 長さは、他の定数や関数の型を調べるために必要なので、先に決める
pub fn evaluate_constants<'a>(p: &Program<'a>, lens: &[(ArrayLen, Rc<Function<'a>>)]) {
    let mut constants = vec![];
    find_constants(&p.namespace.borrow(), &mut constants);
    let extended = p.extensions.iter().flat_map(|im| &im.functions);
    constants.extend(
        extended
            .filter(|func| func.is_const)
            .map(|func| (Rc::clone(func), func.extends.clone())),
    );
    let owners = constants
        .iter()
        .map(|(func, owner)| (FunctionId::new(func), owner.clone()))
        .collect::<HashMap<_, _>>();
    for (len, func) in lens {
        evaluate_all(p, func, ConstantKind::ArrayLen, &owners);
        let Some(constant) = p.constant(func) else {
            continue;
        };
        let ConstantValue::Integer(num) = constant.value else {
            unreachable!()
        };
        match usize::try_from(num) {
            Ok(num) if num <= MAX_ARRAY_LEN => len.set(num),
            _ => {
                let at = p.at(func.token);
                if num < 0 {
                    report_error(
                        at,
                        Code::OutOfRange,
                        "the length of an array cannot be negative",
                    );
                } else {
                    report_error(
                        at,
                        Code::LimitExceeded,
                        &format!("the length of an array must be at most {MAX_ARRAY_LEN}"),
                    );
                }
                at.help(&format!("the length is `{num}`"));
            }
        }
    }
    for (func, _) in &constants {
        evaluate_all(p, func, ConstantKind::of(func), &owners);
    }
}

fn find_constants<'a>(namespace: &NameSpace<'a>, found: &mut Vec<Owned<'a>>) {
    let is_const = |func: &&Rc<Function<'a>>| func.is_const;
    let functions = namespace.functions.iter().filter(is_const);
    found.extend(functions.map(|func| (Rc::clone(func), None)));
    for cl in &namespace.classes {
        let cl = cl.borrow();
        let functions = cl.impls.iter().flat_map(|im| &im.functions);
        found.extend(
            functions
                .filter(is_const)
                .map(|func| (Rc::clone(func), Some(cl.ty()))),
        );
    }
    for child in &namespace.children {
        find_constants(&child.borrow(), found);
    }
}

/// `func`の値を、必要な他の定数の値の後で計算する。
/// 長く続いていてもスタックがあふれないように、再帰では計算しない
fn evaluate_all<'a>(
    p: &Program<'a>,
    func: &Rc<Function<'a>>,
    kind: ConstantKind,
    owners: &HashMap<FunctionId, Option<Type>>,
) {
    let finish = |func: &Function<'a>, constant: Option<Constant>| {
        debug_assert!(constant.is_some() || p.errors.borrow().any_deny());
        let constant = constant.map(Rc::new);
        let mut constants = p.constants.borrow_mut();
        constants.insert(FunctionId::new(func), constant);
    };
    let is_finished = |func: &Function<'a>| {
        let constants = p.constants.borrow();
        constants.contains_key(&FunctionId::new(func))
    };
    let mut pending = vec![];
    let mut active = HashSet::new();
    let mut next = (!is_finished(func)).then(|| (Rc::clone(func), kind));
    loop {
        if let Some((func, kind)) = next.take() {
            match Pending::new(p, Rc::clone(&func), kind) {
                Some(found) => {
                    active.insert(FunctionId::new(&func));
                    pending.push(found);
                }
                None => finish(&func, None),
            }
        }
        let Some(top) = pending.last_mut() else {
            return;
        };
        let Some(dependency) = top.dependencies.get(top.finished).cloned() else {
            let Pending {
                func,
                kind,
                dependencies,
                ..
            } = pending.pop().unwrap();
            active.remove(&FunctionId::new(&func));
            let is_valid = dependencies.iter().all(|func| p.constant(func).is_some());
            let owner = owners.get(&FunctionId::new(&func)).cloned().flatten();
            let constant = is_valid.then(|| calculate(p, &func, kind, owner)).flatten();
            finish(&func, constant);
            continue;
        };
        top.finished += 1;
        if active.contains(&FunctionId::new(&dependency)) {
            report_error(
                p.at(dependency.token),
                Code::NotConstant,
                &format!(
                    "the value of the constant `{}` depends on itself",
                    dependency.name
                ),
            );
            // 循環している、他の定数の値も決まらない
            finish(&dependency, None);
        } else if !is_finished(&dependency) {
            next = Some((dependency, ConstantKind::Item));
        }
    }
}

/// 必要な他の定数を計算した後で、`func`の値を計算する。誤りがある場合は、エラーを報告して`None`を返す
fn calculate<'a>(
    p: &Program<'a>,
    func: &Rc<Function<'a>>,
    kind: ConstantKind,
    owner: Option<Type>,
) -> Option<Constant> {
    let ty = func.rettype.get_type();
    if !ty.has_value() {
        report_error(
            p.at(func.token),
            Code::UnexpectedToken,
            "a constant must have a value",
        );
        return None;
    }
    if kind == ConstantKind::Default && ty.uses_any_param() {
        let at = p.at(func.token);
        report_error(
            at,
            Code::InvalidParam,
            "a parameter whose type depends on a generic parameter cannot have a default value",
        );
        at.help("remove it, and pass the argument in every call");
        return None;
    }
    let il_func = within_function(p, func, || {
        check_function(p, func).and_then(|()| gen_function(p, func, String::new()))
    })?;
    let (_, value) = evaluate(p, &func.statements.borrow())?;
    if p.needs_drop(&ty) != NeedsDrop::No {
        let at = p.at(func.token);
        let (what, help) = match kind {
            ConstantKind::Default => (
                "a default value",
                "remove it, and pass the argument in every call",
            ),
            _ => (
                "a constant",
                "write a function that returns the value instead",
            ),
        };
        report_error(
            at,
            Code::NotConstant,
            &format!(
                "a value of type `{ty}` cannot be {what}, because it implements `Drop` or contains a value that does"
            ),
        );
        at.help(help);
        return None;
    }
    let mut holder = String::new();
    if value == ConstantValue::Aggregate {
        let mut constant_fns = p.constant_fns.borrow_mut();
        // 別々の型の`impl`にある、同じ名前の定数と区別する
        holder = il_name(
            &func.path,
            &format!("{}<{}>", func.name, constant_fns.len()),
        );
        constant_fns.insert(FunctionId::new(func), il_func);
    }
    debug_assert!(kind != ConstantKind::ArrayLen || matches!(value, ConstantValue::Integer(_)));
    Some(Constant {
        name: func.name.clone(),
        ty,
        value,
        create: Callee::new(func, owner),
        holder,
    })
}

/// 値を直接書けない定数の、値を作る関数。共有する値を入れるクラスは、`il`に追加する
pub(super) fn gen_constant<'a>(
    p: &Program<'a>,
    il: &mut Il,
    func: &Function<'a>,
    name: String,
) -> Option<IlFunc> {
    let constant = p.constant(func)?;
    let il_func = p.constant_fns.borrow_mut().remove(&FunctionId::new(func))?;
    push_il_static(p, Inst::Call, &constant.create);
    p.push_il(Inst::Stsfld(shared_value(&constant)));
    il.classes.push(IlClass {
        name: constant.holder.clone(),
        generics: vec![],
        kind: IlClassKind::Static,
        interfaces: vec![],
        fields: vec![format!(
            ".field assembly static {} 'value'",
            constant.ty.to_ilstr()
        )],
        funcs: vec![IlFunc {
            name: ".cctor".to_string(),
            kind: IlFuncKind::Initializer,
            is_static: true,
            is_entrypoint: false,
            is_sta_thread: false,
            is_inline: false,
            generics: vec![],
            rettype: "void".to_string(),
            params: vec![],
            locals: vec![],
            insts: p.drain_il_insts(),
            slots: vec![],
        }],
        glue: vec![],
    });
    Some(IlFunc { name, ..il_func })
}

/// 共有する値を入れるフィールド
fn shared_value(constant: &Constant) -> IlField {
    IlField {
        ty: constant.ty.to_ilstr(),
        owner: format!("'{}'", constant.holder),
        name: "value".to_string(),
    }
}

/// 定数の値を積む。`is_shared`は、値を変更したり移動したりしないので、共有する値を使えるか
pub(super) fn gen_il_constant(
    token: &[Token],
    p: &Program,
    constant: &Constant,
    access: Access,
    is_shared: bool,
) -> Result<RRType> {
    if !constant.is_aggregate() {
        push_il_constant(p, constant);
    } else if access.needs_address(&constant.ty) {
        p.push_il(Inst::Ldsflda(shared_value(constant)));
    } else if is_shared || access != Access::Value {
        p.push_il(Inst::Ldsfld(shared_value(constant)));
    } else {
        gen_il_call(token, p, constant.create.clone(), vec![])?;
    }
    Ok(RRType::new(constant.ty.clone()))
}

/// 数値や文字列などの、定数の値を積む
pub(super) fn push_il_constant(p: &Program, constant: &Constant) {
    let ty = &constant.ty;
    p.push_il(match &constant.value {
        ConstantValue::Integer(num) => integer_inst(p, ty, *num),
        ConstantValue::Float(num) if *ty == Type::Float(Float::F32) => Inst::LdcR4(*num as f32),
        ConstantValue::Float(num) => Inst::LdcR8(*num),
        ConstantValue::String(str) => Inst::Ldstr(str.clone()),
        ConstantValue::Aggregate => unreachable!(),
    });
}
