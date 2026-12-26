//! 型が決まった後の検査

use crate::error::{Location, Result, e0000, e0012};
use crate::program::Program;
use crate::program::assoc::is_assoc_name;
use crate::program::callee::{Callee, GenericParam};
use crate::program::traits::is_same_type;
use crate::program::traits::search::Unsatisfied;
use crate::program::types::{RRType, Type, TypeArgs};
use crate::standard::is_std;

/// `expect`型の場所に`actual`型の値を入れられない場合は、エラーを報告する
pub(super) fn check_type(at: Location, expect: &Type, actual: &Type) {
    if !expect.accepts(actual) {
        e0012(at, expect, actual);
    }
}

/// .NETでは、参照を変数や引数以外に入れることができない
pub(super) fn check_storable(at: Location, ty: &Type, container: &str) {
    if matches!(ty, Type::Ptr(_)) {
        e0000(at, &format!("cannot store a reference in `{container}`"));
    }
}

/// ジェネリックな関数や、ジェネリックな型に属する関数の型引数を調べる。`Callee::witnesses`も決める
pub(super) fn check_callee(at: Location, p: &Program, callee: &mut Callee) -> Result<()> {
    let Some(declared) = &callee.declared else {
        return Ok(());
    };
    let of_type = callee
        .owner
        .as_ref()
        .map(|owner| owner.type_args())
        .unwrap_or_default();
    if let Some(owner) = &callee.owner
        && callee.is_static
    {
        // インスタンスを使う関数の場合は、インスタンスを作る時に調べている
        check_instance(at, p, owner)?;
    }
    let args = TypeArgs {
        of_type: &of_type,
        of_method: &callee.type_args,
    };
    // モジュールの中の関数の名前は、`a.b.f`になっている
    let name = callee.name.rsplit('.').next().unwrap_or(&callee.name);
    if let Some(of_trait) = &callee.of_trait
        && callee.type_args[0].get_type().has_unknown()
    {
        e0000(
            at,
            &format!("type annotations needed for `Self` of `{of_trait}::{name}`"),
        );
        at.help(&format!(
            "call it with the type that implements the trait, such as `S::{name}(..)`"
        ));
        return Err(());
    }
    if declared
        .generics
        .iter()
        .zip(&callee.type_args)
        .any(|(param, ty)| is_assoc_name(&param.name) && ty.get_type().has_unknown())
    {
        // トレイトを実装していないので、関連型が決まらなかった
        for bound in &declared.bounds {
            let ty = bound.ty.substitute(args).get_type();
            if !ty.has_unknown()
                && let Err(causes) = p.find_witness(&ty, &bound.of_trait.get_type())
            {
                report_unsatisfied(at, p, name, &causes);
                return Err(());
            }
        }
    }
    check_type_args(at, p, name, &declared.generics, &callee.type_args, args)?;
    let witnesses = declared.bounds.iter().map(|bound| {
        let (ty, of_trait) = (bound.ty.substitute(args).get_type(), bound.of_trait.get_type());
        let found = p.find_witness(&ty, &of_trait).map_err(|causes| report_unsatisfied(at, p, name, &causes))?;
        for ((assoc, expect), actual) in bound.assoc.iter().zip(&found.assoc) {
            let (expect, actual) = (expect.substitute(args).get_type(), actual.get_type());
            if !is_same_type(&expect, &actual) {
                e0000(at, &format!("expected the associated type `{assoc}` of `{ty}` to be `{expect}`, found `{actual}`"));
                at.help(&format!("it is required by a bound of `{name}`"));
                return Err(());
            }
        }
        Ok(RRType::new(found.witness))
    }).collect::<Result<Vec<_>>>()?;
    callee.witnesses = witnesses;
    Ok(())
}

/// `name`関数の、型引数の条件を満たしていないことを報告する。`causes`は、原因になった条件からの順番
fn report_unsatisfied(at: Location, p: &Program, name: &str, causes: &[Unsatisfied]) {
    let Unsatisfied {
        ty,
        of_trait,
        mismatch,
    } = &causes[0];
    if mismatch.is_some() {
        e0000(at, &p.suggest_cause(causes).unwrap());
        return at.help(&format!(
            "it is required for `{}` to implement `{}`",
            causes[1].ty, causes[1].of_trait
        ));
    }
    e0000(
        at,
        &format!("the trait `{of_trait}` is not implemented for `{ty}`"),
    );
    let is_suggested =
        matches!(ty, Type::Param(_)) || matches!(of_trait, Type::Trait(path, _) if is_std(path));
    if let Some(ty) = p.literal_type(ty, of_trait) {
        at.help(&format!(
            "it is implemented for `{ty}`, so write the type of the literal, such as `1{ty}`"
        ));
    } else if let Some(help) = p.suggest_impl(ty, of_trait).filter(|_| is_suggested) {
        at.help(&help);
    } else if let [_, Unsatisfied { ty, of_trait, .. }, ..] = causes {
        at.help(&format!(
            "it is required for `{ty}` to implement `{of_trait}`"
        ));
    } else {
        at.help(&format!("it is required by a bound of `{name}`"));
    }
}

/// ジェネリックな型の型引数を調べる
pub(super) fn check_instance(at: Location, p: &Program, ty: &Type) -> Result<()> {
    let types = ty.type_args();
    if types.is_empty() {
        return Ok(());
    }
    let name = ty.to_string();
    let name = name.split('<').next().unwrap_or(&name);
    check_type_args(
        at,
        p,
        name,
        &p.generics(ty),
        &types,
        TypeArgs {
            of_type: &types,
            of_method: &[],
        },
    )
}

/// `name`の型引数`types`が、全て決まっていて、.NETで使えるかを調べる
fn check_type_args(
    at: Location,
    p: &Program,
    name: &str,
    generics: &[GenericParam],
    types: &[RRType],
    args: TypeArgs,
) -> Result<()> {
    for (i, ty) in types.iter().enumerate() {
        let ty = ty.get_type();
        if ty.has_unknown() {
            e0000(
                at,
                &format!("type annotations needed for the generic arguments of `{name}`"),
            );
            let count = generics
                .iter()
                .filter(|param| !is_assoc_name(&param.name))
                .count();
            at.help(&format!(
                "write them explicitly, such as `{name}::<{}>`",
                vec!["i32"; count].join(", ")
            ));
            return Err(());
        }
        let param = generics
            .get(i)
            .map_or_else(String::new, |param| format!(" `{}`", param.name));
        let reason = match &ty {
            Type::Ptr(_) => Some("a reference cannot be stored in a .NET object".to_string()),
            Type::Never => Some("it must have a value".to_string()),
            ty => generics
                .get(i)
                .and_then(|param| unsatisfied_constraint(p, param, ty, args))
                .map(|expect| format!("it must be {expect}")),
        };
        if let Some(reason) = reason {
            e0000(
                at,
                &format!("cannot use `{ty}` as the generic argument{param} of `{name}`: {reason}"),
            );
            return Err(());
        }
    }
    Ok(())
}

/// `param`の型引数を`ty`型にできない場合は、どのような型でなければならないかを返す
fn unsatisfied_constraint(
    p: &Program,
    param: &GenericParam,
    ty: &Type,
    args: TypeArgs,
) -> Option<String> {
    let has_default_ctor = || {
        let ctors = p.library().ok()?.find_functions(ty, ".ctor").ok()?;
        ctors
            .iter()
            .any(|ctor| ctor.params.is_empty())
            .then_some(())
    };
    if param.needs_value && !ty.is_valuetype() {
        return Some("a value type".to_string());
    }
    if param.needs_reference && ty.may_be_valuetype() {
        return Some("a reference type".to_string());
    }
    if param.needs_ctor
        && !ty.is_valuetype()
        && (matches!(ty, Type::Param(_)) || has_default_ctor().is_none())
    {
        return Some("a type with a constructor that takes no arguments".to_string());
    }
    let bases = param
        .bases
        .iter()
        .map(|base| base.substitute(args).get_type());
    // 配列の継承元は、調べられない
    bases
        .filter(|_| !matches!(ty, Type::Array(_)))
        .find(|base| p.conversion(ty, base).is_none())
        .map(|base| format!("a type that implements `{base}`"))
}
