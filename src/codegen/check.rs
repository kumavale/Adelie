//! 型が決まった後の検査

use crate::analysis::typing::try_op::is_result;
use crate::codegen::downcast::{check_downcast, downcast_type};
use crate::codegen::dyn_trait::push_il_erased;
use crate::codegen::reference::push_il_reborrow;
use crate::codegen::size::use_callee;
use crate::codegen::unit::push_il_unit;
use crate::error::{Code, Location, Result, UNUSED_RESULT, list, mismatched_types, report_error};
use crate::program::Program;
use crate::program::assoc::is_assoc_name;
use crate::program::callee::{Callee, GenericParam};
use crate::program::drops::NeedsDrop;
use crate::program::function::COPYING_SUFFIX;
use crate::program::traits::search::{Reason, Unsatisfied};
use crate::program::traits::{StdTrait, is_same_type};
use crate::program::types::{MUT_REF_USAGE, RRType, RefKind, Type, TypeArgs};
use crate::standard::is_std;
use crate::syntax::ast::{Node, NodeKind};
use crate::syntax::token::Token;

/// `expect`型の場所に`actual`型の値を入れられない場合は、エラーを報告する
pub(super) fn check_type(at: Location, expect: &Type, actual: &Type) {
    if !expect.accepts(actual) {
        mismatched_types(at, expect, actual);
    }
}

/// `gen_il`で積んだ、関数や分岐の結果の`push_il_checked`。`()`型の値は、変換する場合にだけ積む
pub(super) fn push_il_result(p: &Program, token: &[Token], expect: &Type, actual: &Type) -> Type {
    if *actual == Type::Unit && actual.erased_as(expect).is_some() {
        push_il_unit(p);
    }
    push_il_checked(p, token, expect, actual)
}

/// `check_type`で調べた後で、スタックにある`actual`型の値を、`expect`型の場所に入れる値にする。変換した後の値の型を返す
pub(super) fn push_il_checked(p: &Program, token: &[Token], expect: &Type, actual: &Type) -> Type {
    if let Some(erased) = actual.erased_as(expect) {
        // 誤りは報告しているので、変換したことにして続ける
        let _ = push_il_erased(p.at(token), p, expect, actual, erased);
        return expect.clone();
    }
    check_type(p.at(token), expect, actual);
    push_il_reborrow(p, expect, actual);
    actual.clone()
}

/// .NETでは、`&mut T`を変数や引数以外に入れることができない
pub(super) fn check_storable(at: Location, ty: &Type, container: &str) {
    if ty.is_mut_ref() {
        report_error(
            at,
            Code::InvalidMutReference,
            &format!("cannot store a `&mut` reference in {container}"),
        );
        at.help(MUT_REF_USAGE);
    }
}

/// `Result`の値を調べるだけで、失敗を処理したことにはならないメソッド
const RESULT_QUERIES: [&str; 4] = ["ok", "err", "is_ok", "is_err"];

/// 値を使わずに捨てる式
pub(super) struct Discarded<'a> {
    at: Location<'a>,
    /// `f().ok()`のように、`Result`を調べただけの式の場合は、そのメソッドの名前
    query: Option<&'static str>,
}

impl<'a> Discarded<'a> {
    pub(super) fn new(p: &'a Program, expr: &Node<'a>) -> Self {
        let query = match &expr.kind {
            NodeKind::Method { callee, .. } | NodeKind::Call { callee, .. } => {
                callee.borrow().as_ref().and_then(|callee| {
                    let owner = callee.owner.as_ref()?;
                    let is_query = |name: &&str| callee.name == **name;
                    let query = RESULT_QUERIES.into_iter().find(is_query)?;
                    is_result(owner).then_some(query)
                })
            }
            _ => None,
        };
        Discarded {
            at: p.at(expr.result_token()),
            query,
        }
    }

    /// 失敗したことに気付けない場合は、エラーを報告する。`ty`は、捨てる値の型。
    /// 関数の中身は、型引数が決まる前に調べるので、型引数の値が`Result`になる場合は調べられない
    pub(super) fn check_result(&self, ty: &Type) {
        let message = match self.query {
            Some(query) => format!(
                "the value of `{query}` is not used, so a failure of the `Result` would not be noticed"
            ),
            None if is_result(ty) => {
                "the `Result` is not used, so a failure would not be noticed".to_string()
            }
            None => return,
        };
        report_error(self.at, Code::UnusedResult, &message);
        self.at.help(match self.query {
            Some(_) => "call `.ignore()` instead to ignore the failure intentionally",
            None => UNUSED_RESULT,
        });
    }

    /// 文の値を捨てる場合の検査。何もしない文になるイテレータも、エラーにする
    pub(super) fn check(&self, p: &Program, ty: &Type) {
        self.check_result(ty);
        if !matches!(ty, Type::Ptr(..) | Type::Never) && p.implements(ty, StdTrait::Iterator) {
            report_error(
                self.at,
                Code::UnusedResult,
                "the iterator is not used, so this statement does nothing",
            );
            self.at.help("use `for` to process the items");
        }
    }
}

/// ジェネリックな関数や、ジェネリックな型に属する関数の型引数を調べる。`Callee::witnesses`も決める
pub(super) fn check_callee(at: Location, p: &Program, callee: &mut Callee) -> Result<()> {
    find_witnesses(at, p, callee)?;
    use_callee(at, p, callee);
    Ok(())
}

fn find_witnesses(at: Location, p: &Program, callee: &mut Callee) -> Result<()> {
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
        report_error(
            at,
            Code::UnknownType,
            &format!(
                "type annotations needed for `Self` of `{}::{name}`",
                p.find_trait(of_trait).unwrap().name
            ),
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
                && let Err(causes) =
                    p.find_witness(&ty, &bound.of_trait.substitute(args).get_type())
            {
                report_unsatisfied(at, p, name, &causes);
                return Err(());
            }
        }
    }
    let write_args = |i: usize| {
        // トレイトの型引数は、トレイトの名前の後ろに書く
        let of_trait = callee.of_trait.as_ref();
        let of_trait = of_trait.filter(|of_trait| (1..=of_trait.type_args().len()).contains(&i));
        match of_trait.and_then(|of_trait| p.find_trait(of_trait)) {
            Some(tr) => explicit_args(&tr.name, tr.params.len()) + "::" + name,
            None => explicit_args(name, callee.arity()),
        }
    };
    let instance = Instance {
        name,
        is_foreign: callee.is_foreign(),
        generics: &declared.generics,
        types: &callee.type_args,
    };
    check_type_args(at, p, instance, args, write_args)?;
    if let Some(ty) = downcast_type(callee) {
        check_downcast(at, p, &ty)?;
    }
    let witnesses = declared.bounds.iter().map(|bound| {
        let (ty, of_trait) = (bound.ty.substitute(args).get_type(), bound.of_trait.substitute(args).get_type());
        let found = p.find_witness(&ty, &of_trait).map_err(|causes| report_unsatisfied(at, p, name, &causes))?;
        for ((assoc, expect), actual) in bound.assoc.iter().zip(&found.assoc) {
            let (expect, actual) = (expect.substitute(args).get_type(), actual.get_type());
            if !is_same_type(&expect, &actual) {
                report_error(at, Code::TraitNotImplemented, &format!("expected the associated type `{assoc}` of `{ty}` to be `{expect}`, found `{actual}`"));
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
        reason,
    } = &causes[0];
    let is_required = |Unsatisfied { ty, of_trait, .. }: &Unsatisfied| {
        let of_trait = p.shown_trait(ty, of_trait);
        format!("it is required for `{ty}` to implement `{of_trait}`")
    };
    if !matches!(reason, Reason::NotImplemented) {
        report_error(
            at,
            Code::TraitNotImplemented,
            &p.suggest_cause(causes).unwrap().message,
        );
        return at.help(&match reason {
            Reason::Mismatch { .. } => is_required(&causes[1]),
            // 条件が、同じ条件を必要としている場合など
            _ => "the bounds of `impl`s can be nested up to 128 levels deep".to_string(),
        });
    }
    report_error(
        at,
        Code::TraitNotImplemented,
        &format!(
            "the trait `{}` is not implemented for `{ty}`",
            p.shown_trait(ty, of_trait)
        ),
    );
    let is_suggested =
        matches!(ty, Type::Param(_)) || matches!(of_trait, Type::Trait(path, ..) if is_std(path));
    if let Some(ty) = p.literal_type(ty, of_trait) {
        at.help(&format!(
            "it is implemented for `{ty}`, so write the type of the literal, such as `1{ty}`"
        ));
    } else if let Some(help) = p.suggest_impl(ty, of_trait).filter(|_| is_suggested) {
        at.suggest(help);
    } else if let others = p.other_impls(ty, of_trait)
        && !others.is_empty()
    {
        at.help(&format!("`{ty}` implements {}", list(&others, "and")));
    } else if let [_, cause, ..] = causes {
        at.help(&is_required(cause));
    } else {
        at.help(&format!("it is required by a bound of `{name}`"));
    }
}

/// `Vec`の`iter`のように、値が`Copy`かによって違う結果になるメソッドは、型推論の途中で選ぶ。
/// その時に分からなかった値の型が、後で`Copy`ではない型に決まった場合は、エラーを報告する。`ty`は、メソッドの前にある値の型
pub(super) fn check_copied(at: Location, p: &Program, ty: &Type, callee: &Callee) -> Result<()> {
    let name = callee.name.rsplit('.').next().unwrap_or(&callee.name);
    let Some(name) = name.strip_suffix(COPYING_SUFFIX) else {
        return Ok(());
    };
    let copy = StdTrait::Copy.ty();
    let bounds = callee.declared.iter().flat_map(|declared| &declared.bounds);
    let of_type = ty.item_types();
    let args = TypeArgs {
        of_type: &of_type,
        of_method: &callee.type_args,
    };
    let mut types = bounds
        .filter(|bound| bound.of_trait.is_type(&copy))
        .map(|bound| bound.ty.substitute(args).get_type());
    let Some(item_ty) = types.find(|ty| !ty.has_unknown() && !p.implements(ty, StdTrait::Copy))
    else {
        return Ok(());
    };
    report_error(
        at,
        Code::UnknownType,
        &format!(
            "the type of the values was not known when `{name}` was called, but it is `{item_ty}`"
        ),
    );
    at.help(&format!(
        "write the type of the variable: `let x: {ty} = ..;`"
    ));
    Err(())
}

/// `name`の後ろに、`count`個の型引数を書く例
fn explicit_args(name: &str, count: usize) -> String {
    format!("{name}::<{}>", vec!["i32"; count].join(", "))
}

/// ジェネリックな型の型引数を調べる
pub(super) fn check_instance(at: Location, p: &Program, ty: &Type) -> Result<()> {
    let types = ty.type_args();
    if types.is_empty() {
        return Ok(());
    }
    let name = ty.to_string();
    let name = name.split('<').next().unwrap_or(&name);
    let instance = Instance {
        name,
        is_foreign: matches!(ty, Type::Class(_, Some(_), ..)),
        generics: &p.generics(ty),
        types: &types,
    };
    let args = TypeArgs {
        of_type: &types,
        of_method: &[],
    };
    check_type_args(at, p, instance, args, |_| explicit_args(name, types.len()))
}

/// `Copy`ではない型は、.NETのジェネリックな型や関数の型引数にできない。
/// .NETは値を複製するので、`Dictionary`などから、同じ値を何度も取り出せる。
/// 後始末が必要な場合は、同じ値の後始末を何度もすることになる
fn check_foreign_args(at: Location, p: &Program, name: &str, types: &[RRType]) -> Result<()> {
    for ty in types {
        let ty = ty.get_type();
        let help = if let Type::Owned(_) = ty {
            format!("use values of the type `Shared<{ty}>`, or a `for` loop")
        } else {
            "use a `for` loop, or only the values that .NET needs".to_string()
        };
        check_dropped(
            at,
            p,
            &ty,
            Code::CannotPassToDotnet,
            &format!("use `{ty}` in `{name}` of .NET"),
            |method| format!(".NET does not know when to call its `{method}`"),
            &help,
        )?;
        let action = format!("use `{ty}` in `{name}` of .NET");
        check_duplicated(
            at,
            p,
            &ty,
            Code::CannotPassToDotnet,
            &action,
            &suggest_std(name),
        )?;
    }
    Ok(())
}

/// .NETのコレクションの代わりに使う、標準ライブラリの型
fn suggest_std(name: &str) -> String {
    let instead = match name {
        "Dictionary" | "SortedDictionary" | "SortedList" => "std::collections::HashMap",
        "HashSet" | "SortedSet" => "std::collections::HashSet",
        "Queue" | "LinkedList" => "std::collections::VecDeque",
        "Stack" | "List" => "Vec",
        "PriorityQueue" => "std::collections::BinaryHeap",
        "Task" | "Run" | "FromResult" => "std::thread::spawn",
        _ => return "use the methods of `Vec` and `Iterator`, or a `for` loop".to_string(),
    };
    format!("use `{instead}` instead")
}

/// .NETは値を複製するので、`Copy`ではない`ty`型の値を扱う`action`ができないことを報告する
pub(super) fn check_duplicated(
    at: Location,
    p: &Program,
    ty: &Type,
    code: Code,
    action: &str,
    help: &str,
) -> Result<()> {
    // 標準ライブラリは、値を複製しないように書いてある
    if p.implements(ty, StdTrait::Copy) || is_std(&p.current_mod.borrow()) {
        return Ok(());
    }
    report_error(
        at,
        code,
        &format!(
            "cannot {action}, because .NET copies the values, but `{ty}` does not implement `Copy`"
        ),
    );
    let by_copy = p.suggest_copy_impl(ty);
    at.suggest(by_copy.unwrap_or_else(|| help.into()));
    Err(())
}

/// `ty`型の値に後始末が必要な場合は、いつ使い終わるのか分からなくなる`action`ができないので、エラーを報告する。
/// `reason`は、後始末をする関数の名前から、できない理由を作る。
/// 型引数は、`Copy`を実装していなければ、後始末が必要な型になる可能性がある
pub(super) fn check_dropped(
    at: Location,
    p: &Program,
    ty: &Type,
    code: Code,
    action: &str,
    reason: impl Fn(&str) -> String,
    help: &str,
) -> Result<()> {
    // 標準ライブラリは、型引数の型の値を複製しないように書いてある
    let param = p
        .find_droppable_param(ty)
        .filter(|_| !is_std(&p.current_mod.borrow()));
    let (reason, help) = match (p.needs_drop(ty), param) {
        (NeedsDrop::Yes, _) => (
            match ty.find_dyn() {
                Some(found) => format!("the value in `{found}` may need `Drop`"),
                None => reason("Drop"),
            },
            help.into(),
        ),
        (NeedsDrop::Maybe | NeedsDrop::Dispose, Some(param)) => (
            format!("`{param}` may be a type that needs `Drop`"),
            p.suggest_impl(&param, &StdTrait::Copy.ty())
                .unwrap_or_else(|| help.into()),
        ),
        (NeedsDrop::Dispose, None) => (reason("Dispose"), help.into()),
        (NeedsDrop::Maybe, None) | (NeedsDrop::No, _) => return Ok(()),
    };
    report_error(at, code, &format!("cannot {action}, because {reason}"));
    at.suggest(help);
    Err(())
}

/// 型引数を決めた、型か関数
#[derive(Clone, Copy)]
struct Instance<'t> {
    name: &'t str,
    /// .NETの型か関数か
    is_foreign: bool,
    generics: &'t [GenericParam],
    types: &'t [RRType],
}

/// `instance`の型引数が、全て決まっていて、.NETで使えるかを調べる
fn check_type_args(
    at: Location,
    p: &Program,
    instance: Instance,
    args: TypeArgs,
    write_args: impl Fn(usize) -> String,
) -> Result<()> {
    let Instance {
        name,
        is_foreign,
        generics,
        types,
    } = instance;
    for (i, ty) in types.iter().enumerate() {
        let unknown = ty;
        let ty = ty.get_type();
        if ty.has_unknown() {
            let message = format!("type annotations needed for the generic arguments of `{name}`");
            if !p.report_unknown(at, unknown, &message) {
                return Err(());
            }
            let example = write_args(i);
            at.help(&format!("write them explicitly, such as `{example}`"));
            return Err(());
        }
        let param = generics
            .get(i)
            .map_or_else(String::new, |param| format!(" `{}`", param.name));
        let reason = match &ty {
            ty if is_foreign && ty.referred().is_some() => {
                Some("a reference cannot be stored in a .NET object".to_string())
            }
            Type::Ptr(RefKind::Mut, _) => Some(MUT_REF_USAGE.to_string()),
            Type::Never => Some("it must have a value".to_string()),
            ty => generics
                .get(i)
                .and_then(|param| unsatisfied_constraint(p, param, ty, args))
                .map(|expect| format!("it must be {expect}")),
        };
        if let Some(reason) = reason {
            report_error(
                at,
                Code::InvalidGenericArg,
                &format!("cannot use `{ty}` as the generic argument{param} of `{name}`: {reason}"),
            );
            if let Type::Ptr(_, value) = &ty
                && p.implements(&value.get_type(), StdTrait::Copy)
            {
                at.help("use the value instead of the reference, for example by adding `*` or removing `&`");
            }
            return Err(());
        }
    }
    if is_foreign {
        check_foreign_args(at, p, name, types)?;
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
    if param.needs_value && p.library().is_ok_and(|library| library.is_nullable(ty)) {
        return Some("a value type that is not `Nullable`".to_string());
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
        .filter(|_| !matches!(ty, Type::Array(..) | Type::ForeignArray(_)))
        .find(|base| p.conversion(ty, base).is_none())
        .map(|base| format!("a type that implements `{base}`"))
}
