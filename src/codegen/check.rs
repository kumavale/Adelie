//! 型が決まった後の検査

use crate::analysis::typing::try_op::is_result;
use crate::codegen::reference::push_il_reborrow;
use crate::codegen::size::use_callee;
use crate::error::{Location, Result, UNUSED_RESULT, e0000, e0012, list};
use crate::program::Program;
use crate::program::assoc::is_assoc_name;
use crate::program::callee::{Callee, GenericParam};
use crate::program::drops::NeedsDrop;
use crate::program::traits::search::{Reason, Unsatisfied};
use crate::program::traits::{StdTrait, is_same_type};
use crate::program::types::{MUT_REF_USAGE, RRType, RefKind, Type, TypeArgs};
use crate::standard::is_std;
use crate::syntax::ast::{Node, NodeKind};
use crate::syntax::token::Token;

/// `expect`型の場所に`actual`型の値を入れられない場合は、エラーを報告する
pub(super) fn check_type(at: Location, expect: &Type, actual: &Type) {
    if !expect.accepts(actual) {
        e0012(at, expect, actual);
    }
}

/// `check_type`で調べた後で、スタックにある`actual`型の値を、`expect`型の場所に入れる値にする
pub(super) fn push_il_checked(p: &Program, token: &[Token], expect: &Type, actual: &Type) {
    check_type(p.at(token), expect, actual);
    push_il_reborrow(p, expect, actual);
}

/// .NETでは、`&mut T`を変数や引数以外に入れることができない
pub(super) fn check_storable(at: Location, ty: &Type, container: &str) {
    if ty.is_mut_ref() {
        e0000(
            at,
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
        e0000(self.at, &message);
        self.at.help(match self.query {
            Some(_) => "call `.ignore()` instead to ignore the failure intentionally",
            None => UNUSED_RESULT,
        });
    }

    /// 文の値を捨てる場合の検査。何もしない文になるイテレータも、エラーにする
    pub(super) fn check(&self, p: &Program, ty: &Type) {
        self.check_result(ty);
        if !matches!(ty, Type::Ptr(..) | Type::Never) && p.implements(ty, StdTrait::Iterator) {
            e0000(
                self.at,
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
        e0000(
            at,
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
    let witnesses = declared.bounds.iter().map(|bound| {
        let (ty, of_trait) = (bound.ty.substitute(args).get_type(), bound.of_trait.substitute(args).get_type());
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
        reason,
    } = &causes[0];
    let is_required = |Unsatisfied { ty, of_trait, .. }: &Unsatisfied| {
        let of_trait = p.shown_trait(ty, of_trait);
        format!("it is required for `{ty}` to implement `{of_trait}`")
    };
    if !matches!(reason, Reason::NotImplemented) {
        e0000(at, &p.suggest_cause(causes).unwrap());
        return at.help(&match reason {
            Reason::Mismatch { .. } => is_required(&causes[1]),
            // 条件が、同じ条件を必要としている場合など
            _ => "the bounds of `impl`s can be nested up to 128 levels deep".to_string(),
        });
    }
    e0000(
        at,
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
        at.help(&help);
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

/// 値をコピーする、標準ライブラリの`Vec`や`HashMap`などのメソッドを、`Copy`ではない値に使った場合は、値を参照する方法を説明する。
/// `ty`は、メソッドの前にある値の型
pub(super) fn check_copied(at: Location, p: &Program, ty: &Type, callee: &Callee) -> Result<()> {
    let name = callee.name.rsplit('.').next().unwrap_or(&callee.name);
    let refer = match ty {
        Type::Vec(_) | Type::Array(..) => "v",
        Type::Class(_, None, path, name, ..) if is_std(path) => match name.as_str() {
            "HashMap" => "map",
            "HashSet" => "set",
            "VecDeque" => "queue",
            "BinaryHeap" => "heap",
            _ => return Ok(()),
        },
        _ => return Ok(()),
    };
    let copy = StdTrait::Copy.ty();
    let bounds = callee.declared.iter().flat_map(|declared| &declared.bounds);
    let of_type = ty.type_args();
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
    let (copied, help) = match (refer, name) {
        ("map", "get") => (
            "the value",
            "check the key with `map.contains_key(&key)`, and use `&map[&key]` to get the reference to the value".to_string(),
        ),
        ("queue", "get") => (
            "the value",
            "check the index with `i < queue.len()`, and use `&queue[i]` to get the reference to the value".to_string(),
        ),
        (_, "first" | "front") => (
            "the value",
            format!("check that it is not empty, and use `&{refer}[0]` to get the reference to the value"),
        ),
        (_, "last" | "back") => (
            "the value",
            format!("check that it is not empty, and use `&{refer}[{refer}.len() - 1]` to get the reference to the value"),
        ),
        ("map", _) => (
            "the keys or the values",
            "use `for (key, value) in &map` to get the references to the keys and the values".to_string(),
        ),
        _ => (
            "the values",
            format!("use `for x in &{refer}` to get the references to the values"),
        ),
    };
    e0000(
        at,
        &format!(
            "cannot use `{name}` for `{ty}`, because it copies {copied}, but `{item_ty}` does not implement `Copy`"
        ),
    );
    at.help(&help);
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
            &format!("use `{ty}` in `{name}` of .NET"),
            |method| format!(".NET does not know when to call its `{method}`"),
            &help,
        )?;
        let action = format!("use `{ty}` in `{name}` of .NET");
        check_duplicated(at, p, &ty, &action, &suggest_std(name))?;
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
    action: &str,
    help: &str,
) -> Result<()> {
    // 標準ライブラリは、値を複製しないように書いてある
    if p.implements(ty, StdTrait::Copy) || is_std(&p.current_mod.borrow()) {
        return Ok(());
    }
    e0000(
        at,
        &format!(
            "cannot {action}, because .NET copies the values, but `{ty}` does not implement `Copy`"
        ),
    );
    let by_copy = p.suggest_copy_impl(ty);
    at.help(by_copy.as_deref().unwrap_or(help));
    Err(())
}

/// `ty`型の値に後始末が必要な場合は、いつ使い終わるのか分からなくなる`action`ができないので、エラーを報告する。
/// `reason`は、後始末をする関数の名前から、できない理由を作る。
/// 型引数は、`Copy`を実装していなければ、後始末が必要な型になる可能性がある
pub(super) fn check_dropped(
    at: Location,
    p: &Program,
    ty: &Type,
    action: &str,
    reason: impl Fn(&str) -> String,
    help: &str,
) -> Result<()> {
    // 標準ライブラリは、型引数の型の値を複製しないように書いてある
    let param = p
        .find_droppable_param(ty)
        .filter(|_| !is_std(&p.current_mod.borrow()));
    let (reason, help) = match (p.needs_drop(ty), param) {
        (NeedsDrop::Yes, _) => (reason("Drop"), help.to_string()),
        (NeedsDrop::Maybe | NeedsDrop::Dispose, Some(param)) => (
            format!("`{param}` may be a type that needs `Drop`"),
            p.suggest_impl(&param, &StdTrait::Copy.ty())
                .unwrap_or_default(),
        ),
        (NeedsDrop::Dispose, None) => (reason("Dispose"), help.to_string()),
        (NeedsDrop::Maybe, None) | (NeedsDrop::No, _) => return Ok(()),
    };
    e0000(at, &format!("cannot {action}, because {reason}"));
    at.help(&help);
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
            Type::Ptr(..) if is_foreign => {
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
            e0000(
                at,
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
