//! .NETのオブジェクトから、実際の型の値を取り出す`std::any::downcast`

use crate::codegen::check::{check_dropped, check_duplicated};
use crate::codegen::unit::push_il_action_to_fn;
use crate::error::{Code, Location, Result, report_error};
use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};

/// `Callee::name`での名前
const DOWNCAST: &str = "<std>.any.downcast";

/// `callee`が`std::any::downcast`の場合は、調べる型
pub(super) fn downcast_type(callee: &Callee) -> Option<Type> {
    let is_downcast = callee.owner.is_none() && callee.name == DOWNCAST;
    is_downcast.then(|| callee.type_args[0].get_type())
}

/// 値が`ty`型かどうかを、実行時に正しく調べられない場合は、エラーを報告する
pub(super) fn check_downcast(at: Location, p: &Program, ty: &Type) -> Result<()> {
    let action = format!("take a value of type `{ty}` out of a .NET object");
    if ty.referred().is_some() {
        report_error(
            at,
            Code::CannotDowncast,
            &format!("cannot {action}, because a reference cannot be stored in it"),
        );
        return Err(());
    }
    // 関数の中身は、型引数が決まる前に調べるので、下の検査をできない
    if let Some(param) = ty.find_param() {
        report_error(
            at,
            Code::CannotDowncast,
            &format!("cannot {action}, because the type `{param}` is not known here"),
        );
        at.help(&format!(
            "receive a function such as `std::any::downcast::<i32>` as an argument of the type `fn(System::Object) -> Option<{param}>`"
        ));
        return Err(());
    }
    // `Send`は型検査のためだけのもので、実行時には残らない
    if ty.has_sent_fn() {
        report_error(
            at,
            Code::CannotDowncast,
            &format!("cannot {action}, because the closure may change the variables that it uses"),
        );
        at.help("write the type without `Send`");
        return Err(());
    }
    if let Type::Owned(_) = ty {
        report_error(
            at,
            Code::CannotDowncast,
            &format!("cannot {action}, because the object is not owned"),
        );
        at.help(&format!(
            "write `Shared<{ty}>` to refer to the value without owning it"
        ));
        return Err(());
    }
    // 取り出した値は複製なので、後始末をすると、元の値の後始末と重なってしまう
    let help = "keep the value in a variable or a `Vec` instead of a .NET object";
    let reason = |method: &str| format!("its `{method}` would be called more than once");
    let code = Code::CannotDowncast;
    check_dropped(at, p, ty, code, &action, reason, help)?;
    let help = match ty {
        Type::Vec(item) if p.implements(&item.get_type(), StdTrait::Copy) => format!(
            "use `std::any::downcast::<System::Collections::Generic::IEnumerable<{}>>(x)`, and copy the items with `System::Linq::Enumerable::ToList`",
            item.get_type()
        ),
        _ => help.to_string(),
    };
    check_duplicated(at, p, ty, code, &action, &help)?;
    match find_copied_item(p, ty) {
        Some(item) => {
            let help = "use a `for` loop before you pass the value to .NET";
            check_duplicated(at, p, &item, code, &action, help)
        }
        None => Ok(()),
    }
}

/// `IEnumerable<T>`のように、`ty`型の値から何度も取り出せる、`Copy`ではない値の型。
/// `Vec<T>`は`Object`に変換できるので、取り出す時に調べる必要がある
fn find_copied_item(p: &Program, ty: &Type) -> Option<Type> {
    let is_foreign = matches!(ty, Type::Class(_, Some(_), ..) | Type::ForeignArray(_));
    ty.contents().into_iter().find_map(|item| {
        let item = item.get_type();
        if is_foreign && !p.implements(&item, StdTrait::Copy) {
            return Some(item);
        }
        find_copied_item(p, &item)
    })
}

/// .NETが作った`System.Action`でもよい型の場合は、その仮引数の型
fn action_params(ty: &Type) -> Option<&[RRType]> {
    match ty {
        Type::Fn(_, params, rettype)
            if rettype.is_type(&Type::Unit) && ty.delegate_name().is_some() =>
        {
            Some(params)
        }
        _ => None,
    }
}

/// スタックにあるオブジェクトを、`downcast`の本体で、`ty`型かどうかを調べられるようにする
pub(super) fn push_il_downcast_target(p: &Program, ty: &Type) {
    if let Some(params) = action_params(ty) {
        push_il_action_to_fn(p, params);
    }
}

/// `downcast::<ty>`を、呼び出さずに値として使えるか。`push_il_downcast_target`が必要な型では使えない
pub(super) fn check_downcast_value(at: Location, ty: &Type) -> Result<()> {
    if action_params(ty).is_none() {
        return Ok(());
    }
    report_error(
        at,
        Code::CannotDowncast,
        &format!("`downcast::<{ty}>` cannot be used as a value"),
    );
    at.help(&format!(
        "write a closure that calls it: `|x| std::any::downcast::<{ty}>(x)`"
    ));
    Err(())
}
