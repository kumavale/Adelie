//! .NETのオブジェクトとの、値のやり取り

use super::check;

const TYPES: &str = "use System::Collections::Generic::{Dictionary, IEnumerable, List}; use System::Linq::Enumerable; use System::Threading::Tasks::Task; use System::Object;
struct S { v: Vec<i32> } struct P { x: i32 } struct D { x: i32 } impl Drop for D { fn drop(&mut self) {} } fn s() -> S { S { v: Vec::new() } }";

/// `main`の中に、`stmts`だけを書いたプログラム。エラーが1つだけであることも確認する
#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) {
    let errors = check(&format!("{TYPES}\nfn main() {{ {stmts} }}"), expects);
    let count = errors
        .matches("could not compile due to 1 previous error")
        .count();
    assert_eq!(count, 1, "{errors}");
}

/// .NETのオブジェクトからは、同じ値を何度も取り出せるので、`Copy`ではない値は渡せない
#[test]
fn duplicated_values() {
    let reason = "because .NET copies the values, but";
    let copy = "does not implement `Copy`";
    for (stmts, action, ty) in [
        (
            "let object = s() as Object; let a = object as S;",
            "take a value of type `S` out of a .NET object",
            "S",
        ),
        (
            "let v = [1] as Object; let a = v as [i32; 1];",
            "take a value of type `[i32; 1]` out of a .NET object",
            "[i32; 1]",
        ),
        (
            "let v = Some(s()) as Object; let a = v as Option<S>;",
            "take a value of type `Option<S>` out of a .NET object",
            "Option<S>",
        ),
        (
            "let d = Dictionary::<string, Vec<i32>>::.ctor();",
            "use `Vec<i32>` in `Dictionary` of .NET",
            "Vec<i32>",
        ),
        (
            "let l = System::Lazy::.ctor(|| s());",
            "use `S` in `Lazy` of .NET",
            "S",
        ),
        (
            "Task::Run(|| Box::new(1i32));",
            "use `Box<i32>` in `Run` of .NET",
            "Box<i32>",
        ),
        (
            "Enumerable::First(&Vec::from([s()]));",
            "use `S` in `First` of .NET",
            "S",
        ),
        (
            "Vec::from([s()]).get_Item(0);",
            "call the .NET method `get_Item` of `Vec<S>`",
            "S",
        ),
        (
            "Vec::from([s()]).ForEach(|x| {});",
            "call the .NET method `ForEach` of `Vec<S>`",
            "S",
        ),
        (
            "[s()].Clone();",
            "call the .NET method `Clone` of `[S; 1]`",
            "S",
        ),
        (
            "let e = Vec::from([s()]) as IEnumerable<S>;",
            "convert `Vec<S>` to `IEnumerable<S>`",
            "S",
        ),
        (
            "let o = 1 as Object; let e = o as IEnumerable<S>;",
            "convert `Object` to `IEnumerable<S>`",
            "S",
        ),
        (
            "fn f(e: IEnumerable<S>) {} f(&Vec::from([s()]));",
            "convert `&Vec<S>` to `IEnumerable<S>`",
            "S",
        ),
        (
            "fn f(e: IEnumerable<D>) {} f(&Vec::from([D { x: 1 }]));",
            "convert `&Vec<D>` to `IEnumerable<D>`",
            "D",
        ),
    ] {
        check_main(
            stmts,
            &[&format!("cannot {action}, {reason} `{ty}` {copy}")],
        );
    }
}

#[test]
fn duplicated_help() {
    check_main(
        "let d = Dictionary::<string, P>::.ctor();",
        &["help: add `#[derive(Copy)]` to `P`", "test.ad:3:21"],
    );
    check_main(
        "let p = P { x: 1 } as Object; p as P;",
        &["help: add `#[derive(Copy)]` to `P`"],
    );
    check_main(
        "let d = Dictionary::<string, S>::.ctor();",
        &["help: use `std::collections::HashMap` instead"],
    );
    check_main(
        "Task::Run(|| s());",
        &["help: use `std::thread::spawn` instead"],
    );
    check_main(
        "Vec::from([s()]).RemoveAll(|x| true);",
        &["help: use the methods of `Vec`, such as `retain` and `sort_by`, or a `for` loop"],
    );
    check_main(
        "let l = Enumerable::ToList(Enumerable::Range(0, 3)) as Object; l as Vec<i32>;",
        &[
            "help: copy the items with `System::Linq::Enumerable::ToList(object as System::Collections::Generic::IEnumerable<i32>)`",
        ],
    );
}
