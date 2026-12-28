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

/// .NETのオブジェクトに入れたクロージャは、取り出した時に、参照を使っている値を変えることができない
#[test]
fn stored_closures() {
    let functions = "let mut v = Vec::from([1]); let functions = Dictionary::<i32, fn()>::.ctor();";
    let used = "let p = &v[0]; functions.get_Item(1)(); println!(*p);";
    let expect = &[
        "error: the closure cannot change `v` because it is borrowed",
        "help: the reference created at line 3 is used later through `p` at line 3",
    ];
    for store in [
        "functions.Add(1, || v[0] = 9);",
        // 同じオブジェクトが入っている変数
        "let other = functions; other.Add(1, || v[0] = 9);",
        "let add = || functions.Add(1, || v[0] = 9); add();",
        "let add = |f: fn()| functions.Add(1, f); add(|| v[0] = 9);",
        "fn add(functions: Dictionary<i32, fn()>, f: fn()) { functions.Add(1, f); } add(functions, || v[0] = 9);",
        "let all = Dictionary::.ctor(); all.Add('a', functions); all.get_Item('a').Add(1, || v[0] = 9);",
    ] {
        check_main(&format!("{functions} {store} {used}"), expect);
    }
    for stmts in [
        "let mut v = Vec::from([1]); let o = (|| v[0] = 9) as Object; let p = &v[0]; (o as fn())(); println!(*p);",
        "let mut v = Vec::from([1]); let list = System::Collections::ArrayList::.ctor(); list.Add(|| v[0] = 9); let p = &v[0]; (list.get_Item(0) as fn())(); println!(*p);",
        "let mut v = 1; let lazy = System::Lazy::.ctor(|| { v += 1; v }); let p = &v; println!(lazy.get_Value()); println!(*p);",
        "let mut v = 1; let q = Enumerable::Select(Enumerable::Range(0, 3), |x| { v += x; v }); let p = &v; for x in q { println!(x); } println!(*p);",
    ] {
        check_main(stmts, expect);
    }
    // 呼び出す関数の中では、引数のオブジェクトに、参照の先を使うものを入れられない
    check(
        &format!(
            "{TYPES}\nfn f(d: Dictionary<i32, fn()>, v: &Vec<i32>) {{ let mut it = v.iter(); d.Add(1, || println!(it.next().is_some())); }}\nfn main() {{ f(Dictionary::.ctor(), &Vec::new()); }}"
        ),
        &["a closure that uses an iterator over a reference cannot be used after the function"],
    );
}

/// LINQなどは、繰り返す時に初めて`Vec`を読むので、使い終わるまで`Vec`を変更できない
#[test]
fn lazy_collections() {
    let vec = "let mut v = Vec::from([1, 2]);";
    for (stmts, name) in [
        (
            "let e = Enumerable::Where(&v, |x| x > 1); v.push(3); println!(Enumerable::Count(e));",
            "e",
        ),
        (
            "let e = Enumerable::Select(Enumerable::Where(&v, |x| x > 1), |x| x + 1); v.push(3); println!(Enumerable::Count(e));",
            "e",
        ),
        (
            "let e = Enumerable::GroupBy(&v, |x| x % 2); v.push(3); println!(Enumerable::Count(e));",
            "e",
        ),
        (
            "let e = &v as IEnumerable<i32>; v.push(3); println!(Enumerable::Count(e));",
            "e",
        ),
        (
            "let e = Enumerable::Skip(&v, 1) as Object; v.push(3); println!(Enumerable::Count(e as IEnumerable<i32>));",
            "e",
        ),
        (
            "let e = v.AsReadOnly(); v.push(3); println!(e.get_Count());",
            "e",
        ),
        (
            "let mut e = v.GetEnumerator(); v.push(3); println!(e.MoveNext());",
            "e",
        ),
        (
            "let d = Dictionary::<char, IEnumerable<i32>>::.ctor(); d.Add('a', &v); v.push(3); println!(Enumerable::Count(d.get_Item('a')));",
            "d",
        ),
        (
            "fn f(v: &Vec<i32>) -> IEnumerable<i32> { Enumerable::Skip(v, 1) } let e = f(&v); v.push(3); println!(Enumerable::Count(e));",
            "e",
        ),
    ] {
        check_main(
            &format!("{vec} {stmts}"),
            &[
                "error: cannot borrow `v` as mutable because it is already borrowed",
                &format!(
                    "help: the reference created at line 3 is used later through `{name}` at line 3"
                ),
            ],
        );
    }
    check_main(
        &format!("{vec} for x in Enumerable::Select(&v, |x| x * 2) {{ v.push(x); }}"),
        &[
            "error: cannot borrow `v` as mutable because it is already borrowed",
            "help: the loop is iterating over `v`",
        ],
    );
    check_main(
        &format!(
            "fn f() -> IEnumerable<i32> {{ {vec} v.push(3); Enumerable::Skip(&v, 1) }} println!(Enumerable::Count(f()));"
        ),
        &[
            "error: cannot return a value that refers to the local variable `v`",
            "help: pass the value itself instead of a reference, or copy the items with `System::Linq::Enumerable::ToList`",
        ],
    );
}
