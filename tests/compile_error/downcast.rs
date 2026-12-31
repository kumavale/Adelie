//! 失敗することがある`as`と、`std::any::downcast`で調べられない型

use super::check;

const USES: &str = "use std::any::downcast; use System::Object; use System::IO::{MemoryStream, Stream}; use System::Collections::Generic::IEnumerable; struct S { x: i32 }";

/// `items`を定義して、`main`の中に`stmts`だけを書いたプログラム。エラーが1つだけであることも確認する
#[track_caller]
fn check_program(items: &str, stmts: &str, expects: &[&str]) {
    let source = format!("{USES}\n{items}\nfn main() {{\n{stmts}\n}}");
    let errors = check(&source, expects);
    let count = errors
        .matches("could not compile due to 1 previous error")
        .count();
    assert_eq!(count, 1, "{errors}");
}

/// `as`は、必ず成功する変換だけに使える
#[test]
fn narrowing_casts() {
    for (stmts, ty, from, instead) in [
        (
            "1 as Object as i32;",
            "i32",
            "Object",
            "std::any::downcast::<i32>(x)",
        ),
        (
            "let o = \"a\" as System::ICloneable; o as string;",
            "string",
            "ICloneable",
            "std::any::downcast::<string>(x)",
        ),
        (
            "let o = (|| {}) as Object; o as fn();",
            "fn()",
            "Object",
            "std::any::downcast::<fn()>(x)",
        ),
        (
            "let s = MemoryStream(); let o = s as Object; o as MemoryStream;",
            "Shared<MemoryStream>",
            "Object",
            "std::any::downcast::<Shared<MemoryStream>>(x)",
        ),
        (
            "let s = MemoryStream() as Stream; s as MemoryStream;",
            "MemoryStream",
            "Stream",
            "std::any::downcast::<Shared<MemoryStream>>(x as System::Object)",
        ),
        (
            "let s = MemoryStream() as Stream; s as Shared<MemoryStream>;",
            "Shared<MemoryStream>",
            "Stream",
            "std::any::downcast::<Shared<MemoryStream>>(x as System::Object)",
        ),
    ] {
        check_program(
            "",
            stmts,
            &[
                &format!("error[E0308]: cannot cast as `{ty}`\n --> test.ad:4:"),
                &format!(
                    "help: the value of type `{from}` may be of another type. Use `{instead}`, which returns `None` in that case\n"
                ),
            ],
        );
    }
    // 関係のない型の場合
    let errors = check(
        &format!("{USES}\nfn main() {{ System::Random() as System::Text::StringBuilder; }}"),
        &["error[E0308]: cannot cast as `StringBuilder`"],
    );
    assert!(!errors.contains("downcast"), "{errors}");
}

/// 型引数の型は、関数の中では分からない。例えば、`fn() + Send`は、実行時に`fn()`と区別できない
#[test]
fn generic_types() {
    for (body, ty) in [
        ("downcast::<T>(o)", "T"),
        ("downcast::<Option<T>>(o)", "Option<T>"),
        ("o as T", "T"),
        ("downcast::<T>", "T"),
    ] {
        check_program(
            &format!("fn f<T: Copy>(o: Object) {{ {body}; }}"),
            "f::<fn() + Send>(|| {});",
            &[
                &format!(
                    "cannot take a value of type `{ty}` out of a .NET object, because the type `T` is not known here\n --> test.ad:2:28\n"
                ),
                "help: receive a function such as `std::any::downcast::<i32>` as an argument of the type `fn(System::Object) -> Option<T>`\n",
            ],
        );
    }
    check_program(
        "trait Tr { fn f(o: Object) { downcast::<Self>(o); } } impl Tr for i32 {}",
        "i32::f(1);",
        &["because the type `Self` is not known here\n --> test.ad:2:30\n"],
    );
}

#[test]
fn unsupported_types() {
    for (ty, reason, help) in [
        ("&i32", "a reference cannot be stored in it", ""),
        (
            "fn() + Send",
            "the closure may change the variables that it uses",
            "write the type without `Send`",
        ),
        (
            "Option<fn() + Send>",
            "the closure may change the variables that it uses",
            "write the type without `Send`",
        ),
        (
            "MemoryStream",
            "the object is not owned",
            "write `Shared<MemoryStream>` to refer to the value without owning it",
        ),
        (
            "S",
            ".NET copies the values, but `S` does not implement `Copy`",
            "add `#[derive(Copy)]` to `S`",
        ),
        (
            "Vec<i32>",
            ".NET copies the values, but `Vec<i32>` does not implement `Copy`",
            "use `std::any::downcast::<System::Collections::Generic::IEnumerable<i32>>(x)`, and copy the items with `System::Linq::Enumerable::ToList`",
        ),
        (
            "dyn std::fmt::Display",
            "the value in `dyn Display` may need `Drop`",
            "keep the value in a variable or a `Vec` instead of a .NET object",
        ),
        // 値を取り出すたびに、複製してしまう
        (
            "IEnumerable<S>",
            ".NET copies the values, but `S` does not implement `Copy`",
            "add `#[derive(Copy)]` to `S`",
        ),
        (
            "(i32, IEnumerable<IEnumerable<Vec<i32>>>)",
            ".NET copies the values, but `Vec<i32>` does not implement `Copy`",
            "use a `for` loop before you pass the value to .NET",
        ),
    ] {
        check_program(
            "",
            &format!("downcast::<{ty}>(1);"),
            &[
                "error[E0704]: cannot take a value of type `",
                &format!("out of a .NET object, because {reason}\n --> test.ad:4:1\n"),
                help,
            ],
        );
    }
    check_program("", "let _x = downcast(1);", &["type annotations needed"]);
}

#[test]
fn arguments() {
    check_program(
        "",
        "downcast::<i32>(MemoryStream());",
        &[
            "error[E0301]: expected `Object`, found `MemoryStream`\n --> test.ad:4:17\n",
            "help: use `x as System::Object` to refer to the value without owning it\n",
        ],
    );
    // .NETが作った`System.Action`を変換するには、呼び出す場所が必要
    check_program(
        "",
        "let f = downcast::<fn(i32)>; f(1);",
        &[
            "error[E0704]: `downcast::<fn(i32)>` cannot be used as a value\n --> test.ad:4:9\n",
            "help: write a closure that calls it: `|x| std::any::downcast::<fn(i32)>(x)`\n",
        ],
    );
}

/// 取り出した値は、元の値が使っている参照を使う
#[test]
fn borrowing() {
    check(
        &format!(
            "{USES}
fn main() {{
let mut v = Vec::from([1]);
let object = (|| v[0] = 9) as Object;
let first = &v[0];
downcast::<fn()>(object).unwrap()();
println!(*first);
}}"
        ),
        &["the closure cannot change `v` because it is borrowed\n --> test.ad:6:1\n"],
    );
    check_program(
        "",
        "let mut v = Vec::from([1]);
let object = System::Linq::Enumerable::Skip(&v, 1) as Object;
let items = downcast::<IEnumerable<i32>>(object).unwrap();
v.push(3);
println!(System::Linq::Enumerable::Count(items));",
        &["cannot borrow `v` as mutable because it is already borrowed\n --> test.ad:7:3\n"],
    );
}
