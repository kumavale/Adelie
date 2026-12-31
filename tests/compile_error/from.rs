//! `From`と、`?`によるエラーの変換

use crate::check;

const ITEMS: &str = "struct A {} struct B {} fn a() -> Result<i32, A> { Err(A {}) }";

/// 変換できないエラー
#[test]
fn unsatisfied() {
    for (function, message, help) in [
        (
            "fn f() -> Result<i32, B> {\nOk(a()?) }",
            "`?` returns the error `A`, but the error of the function is `B`",
            "implement the trait: `impl From<A> for B { .. }`, or convert the error with `.map_err(|error| ..)?`",
        ),
        (
            "fn f() -> Result<i32, string> {\nOk(a()?) }",
            "`?` returns the error `A`, but the error of the function is `string`",
            "implement the trait: `impl Display for A { .. }`, or convert",
        ),
        (
            "fn f<T>() -> Result<i32, T> {\nOk(a()?) }",
            "`?` returns the error `A`, but the error of the function is `T`",
            "add a bound to the generic parameter: `T: From<A>`, or convert",
        ),
        (
            "fn f() -> Result<i32, i64> {\nOk(a()?) }",
            "`?` returns the error `A`, but the error of the function is `i64`",
            "convert the error with `.map_err(|error| ..)?`",
        ),
    ] {
        check(
            &format!("{ITEMS} {function} fn main() {{}}"),
            &[message, &format!("help: {help}"), "test.ad:2:7\n"],
        );
    }
    // 数値同士も、自動的には変換しない
    check(
        "fn f(r: Result<i32, i32>) -> Result<i32, i64> { Ok(r?) } fn main() {}",
        &["`?` returns the error `i32`, but the error of the function is `i64`"],
    );
}

#[test]
fn derive() {
    for item in [
        "enum E { A, B { x: i32 }, C(i32, i32) }",
        "enum E { A, B }",
        "struct E { x: i32 }",
    ] {
        check(
            &format!("#[derive(From)]\n{item} fn main() {{}}"),
            &[
                "`From` cannot be derived for `E`, because it is not an enum with a value that has exactly one field without a name",
                "help: implement the trait: `impl From<..> for E { .. }`",
                "test.ad:1:10\n",
            ],
        );
    }
    check(
        "#[derive(From)] enum E { A(i32), B(i32) } fn main() {}",
        &[
            "conflicting implementations of the trait `From<i32>` for `E`",
            "help: several values of the enum have a field of this type",
            "test.ad:1:10\n",
        ],
    );
    check(
        "#[derive(From)] enum E { A(i32) } impl From<i32> for E { fn from(n: i32) -> E { E::A(n) } } fn main() {}",
        &["conflicting implementations of the trait `From<i32>` for `E`"],
    );
    check(
        "#[derive(From)] enum E { A(Unknown) } fn main() {}",
        &["error[E0201]", "test.ad:1:28\n"],
    );
}

/// `string`への変換は、`Display`の実装で決まる
#[test]
fn string() {
    check(
        "struct A {} impl From<A> for string { fn from(value: A) -> string { \"\" } } fn main() {}",
        &[
            "conflicting implementations of the trait `From<A>` for `string`",
            "help: implement `Display` instead: every type that implements it can be converted to `string`",
        ],
    );
}
