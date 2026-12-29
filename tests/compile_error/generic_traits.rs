//! 型引数のあるトレイト

use crate::check;

const CONVERT: &str = "trait Convert<T> { fn convert(value: T) -> Self; } struct S {} impl Convert<i32> for S { fn convert(value: i32) -> S { S {} } } impl Convert<bool> for S { fn convert(value: bool) -> S { S {} } }";

#[test]
fn declaration() {
    check(
        "trait A<T: Display> {} fn main() {}",
        &[
            "bounds of the generic parameters of a trait are not supported yet",
            "help: write it on the functions that need it, such as `where T: Display`",
            "test.ad:1:10\n",
        ],
    );
    check(
        "trait A<T = i32, U> {} fn main() {}",
        &[
            "generic parameters with a default type must come after the others",
            "test.ad:1:18\n",
        ],
    );
    check(
        "trait A<T, T> {} fn main() {}",
        &["the name `T` is already used for a generic parameter"],
    );
    check(
        "trait A<T> { fn f<T>(x: T); } fn main() {}",
        &["the name `T` is already used for a generic parameter"],
    );
    check("trait A<T {} fn main() {}", &["error[E0"]);
    check("trait A<Self> {} fn main() {}", &["error[E0003]"]);
    check(
        "trait A<T = Unknown> {} fn main() {}",
        &["error[E0016]", "test.ad:1:13\n"],
    );
}

/// 型引数を変えながら、終わらずに継承するものも誤りになる
#[test]
fn cyclic() {
    for source in [
        "trait A<T>: A<Vec<T>> {}",
        "trait A<T>: B<(T, T)> {} trait B<T>: A<(T, T)> {}",
        "trait A<T>: B<(T, T)> {} trait B<T>: A<(T, T)> {} struct S {} impl A<i32> for S {} fn f<X: A<i32>>(x: X) {} fn g() { f(S {}); }",
    ] {
        check(
            &format!("{source} fn main() {{}}"),
            &["the trait `A` is a supertrait of itself", "test.ad:1:13\n"],
        );
    }
}

#[test]
fn arguments() {
    let check = |item: &str, expects: &[&str]| {
        check(&format!("{CONVERT}\n{item} fn main() {{}}"), expects);
    };
    check(
        "impl Convert for string {}",
        &["missing generics for `Convert`", "test.ad:2:6\n"],
    );
    check(
        "impl Convert<i32, i32> for string {}",
        &[
            "`Convert` takes 1 generic argument but 2 generic arguments were supplied",
            "test.ad:2:6\n",
        ],
    );
    check(
        "fn f<T: Convert>() {}",
        &["missing generics for `Convert`", "test.ad:2:9\n"],
    );
    check(
        "fn f() { Convert::<i32, i32>::convert(1); }",
        &["`Convert` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check(
        "impl Convert<&mut i32> for string {}",
        &["cannot use a `&mut` reference as a generic argument of `Convert`"],
    );
    check(
        "trait A {} impl A<i32> for S {}",
        &["`A` takes no generic arguments"],
    );
}

#[test]
fn implementation() {
    let check = |item: &str, expects: &[&str]| {
        check(&format!("{CONVERT}\n{item} fn main() {{}}"), expects);
    };
    check(
        "impl Convert<string> for S { fn convert(value: i32) -> S { S {} } }",
        &["expected `fn convert(string) -> S`, found `fn convert(i32) -> S`"],
    );
    check(
        "impl Convert<i32> for S { fn convert(value: i32) -> S { S {} } }",
        &["conflicting implementations of the trait `Convert<i32>` for `S`"],
    );
    check(
        "impl<T> Convert<T> for S { fn convert(value: T) -> S { S {} } }",
        &[
            "conflicting implementations of the trait `Convert<",
            "is also implemented for `S`",
        ],
    );
    check(
        "impl<T> Convert<i32> for string { fn convert(value: i32) -> string { \"\" } }",
        &["the generic parameter `T` is used in neither `Convert<i32>` nor `string`"],
    );
    // 継承元の型引数が違う
    check(
        "trait A<T>: Convert<T> {} impl A<string> for S {}",
        &["the trait `Convert<string>` is not implemented for `S`"],
    );
}

#[test]
fn unsatisfied() {
    check(
        &format!("{CONVERT} fn main() {{\nS::convert(\"a\"); }}"),
        &[
            "the trait `Convert<string>` is not implemented for `S`",
            "help: `S` implements `Convert<i32>` and `Convert<bool>`",
            "test.ad:2:1\n",
        ],
    );
    check(
        &format!("{CONVERT} fn main() {{\nConvert::convert(1); }}"),
        &["type annotations needed for `Self` of `Convert::convert`"],
    );
    // 条件に書いた型引数だけを使える
    check(
        &format!(
            "{CONVERT} fn f<T: Convert<i32>, U>(value: U) -> T {{\nT::convert(value) }} fn main() {{}}"
        ),
        &["error[E0012]", "expected `i32`, found `U`"],
    );
}

/// どの`impl`を使うか決まらない
#[test]
fn ambiguous() {
    let header = "trait A<T> { fn f(&self); fn g(&self) -> T; } struct S {} impl A<i32> for S { fn f(&self) {} fn g(&self) -> i32 { 1 } } impl A<bool> for S { fn f(&self) {} fn g(&self) -> bool { true } }";
    check(
        &format!("{header} fn main() {{\nS {{}}.f(); }}"),
        &[
            "type annotations needed for the generic arguments of `f`",
            "help: write them explicitly, such as `A::<i32>::f`",
            "test.ad:2:6\n",
        ],
    );
    check(
        &format!("{header} fn main() {{\nlet x = S {{}}.g(); }}"),
        &["type annotations needed", "test.ad:2:"],
    );
    check(
        &format!("{header} fn main() {{\nA::<string>::f(&S {{}}); }}"),
        &["the trait `A<string>` is not implemented for `S`"],
    );
}
