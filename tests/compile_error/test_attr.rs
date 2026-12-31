//! `#[test]`

use crate::{check, check_command};

/// `adelie test`で確認する
#[track_caller]
fn check_test(source: &str, expects: &[&str]) {
    check_command("test", &[("test.ad", source)], expects);
}

#[test]
fn signature() {
    check_test(
        "#[test] fn f(a: i32) { println!(a); }",
        &["the test `f` cannot take arguments\n --> test.ad:1:12"],
    );
    check_test(
        "#[test] fn f<T>() {}",
        &["the test `f` cannot be generic\n --> test.ad:1:12"],
    );
    check_test(
        "#[test] fn f() -> i32 { 1 }",
        &["the test `f` can only return `()` or `Result<(), E>`\n --> test.ad:1:12"],
    );
    check_test(
        "struct E {} #[test] fn f() -> Result<(), E> { Ok(()) }",
        &[
            "the trait `Display` is not implemented for `E`\n --> test.ad:1:24",
            "help: the error that the test `f` returns is shown with `Display`",
        ],
    );
}

/// 使える場所と書き方は、`build`でも確認する
#[test]
fn placement() {
    for item in [
        "struct S {}",
        "enum E { A }",
        "impl S {}",
        "use a::b;",
        "extern {}",
        "const A: i32 = 1;",
        "type A = i32;",
        "",
    ] {
        check(
            &format!("#[test]\n{item} fn main() {{}}").replace("\n fn", "\nstruct S {} fn"),
            &["`#[test]` can be used only for a function or a module\n --> test.ad:1:3"],
        );
    }
    check(
        "extern { mod A { #[test] fn f(); } } fn main() {}",
        &["`#[test]` can be used only for a function or a module\n --> test.ad:1:20"],
    );
    check(
        "fn main() {} #[test]",
        &["`#[test]` can be used only for a function or a module\n --> test.ad:1:16"],
    );
    check(
        "struct S {} impl S { #[test] fn f() {} } fn main() {}",
        &[" --> test.ad:1:22"],
    );
    check(
        "fn main() { #[test] fn f() {} }",
        &["`#[test]` cannot be used in a function\n --> test.ad:1:15"],
    );
}

#[test]
fn options() {
    check(
        "#[test] #[test] fn f() {} fn main() {}",
        &["`#[test]` is written twice\n --> test.ad:1:11"],
    );
    check(
        "#[test(should_panic = \"a\")] fn f() {} fn main() {}",
        &[
            "unknown option `should_panic` of `#[test(..)]`\n --> test.ad:1:8",
            "help: write a part of the expected message: `#[test(panics = \"..\")]`",
        ],
    );
    check(
        "#[test(panics)] fn f() {} fn main() {}",
        &["expected `=`, found `)`\n --> test.ad:1:14"],
    );
    check(
        "#[test(panics = 1)] fn f() {} fn main() {}",
        &["expected a string literal, found `1`\n --> test.ad:1:17"],
    );
    check(
        "#[test(panics = \"a\")] mod tests {} fn main() {}",
        &["`panics` can be used only for a function\n --> test.ad:1:3"],
    );
}

/// `build`では、プログラムに含めないので、呼び出せない
#[test]
fn not_included() {
    check(
        "#[test] fn f() {} fn main() { f(); }",
        &["cannot find function `f` in this scope\n --> test.ad:1:31"],
    );
    check(
        "#[test] mod tests { pub fn g() {} } fn main() { tests::g(); }",
        &["`tests`", " --> test.ad:1:49"],
    );
}

/// `adelie test`では、中身の間違いを報告する
#[test]
fn errors_in_tests() {
    check_test(
        "#[test] mod tests { #[test] fn f() { let a: i32 = \"x\"; println!(a); } }",
        &["expected `i32`, found `string`\n --> test.ad:1:42"],
    );
    check_test(
        "#[test] fn f() {} #[test] fn f() {}",
        &["the name `f` is defined multiple times"],
    );
    // `main`は、なくてもよいが、ある場合は間違いを報告する
    check_test(
        "#[test] fn f() {} fn main() -> i32 { 1 }",
        &["`main` can only return `()` or `Result<(), E>`\n --> test.ad:1:32"],
    );
}
