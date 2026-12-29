//! `else`のある`let`と、`&&`でつなげた条件

use super::check;

#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) {
    check(
        &format!("fn main() {{ {stmts} }}\nfn a() -> Option<i32> {{ Some(1) }}"),
        expects,
    );
}

const ONE: &str = "due to 1 previous error\n";

#[test]
fn let_else() {
    let message = "the `else` block of `let` must not continue to the next statement";
    let help = "end the block with `return`, `break`, `continue` or `panic!`";
    check_main(
        "let Some(x) = a() \nelse { }; x;",
        &[message, help, "test.ad:2:6\n", ONE],
    );
    check_main(
        "let Some(x) = a() else { println!(1);\n0 }; x;",
        &[message, "test.ad:2:1\n", ONE],
    );
    check_main(
        "let Some(x) = a() else { if true { return; } }; x;",
        &[message, ONE],
    );
    // `else`の中では、パターンの変数を使えない
    check_main(
        "let Some(x) = a() else { \nx; return; }; x;",
        &["cannot find value `x`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "let \n(x, y) = (1, 2) else { return; }; x; y;",
        &[
            "this pattern matches all of the values, so the `else` block is never used",
            "help: remove `else` and its block",
            "test.ad:2:1\n",
            ONE,
        ],
    );
    check_main(
        "let x = a() \nelse { return; }; x;",
        &[
            "a variable matches all of the values, so the `else` block is never used",
            "help: write a pattern: `let Some(x) = .. else { return };`",
            "test.ad:2:1\n",
            ONE,
        ],
    );
    check_main(
        "let Some(x) = a(); x;",
        &[
            "the pattern of `let` must match all of the values, but `Option::None` is not covered",
            "help: write what to do with the other values after `else`: `let .. = .. else { return };`",
        ],
    );
    check_main(
        "let Some(x) = a() else \nreturn; x;",
        &[
            "error[E0001]: expected `{`, found `return`",
            "test.ad:2:1\n",
        ],
    );
    check_main(
        "let Some(x) = \n1 else { return; }; x;",
        &["error[E0012]: expected `{integer}`, found `Option<_>`", ONE],
    );
    check_main(
        "let Some(x) = a() else { return; }; 1;",
        &["the value of the variable `x` is never used", ONE],
    );
}

/// `else`は、後ろの文には続かない
#[test]
fn flow() {
    check_main(
        "let v = Some(Vec::from([1])); let Some(x) = v else { v.is_some(); return; }; x.len(); \nv.is_some();",
        &["use of moved value: `v`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "let y: i32; let Some(x) = a() else { y = 1; y; return; }; x; \ny;",
        &["error[E0027]", "`y`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "let v = Vec::from([1]); let Some(x) = a() else { drop(v); return; }; x; v.len(); drop(v); \nv.len();",
        &["use of moved value: `v`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "let mut v = Some(Vec::from([1])); let Some(x) = &v else { v = None; return; }; \nv = None; x.len();",
        &[
            "cannot assign to `v` because it is borrowed",
            "test.ad:2:1\n",
            ONE,
        ],
    );
}

#[test]
fn chain() {
    let or = "`let` in a condition cannot be connected with `||`";
    for condition in [
        "let Some(x) = a() \n|| true",
        "let Some(x) = a() && x > 0 \n|| true",
        "1 > 0 && let Some(x) = a() \n|| true",
    ] {
        for keyword in ["if", "while"] {
            check_main(
                &format!("{keyword} {condition} {{ x; }}"),
                &[or, "test.ad:2:1\n", ONE],
            );
        }
    }
    let not_condition =
        "`let` can only be a condition of `if` or `while`, not a part of another expression";
    for code in [
        "if true || \nlet Some(x) = a() { }",
        "if (\nlet Some(x) = a()) { }",
        "if true && (\nlet Some(x) = a() && true) { }",
        "if !\nlet Some(x) = a() { }",
        "let b = \nlet Some(x) = a(); b;",
        "let b = true && \nlet Some(x) = a(); b;",
        "println!(\nlet Some(x) = a());",
    ] {
        check_main(code, &[not_condition, "test.ad:2:1\n", ONE]);
    }
    // 変数は、後ろの条件と本体でだけ使える
    check_main(
        "if let Some(x) = a() && x > 0 { } else { \nx; }",
        &["cannot find value `x`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "if \nx > 0 && let Some(x) = a() { x; }",
        &["cannot find value `x`", "test.ad:2:1\n", ONE],
    );
    check_main(
        "if let Some(x) = \nx && let Some(x) = a() { x; }",
        &["cannot find value `x`", "test.ad:2:1\n"],
    );
    check_main(
        "if let \nx = a() && x.is_some() { }",
        &["the condition of `if let` is always true", "test.ad:2:1\n"],
    );
    check_main(
        "loop { while let Some(x) = a() && { break; true } { x; } }",
        &["cannot `break` in the condition of a loop"],
    );
}

/// 条件をつなげた式の型
#[test]
fn chain_types() {
    check_main(
        "if let Some(x) = a() && \nx { }",
        &["error[E0012]: expected `bool`, found `i32`", "2:1\n", ONE],
    );
    check_main(
        "let y = if let Some(x) = a() && x > 0 { x } else \n{ \"\" }; y;",
        &["error[E0012]: expected `i32`, found `string`", "2:1\n", ONE],
    );
    check_main(
        "\nif let Some(x) = a() && x > 0 { x }",
        &[
            "error[E0018]: `if` may be missing an `else` clause",
            "2:1\n",
        ],
    );
    check_main(
        "while let Some(x) = a() && x > 0 { \nx }",
        &["error[E0012]: expected `()`, found `i32`", "2:1\n", ONE],
    );
    check_main(
        "let \nv = if true && let Some(_x) = a() { Vec::new() } else { Vec::new() }; v.len();",
        &["type annotations needed for `v`", "2:1\n", ONE],
    );
    check_main(
        "let v = Some(Vec::from([1])); if let Some(x) = v && x.len() > 3 { } \nv.is_some();",
        &["use of moved value: `v`", "2:1\n", ONE],
    );
    check_main(
        "let y: i32; if let Some(x) = a() && x > 0 { y = 1; } \ny;",
        &["error[E0027]", "`y`", "2:1\n", ONE],
    );
}
