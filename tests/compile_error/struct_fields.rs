//! 構造体の値の、フィールドの名前

use super::check;

#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) -> String {
    check(
        &format!(
            "fn main() {{ {stmts} }}\nstruct P {{ x: i32, y: string }} struct W<T> {{ v: T }} mod m {{ pub struct S {{ pub a: i32, b: i32, c: i32 }} }}"
        ),
        expects,
    )
}

/// 前の書き方
#[test]
fn no_name() {
    for (value, column) in [
        ("P { 1, \"a\" }", 17),
        ("P { x: 1, \"a\" }", 23),
        ("P { &x, y: 1 }", 17),
        ("P { x.y }", 17),
        ("P { mut x }", 17),
        ("P { _: 1 }", 17),
        ("P { ..p }", 17),
        ("P { x: P { 1, 2 }, y }", 24),
        ("P { { 1 }, y }", 17),
    ] {
        check_main(
            &format!("{value}; let a = 1;"),
            &[
                "expected the name of a field",
                &format!("test.ad:1:{column}\n"),
                "help: write the name of the field before the value: `name: value`",
                "due to 1 previous error",
            ],
        );
    }
    check_main(
        "P { x: 1 y: \"a\" };",
        &["error[E0008]", "test.ad:1:22\n", "due to 1 previous error"],
    );
    check("struct P { x: i32 } fn main() { P { x", &["test.ad:1:"]);
    check("struct P { x: i32 } fn main() { P { x:", &["test.ad:1:"]);
    check("struct P { x: i32 } fn main() { P {", &["test.ad:1:"]);
}

#[test]
fn names() {
    check_main(
        "P { x: 1, z: 2 };",
        &[
            "error[E0015]: no field `z` on type `P`",
            "test.ad:1:23\n",
            "help: `P` has `x` and `y`",
        ],
    );
    check_main(
        "P { x: 1, y: \"a\", x: 2 };",
        &["the field `x` is written more than once", "test.ad:1:31\n"],
    );
    check_main(
        "P { y: \"a\" };",
        &[
            "error[E0017]: missing field `x` in initializer of `P`",
            "test.ad:1:13\n",
        ],
    );
    check_main(
        "P {};",
        &["error[E0017]: missing fields `x` and `y` in initializer of `P`"],
    );
    check_main("W { w: 1 };", &["error[E0015]", "help: `W<_>` has `v`"]);
    // 変数の名前と同じフィールドだけを、省略できる
    check_main("P { x, y: \"a\" };", &["error[E0007]", "`x`"]);
}

#[test]
fn types() {
    // 書いた順番が違っても、それぞれのフィールドの型と比べる
    check_main("P { y: 1, x: 1 };", &["error[E0012]", "test.ad:1:20\n"]);
    check_main(
        "let x = \"a\"; P { y: \"a\", x };",
        &["error[E0012]", "test.ad:1:38\n"],
    );
}

#[test]
fn private() {
    check_main(
        "m::S { a: 1, b: 2, c: 3 };",
        &["error[E0031]", "field `b`", "test.ad:1:26\n"],
    );
    // 見えないフィールドは、書くように案内しない
    let error = check_main("m::S { a: 1 };", &["error[E0031]", "field `b`"]);
    assert!(!error.contains("missing"), "{error}");
    check_main("m::S { z: 1 };", &["error[E0015]", "help: `S` has `a`\n"]);
}

/// 値は、書いた順番に計算するので、移動も同じ順番に調べる
#[test]
fn moves() {
    let source = |value: &str| {
        format!(
            "struct V {{ v: Vec<i32>, n: i32 }} enum E {{ V {{ v: Vec<i32>, n: i32 }} }}\nfn main() {{ let v = Vec::new(); {value}; }}"
        )
    };
    for name in ["V", "E::V"] {
        check(
            &source(&format!("{name} {{ v, n: v.len() }}")),
            &["use of moved value: `v`"],
        );
    }
}
