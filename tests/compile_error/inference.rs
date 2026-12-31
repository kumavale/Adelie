use super::check;

#[test]
fn placeholder() {
    let message = "the placeholder `_` is not allowed in the types of items";
    check("fn f(a: _) {} fn main() {}", &[message, "test.ad:1:9\n"]);
    check(
        "fn f() -> Vec<_> { Vec::new() } fn main() {}",
        &[message, "test.ad:1:15\n"],
    );
    check(
        "struct A { v: Vec<_> } fn main() {}",
        &[message, "test.ad:1:19\n"],
    );
    check(
        "fn main() { let v: Vec<_> = Vec::new(); }",
        &["type annotations needed for `v`", "test.ad:1:17\n"],
    );
    check(
        "fn main() { let v: Vec<_> = 1; }",
        &["error[E0301]", "test.ad:1:17\n", "due to 1 previous"],
    );
    check(
        "fn main() { println!(1 as _); }",
        &["type annotations needed for this cast", "test.ad:1:22\n"],
    );
}

/// 値の型が決まっていないと、意味が決まらない式
#[test]
fn ignored_variable() {
    let message = "type annotations needed for `_`\n";
    check("fn main() { let _; }", &[message, "test.ad:1:17\n"]);
    check("fn main() { let _ = Vec::new(); }", &[message]);
}

#[test]
fn unknown_type() {
    for (expr, column) in [
        ("v[0].f()", 42),
        ("v[0].x", 42),
        ("*v[0]", 37),
        ("v[0][0]", 41),
        ("v[0]()", 37),
    ] {
        check(
            &format!("fn main() {{ let mut v = Vec::new(); {expr}; v.push(1); }}"),
            &[
                "error[E0302]: type annotations needed\n",
                &format!("test.ad:1:{column}\n"),
                "help: the type of this value must be known at this point",
            ],
        );
    }
    check(
        "fn main() { let mut v = Vec::new(); System::Math::Max(1, v[0]); v.push(1); }",
        &[
            "type annotations needed for argument 2 of `Max`",
            "test.ad:1:37\n",
        ],
    );
}

/// 仮引数や戻り値の型が決まらないクロージャ
#[test]
fn unknown_closure() {
    let check_main = |stmts: &str, column: usize, help: &str| {
        let position = format!("test.ad:1:{column}\n");
        check(
            &format!("fn main() {{ {stmts} }}"),
            &[
                "type annotations needed for this closure",
                &position,
                help,
                "due to 1 previous",
            ],
        );
    };
    let params = "help: write the types of the parameters, such as `|x: i32| x + 1`";
    check_main("let f = |a: i32, b| {};", 21, params);
    check_main("let f = |v: Vec<_>| {};", 21, params);
    check_main("let f = |x| x; f(f);", 21, params);
    check_main("System::Console::WriteLine(|x| x);", 40, params);
    check_main(
        "let f = || Vec::new();",
        21,
        "help: write the type of the result, such as `|| -> Vec<i32> { Vec::new() }`",
    );
    // 結果の型が合わないことが原因の場合
    for (closure, found) in [("|x| x + 1", "{integer}"), ("next", "i32")] {
        check(
            &format!("fn next(x: i32) -> i32 {{ x }} fn main() {{ Some(1).and_then({closure}); }}"),
            &[
                &format!("error[E0301]: expected `Option<_>`, found `{found}`"),
                "test.ad:1:59\n",
                "due to 1 previous",
            ],
        );
    }
    // 引数の数が違うことが原因なので、型が決まらないことは報告しない
    check(
        "fn f() {} fn main() { f(|x| x); }",
        &["error[E0303]", "due to 1 previous"],
    );
}

/// `()`型だと後から分かる式
#[test]
fn late_unit() {
    let check_main = |stmt: &str| {
        check(
            &format!(
                "fn main() {{ let mut v = Vec::new(); let f = |x| {{}}; let g = || {{ {stmt} }}; v.push(1); }}"
            ),
            &["error[E0301]", "test.ad:1:49\n"],
        );
    };
    check_main("let a: i32 = f(v[0]);");
    check_main("let a: &i32 = &f(v[0]);");
    check_main("let a: Box<i32> = Box::new(f(v[0]));");
}

/// 値を入れることのない変数
#[test]
fn never() {
    check(
        "fn main() { let a = loop {}; a.f(); }",
        &["error[E0302]: type annotations needed\n"],
    );
}
