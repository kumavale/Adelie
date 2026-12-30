use super::check;

/// 使っていない変数の名前と、その位置
fn check_unused(source: &str, variables: &[(&str, &str)]) {
    let mut expected = vec![];
    for (name, position) in variables {
        expected.push(format!("the value of the variable `{name}` is never used"));
        expected.push(format!("test.ad:{position}\n"));
        expected.push(format!("rename it to `_{name}` if this is intentional"));
    }
    expected.push(match variables.len() {
        1 => "due to 1 previous error".to_string(),
        count => format!("due to {count} previous errors"),
    });
    check(
        source,
        &expected.iter().map(String::as_str).collect::<Vec<_>>(),
    );
}

#[test]
fn let_statements() {
    check_unused("fn main() { let a = 1; }", &[("a", "1:17")]);
    check_unused("fn main() { let a: i32; }", &[("a", "1:17")]);
    // 代入するだけでは、使ったことにならない
    check_unused(
        "fn main() { let mut a = 1; a = 2; a += 3; }",
        &[("a", "1:21")],
    );
    check_unused(
        "fn main() { let mut a = 1; let f = || { a = 2; }; f(); }",
        &[("a", "1:21")],
    );
    // 同じ名前の変数は、別の変数になる
    check_unused("fn main() { let a = 1; let a = a + 1; }", &[("a", "1:28")]);
    check_unused(
        "fn main() { let a = { let b = 1; 2 }; }",
        &[("a", "1:17"), ("b", "1:27")],
    );
    check_unused("fn main() { let f = |x: i32| x; }", &[("f", "1:17")]);
}

#[test]
fn patterns() {
    check_unused("fn main() { for i in 0..<3 {} }", &[("i", "1:17")]);
    check_unused(
        "fn main() { let (a, mut b) = (1, 2); }",
        &[("a", "1:18"), ("b", "1:25")],
    );
    check_unused(
        "fn main() { if let Some(a) = Some(1) {} while let Some(b) = Some(1) { break; } }",
        &[("a", "1:25"), ("b", "1:56")],
    );
    check_unused(
        "fn main() { match Some(1) { Some(a) => {}, other => {} } }",
        &[("a", "1:34"), ("other", "1:44")],
    );
    // `|`で区切ったパターンの変数は、1つの変数になる
    check_unused(
        "fn main() { match (1, 2) { (a, 1) | (1, a) => {}, _ => {} } }",
        &[("a", "1:29")],
    );
    check_unused(
        "struct S { a: i32 }\nfn main() { let S { a: b } = S { a: 1 }; }",
        &[("b", "2:24")],
    );
    check(
        "struct S { a: i32 }\nfn main() { let S { a } = S { a: 1 }; }",
        &[
            "the value of the variable `a` is never used",
            "test.ad:2:21\n",
            "write `a: _` to ignore the field",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn functions() {
    // 使っていない関数の中も調べる
    check_unused(
        "fn f<T>(value: T) { let a = 1; }\nfn main() {}",
        &[("a", "1:25")],
    );
    check_unused(
        "trait A { fn f(&self) { let a = 1; } }\nstruct S {}\nimpl S { fn g() { fn h() { let b = 1; } } }\nfn main() {}",
        &[("a", "1:29"), ("b", "3:32")],
    );
    check_unused(
        "fn main() { let f = || { let a = 1; }; f(); }",
        &[("a", "1:30")],
    );
}

#[test]
fn other_errors_first() {
    check(
        "fn main() { let a = 1; let b: i32 = \"b\"; }",
        &["expected `i32`, found `string`", "due to 1 previous error"],
    );
}

const RESULT: &str = "the `Result` is not used, so a failure would not be noticed";
const IGNORE: &str = "or call `.ignore()` to ignore the failure intentionally";

/// `main`の中で`statements`を実行する。`f`は、`Result`を返す
fn check_statements(statements: &str, expects: &[&str]) -> String {
    let source = format!(
        "fn f(x: i32) -> Result<i32, string> {{ Ok(x) }}\nfn each(f: fn(i32)) {{ f(1); }}\nfn main() {{\n{statements}\n}}"
    );
    check(&source, expects)
}

#[test]
fn results() {
    let positions = [
        ("f(1);", "4:1\n"),
        ("let _ = f(1);", "4:9\n"),
        ("let r = f(1); let _ = r;", "4:23\n"),
        ("f(1).map(|x| x + 1);", "4:6\n"),
        ("if true { f(1); } else { panic!(); }", "4:11\n"),
        ("{ f(1) };", "4:3\n"),
        ("match 1 { 1 => f(1), _ => f(2) }\nprintln!(1);", "4:1\n"),
        ("if true { f(1) } else { f(2) }\nprintln!(1);", "4:1\n"),
        ("for i in 0..<2 { f(i); }", "4:18\n"),
        ("each(|x| { f(x); });", "4:12\n"),
        ("let r = Vec::from([f(1)]); for x in r { x; }", "4:41\n"),
        ("std::fs::write(\"a\", \"b\");", "4:1\n"),
    ];
    for (statements, position) in positions {
        let expects = [RESULT, position, IGNORE, "due to 1 previous error"];
        check_statements(statements, &expects);
    }
    for (statements, name, position) in [
        ("f(1).ok();", "ok", "4:6\n"),
        ("f(1).err();", "err", "4:6\n"),
        ("let _ = f(1).is_ok();", "is_ok", "4:14\n"),
        ("let r = f(1); r.is_err();", "is_err", "4:17\n"),
        ("Result::ok(f(1));", "ok", "4:1\n"),
    ] {
        let message = format!(
            "the value of `{name}` is not used, so a failure of the `Result` would not be noticed"
        );
        let help = "call `.ignore()` instead to ignore the failure intentionally";
        check_statements(
            statements,
            &[&message, position, help, "due to 1 previous error"],
        );
    }
    // ジェネリックな関数の中でも、`Result`だと分かる場合は調べる
    check(
        "fn f<T>(x: T) { Ok::<T, string>(x); }\nfn main() { f(1); }",
        &[RESULT, "1:17\n", "due to 1 previous error"],
    );
}

/// `()`が必要な場所に`Result`を書いた場合は、`;`で捨てるようには案内しない
#[test]
fn results_instead_of_unit() {
    for (statements, position) in [
        ("each(|x| f(x));", "4:10\n"),
        ("if true { f(1) }", "4:1\n"),
        ("for i in 0..<2 { f(i) }", "4:18\n"),
        ("f(1)", "4:1\n"),
    ] {
        let expects = ["found `Result<i32, string>`", position, IGNORE];
        let stderr = check_statements(statements, &expects);
        assert!(!stderr.contains("add `;`"), "{stderr}");
    }
}

#[test]
fn iterators() {
    let source = |statement: &str| format!("fn main() {{\nlet v = [1, 2];\n{statement}\n}}");
    for (statement, position) in [
        ("v.iter().map(|x| x + 1);", "3:10\n"),
        ("v.iter();", "3:3\n"),
        ("v.into_iter().filter(|x| *x > 1).take(1);", "3:34\n"),
        ("println!(v[0]); 0..<5;", "3:17\n"),
        (
            "println!(v[0]); if true { 0..<=5 } else { 1..<=2 }; println!(1);",
            "3:17\n",
        ),
    ] {
        check(
            &source(statement),
            &[
                "the iterator is not used, so this statement does nothing",
                position,
                "use `for` to process the items",
                "due to 1 previous error",
            ],
        );
    }
}
