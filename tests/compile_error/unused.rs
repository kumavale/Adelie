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
