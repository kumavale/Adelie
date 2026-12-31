use super::check;

#[test]
fn delimiters() {
    check(
        "fn main() {\n    println!(1;\n}\n",
        &[
            "expected `)`, found `}`",
            "test.ad:3:1\n",
            "unclosed delimiter",
            "test.ad:2:13\n",
        ],
    );
    check(
        "fn main() {}\n}\n",
        &["unexpected closing delimiter: `}`", "test.ad:2:1\n"],
    );
    check(
        "fn main() { foo(1,",
        &["unclosed delimiter", "test.ad:1:16\n"],
    );
}

#[test]
fn invalid_left_side() {
    let message = "invalid left-hand side of assignment";
    check("fn main() { 1 += 2; }", &[message, "test.ad:1:13\n"]);
    // 左辺を複製すると、入れ子の深さに対して指数的に時間がかかる
    let nested = format!(
        "fn main() {{ let mut a = 1; {}a{}; }}",
        "(".repeat(100),
        " += 1)".repeat(100)
    );
    check(&nested, &[message]);
}

/// 代入先を分ける時に、代入できない式も読む
#[test]
fn invalid_targets() {
    for (target, column) in [("[0; 3]", 28), ("(a, 2)", 32), ("[a, a + 1]", 32)] {
        check(
            &format!("fn main() {{ let mut a = 1; {target} = (1, 2); }}"),
            &[
                "error[E0317]: invalid left-hand side of assignment",
                &format!("test.ad:1:{column}\n"),
                "due to 1 previous error",
            ],
        );
    }
}

/// 条件には、代入と範囲とクロージャは書けない
#[test]
fn conditions() {
    for keyword in ["if", "while"] {
        for (rest, found) in [
            ("x = 2", "`=`\n"),
            ("x += 2", "`+=`\n"),
            ("x >>= 2", "`>>=`\n"),
            ("x..<2", "`..<`\n"),
            ("true && x = 2", "`=`\n"),
        ] {
            let source = format!("fn main() {{ let mut x = 1; {keyword} {rest} {{ }} }}");
            check(
                &source,
                &[
                    &format!("error[E0101]: expected `{{`, found {found}"),
                    "due to 1 previous error",
                ],
            );
        }
    }
    check(
        "fn main() { if || true { } }",
        &["error[E0101]: expected an expression, found `||`"],
    );
}

#[test]
fn deep_nesting() {
    let nest = |before: &str, center: &str, after: &str| {
        [&before.repeat(5000), center, &after.repeat(5000)].concat()
    };
    for expr in [
        nest("(", "1", ")"),
        nest("-", "1", ""),
        nest("|| ", "1", ""),
        nest("f(", "1", ")"),
        nest("println!(", "1", ")"),
        nest("a = ", "1", ""),
        nest("", "1", " + 1"),
        nest("", "true", " || true"),
        nest("true && ", "true", ""),
        nest("", "1", " as i32"),
        nest("", "1", ".clone()"),
        nest("", "1", "[0]"),
        nest("", "1", "?"),
        nest("{", "", "}"),
        nest("if true {", "", "}"),
        nest("", "if true {}", " else if true {}"),
        nest("match 1 { _ => ", "1", "}"),
        nest("loop {", "", "}"),
        format!("match 1 {{ {} => 1 }}", nest("Some(", "1", ")")),
        format!("1 as {}", nest("Vec<", "i32", ">")),
        format!("1 as {}", nest("fn() -> ", "i32", "")),
    ] {
        check(
            &format!("fn main() {{ let mut a = 1; let b = {expr}; }}"),
            &["the code is nested too deeply", "the limit is 500 levels"],
        );
    }
    let main = "fn main() {}\n";
    for item in [
        nest("mod a {", "", "}"),
        format!(
            "#[link(name=\"a.dll\")] extern {{ {} }}",
            nest("class A {", "", "}")
        ),
        format!("use {};", nest("a::{", "b", "}")),
    ] {
        check(
            &format!("{main}{item}"),
            &["the code is nested too deeply", "test.ad:2:"],
        );
    }
}

/// 引数などが多すぎるプログラムは、.NETで実行できない
#[test]
fn too_many_params() {
    let list = |count: usize, item: &dyn Fn(usize) -> String| {
        (0..count).map(item).collect::<Vec<_>>().join(", ")
    };
    let params = |count| list(count, &|i| format!("a{i}: i32"));
    check(
        &format!("fn main() {{}}\nfn f({}) {{}}", params(1001)),
        &[
            "a function can have at most 1000 parameters, but this has 1001",
            "test.ad:2:5\n",
            "due to 1 previous error",
        ],
    );
    check(
        &format!("fn main() {{}}\nenum E {{ A, B {{ {} }} }}", params(1001)),
        &[
            "a variant can have at most 1000 fields, but this has 1001",
            "test.ad:2:15\n",
            "due to 1 previous error",
        ],
    );
    // 呼び出しを入れ子にすると、1つの関数では受け取れる数でも、同時に必要な値が多くなる
    let args = list(999, &|_| "1".to_string());
    let calls = format!("{}1{}", format!("f({args}, ").repeat(70), ")".repeat(70));
    check(
        &format!(
            "fn f({}) -> i32 {{ a0 }}\nfn main() {{ f({args}, 1); }}\nfn g() -> i32 {{ {calls} }}",
            params(1000)
        ),
        &[
            "this function needs too many values at the same time",
            "test.ad:3:",
            "help:",
            "due to 1 previous error",
        ],
    );
}

/// ブロックで終わる式の後ろに、`.`などが続く文
#[test]
fn leading_block() {
    check(
        "fn main() { {1}.f(); }",
        &[
            "no method named `f` found for type `{integer}`",
            "test.ad:1:17\n",
        ],
    );
    check(
        "fn main() { { let a = 1; a } + 1; }",
        &["test.ad:1:30\n", "due to 1 previous error"],
    );
    // `match`の分岐の`,`を省略できるのは、ブロックで終わる場合だけ
    check(
        "fn main() { match 1 { 1 => { \"a\" }.len() _ => 1 }; }",
        &["error[E0101]", "test.ad:1:42\n"],
    );
}

#[test]
fn long_line() {
    let source = format!("fn main() {{{}let a: i32 = 'x'; }}", " ".repeat(100000));
    check(&source, &["error[E0301]", "test.ad:1:100016\n"]);
}

#[test]
fn long_name() {
    let name = "a".repeat(256);
    check(
        &format!("fn main() {{}}\nfn {name}() {{}}"),
        &["a name can have at most 255 characters", "test.ad:2:4\n"],
    );
}

#[test]
fn end_of_file() {
    check("fn main()", &["expected `{`, found end of file"]);
    check(
        "fn main() {} struct A",
        &["expected `{`, found end of file"],
    );
    check("fn main() {} enum A", &["expected `{`, found end of file"]);
    check("fn main() {} mod a", &["expected `{`, found end of file"]);
    check(
        "fn main() {} fn",
        &["expected an identifier, found end of file"],
    );
}

#[test]
fn missing_semicolon() {
    for statements in [
        "f()\nf();",
        "let a = 1\nf();",
        "a = 1\nf();",
        "println!(1)\nf();",
        "a + 1\nlet b = 2;",
    ] {
        let message = match statements.split('\n').nth(1).unwrap() {
            "f();" => "expected `;`, found `f`",
            "let b = 2;" => "expected `;`, found `let`",
            _ => unreachable!(),
        };
        check(
            &format!("fn f() {{}}\nfn main() {{ let mut a = 0; {statements} }}"),
            &[message, "test.ad:3:1\n", "due to 1 previous error"],
        );
    }
}

/// `_`は、名前としては使えない
#[test]
fn underscore() {
    for item in [
        "struct _ {}",
        "enum _ {}",
        "trait _ {}",
        "mod _ {}",
        "fn _() {}",
        "const _: i32 = 1;",
        "type _ = i32;",
        "fn f<_>() {}",
        "struct A { _: i32 }",
        "enum A { _ }",
        "use std::_;",
    ] {
        let source = format!("fn main() {{}} {item}");
        let at = format!("test.ad:1:{}\n", source.find('_').unwrap() + 1);
        check(
            &source,
            &["error[E0101]", "found `_`", &at, "due to 1 previous error"],
        );
    }
    for statement in [
        "let x = _;",
        "f(_);",
        "_(1);",
        "f(_ + 1);",
        "println!(\"{_}\");",
    ] {
        check(
            &format!("fn f(n: i32) {{}} fn main() {{ {statement} }}"),
            &[
                "expected an expression, found `_`",
                "help: `_` can be used only in a pattern or a type",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "fn main() { _ = 1; }",
        &[
            "expected an expression, found `_`",
            "help: to ignore a value, write `let _ = ..`",
            "test.ad:1:13\n",
        ],
    );
    let message = "`mut` must be followed by the name of a variable";
    for source in [
        "fn main() { let mut _ = 1; }",
        "fn main() { let (mut _, a) = (1, 2); println!(a); }",
        "fn main() { f(1); } fn f(mut _: i32) {}",
        "fn main() { let f = |mut _: i32| 1; println!(f(1)); }",
    ] {
        check(
            source,
            &["error[E0503]", message, "due to 1 previous error"],
        );
    }
}
