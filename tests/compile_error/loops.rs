use super::check;

#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) {
    check(&format!("fn main() {{ {stmts} }}"), expects);
}

#[test]
fn outside_of_loop() {
    check_main(
        "continue;",
        &["cannot `continue` outside of a loop", "test.ad:1:13\n"],
    );
    check_main(
        "match 1 { 1 => continue, _ => {} }",
        &["cannot `continue` outside of a loop"],
    );
    check_main(
        "loop { let f = || { break; }; }",
        &[
            "cannot `break` outside of a loop",
            "a closure cannot `break` a loop outside of it",
        ],
    );
    check_main(
        "loop { while { continue; true } {} }",
        &["cannot `continue` in the condition of a loop"],
    );
    check_main(
        "'a: while { break 'a; true } {}",
        &["cannot `break` in the condition of a loop"],
    );
}

#[test]
fn labels() {
    check_main(
        "loop { break 'a; }",
        &["cannot find the label `'a` in this scope", "test.ad:1:20\n"],
    );
    check_main(
        "'a: loop { 'b: loop { continue 'c; } }",
        &[
            "cannot find the label `'c`",
            "the labels of the enclosing loops: `'b`, `'a`",
        ],
    );
    check_main(
        "'a: loop {} loop { break 'a; }",
        &["cannot find the label `'a`"],
    );
    check_main(
        "'a: loop { let f = || { break 'a; }; }",
        &[
            "cannot find the label `'a`",
            "a closure cannot `break` a loop outside of it",
        ],
    );
    check_main(
        "'a: loop { break a; }",
        &[
            "expected a label, found `a`",
            "write the label with `'`: `break 'a`",
        ],
    );
    check_main("'a: { }", &["expected a loop after the label, found `{`"]);
    check_main(
        "'a loop {}",
        &[
            "unterminated character literal",
            "to label a loop, write `'a: loop { .. }`",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn values() {
    check_main(
        "loop { break 1; }",
        &[
            "`break` with a value is not supported yet",
            "test.ad:1:26\n",
        ],
    );
    check_main(
        "'a: loop { break 'a 1 + 2; }",
        &["`break` with a value is not supported yet"],
    );
    check_main("loop { continue 1; }", &["`continue` cannot have a value"]);
    check_main("loop { break }", &["expected `;`, found `}`"]);
}

#[test]
fn flow() {
    // `continue`した場合は、代入されないまま条件に戻る
    check_main(
        "let mut i = 0; let x: i32; while i < 3 { i += 1; if i == 1 { continue; } x = i; break; } println!(x);",
        &["error[E0027]", "`x`"],
    );
    check_main(
        "let x: i32; loop { x = 1; continue; }",
        &["error[E0028]", "`x`"],
    );
    check_main(
        "let x: i32; 'a: loop { loop { x = 1; continue 'a; } }",
        &["error[E0028]", "`x`"],
    );
    check_main(
        "let c = true; let x: i32; 'a: loop { loop { if c { break 'a; } break; } x = 1; break; } println!(x);",
        &["error[E0027]", "`x`"],
    );
    check(
        "struct A { x: i32 } fn take(a: A) {} fn main() { let a = A { x: 1 }; let mut i = 0; while i < 2 { i += 1; if i == 1 { take(\na); continue; } } }",
        &["use of moved value: `a`", "test.ad:2:1\n"],
    );
    check(
        "struct A { x: i32 } fn take(a: A) {} fn f(a: A, c: bool) { 'a: loop { loop { if c { take(a); break 'a; } } }\na.x; } fn main() {}",
        &["use of moved value: `a`", "test.ad:2:1\n"],
    );
}

#[test]
fn types() {
    // 外側のループを抜けるだけなので、内側の`loop`は値を返す場所にも書ける
    check(
        "fn f() -> i32 { 'a: loop { loop { break 'a; } } } fn main() {}",
        &["error[E0012]"],
    );
}

/// 何重ものループも、すぐに調べ終わる
#[test]
fn nested_loops() {
    let begin = (0..100).map(|i| format!("while n < {i} {{ let a{i} = n; n += a{i}; "));
    let source = format!(
        "fn main() {{ let mut n = 0; {} let x: i32; println!(x); {} }}",
        begin.collect::<String>(),
        "}".repeat(100),
    );
    check(&source, &["error[E0027]", "due to 1 previous error"]);
}
