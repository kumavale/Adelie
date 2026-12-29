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
    let only_loop = "only `loop` can return a value with `break`";
    check_main(
        "while true { break \n1; }",
        &[
            only_loop,
            "help: `while` and `for` may also end without `break`: assign the value to a variable, or use `loop`",
            "test.ad:2:1\n",
        ],
    );
    check_main("for i in 0..<3 { break \ni; }", &[only_loop, "2:1\n"]);
    check_main(
        "'a: for _ in 0..<3 { loop { break 'a \n1 + 2; } }",
        &[only_loop, "test.ad:2:1\n"],
    );
    check_main(
        "loop { continue \n1; }",
        &["`continue` cannot have a value", "test.ad:2:1\n"],
    );
    check_main("break 1;", &["cannot `break` outside of a loop", "1:13\n"]);
    // ラベルと同じ名前の変数がある場合は、値になる
    check_main(
        "'a: loop { let a = 1; let x: string = loop { break a; }; x; }",
        &["error[E0012]: expected `string`, found `{integer}`"],
    );
}

/// `break`の値の型と、移動
#[test]
fn value_types() {
    let missing =
        "this `break` must return a value, because another `break` of the same loop returns one";
    check_main(
        "loop { if true { break 1; } \nbreak; }",
        &[
            missing,
            "help: write the value after `break`",
            "test.ad:2:1\n",
        ],
    );
    check_main(
        "'a: loop { loop { \nbreak 'a; } break 1; }",
        &[missing, "test.ad:2:1\n"],
    );
    check_main(
        "let x = loop { if true { break 1; } break \n\"a\"; }; x;",
        &[
            "error[E0012]: expected `{integer}`, found `string`",
            "test.ad:2:1\n",
        ],
    );
    check_main(
        "let x: i32 = loop { break; }; x;",
        &["error[E0012]: expected `i32`, found `()`"],
    );
    check_main(
        "let s = Vec::from([1]); let t = loop { if true { break s; } }; t.len(); \ns.len();",
        &["use of moved value: `s`", "test.ad:2:1\n"],
    );
    check_main(
        "let r = loop { let v = Vec::from([1]); break \n&v; }; r.len();",
        &["`v` does not live long enough", "test.ad:2:1\n"],
    );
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
