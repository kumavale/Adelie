use super::check;

const TYPES: &str = "enum E { A, B, C } struct P { x: i32, y: i32 } struct V { v: Vec<i32>, n: i32 } fn p() -> P { P { x: 1, y: 2 } } fn v() -> V { V { v: Vec::new(), n: 1 } }";

/// `TYPES`の型を使う`stmts`が、`expects`のエラーになることを確認する
#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) -> String {
    check(&format!("fn main() {{ {stmts} }}\n{TYPES}"), expects)
}

#[test]
fn missing_values() {
    check_main(
        "match E::A { E::A => {} }",
        &[
            "non-exhaustive patterns: `E::B` and `E::C` are not covered",
            "test.ad:1:19\n",
            "help: add the arm `E::B => ..`",
        ],
    );
    check_main(
        "match E::A { E::A | E::C => {} }",
        &["non-exhaustive patterns: `E::B` is not covered"],
    );
    check_main(
        "match 1 { 1 => {} }",
        &["non-exhaustive patterns: `..=0` and `2..` are not covered"],
    );
    check_main(
        "match 1 { ..0 => {} 1.. => {} }",
        &["non-exhaustive patterns: `0` is not covered"],
    );
    check_main(
        "match 'a' { ..='a' => {} 'c'.. => {} }",
        &["non-exhaustive patterns: `'b'` is not covered"],
    );
    check_main(
        "match \"a\" { \"a\" => {} }",
        &[
            "non-exhaustive patterns: `_` is not covered",
            "help: add `_ => ..` for all the other values",
        ],
    );
    check_main(
        "match 1.5 { ..=0.0 => {} 0.0.. => {} }",
        &["non-exhaustive patterns: `_` is not covered"],
    );
    check_main(
        "match true { true => {} }",
        &["non-exhaustive patterns: `false` is not covered"],
    );
    check_main(
        "match p() { P { x: 0.., y: _ } => {} P { y: 5, .. } => {} }",
        &[
            "non-exhaustive patterns: `P { x: ..=-1, y: ..=4 }` and `P { x: ..=-1, y: 6.. }` are not covered",
        ],
    );
    check_main(
        "match 1 { }",
        &["there are no arms for the values of type `{integer}`"],
    );
    check_main(
        "match 1 { n if n > 0 => {} n if n <= 0 => {} }",
        &[
            "non-exhaustive patterns: `_` is not covered",
            "help: the arms with `if` do not cover any values",
        ],
    );
    // .NETの`enum`は、宣言していない値になることもある
    check_main(
        "match System::DateTimeKind::Utc { System::DateTimeKind::Utc | System::DateTimeKind::Local | System::DateTimeKind::Unspecified => {} }",
        &["non-exhaustive patterns: `_` is not covered"],
    );
    let shown = "enum F { A, B, C, D, E, F } fn main() { match F::A { F::A => {} } }";
    check(
        shown,
        &["non-exhaustive patterns: `F::B`, `F::C`, `F::D` and 2 more are not covered"],
    );
}

#[test]
fn unreachable() {
    check_main(
        "match E::A { E::A => {} E::B | E::C => {} _ => {} }",
        &["unreachable pattern", "test.ad:1:55\n"],
    );
    check_main(
        "match E::A { x => {} E::B => {} }",
        &[
            "unreachable pattern",
            "help: `x` in the arm above is a variable, which matches all values",
        ],
    );
    check_main(
        "match 1 { 1..=5 => {} 3 | 7 => {} _ => {} }",
        &["unreachable pattern", "test.ad:1:35\n"],
    );
    check_main(
        "match 1 { 1 | 1 => {} _ => {} }",
        &["unreachable pattern", "test.ad:1:27\n"],
    );
    check_main(
        "match 1.0 { 0.0 => {} -0.0 => {} _ => {} }",
        &["unreachable pattern", "test.ad:1:35\n"],
    );
    check_main(
        "match \"a\" { \"a\" => {} \"a\" => {} _ => {} }",
        &["unreachable pattern", "test.ad:1:35\n"],
    );
    check_main(
        "match 5 { 9..=1 => {} _ => {} }",
        &["this range contains no values", "test.ad:1:23\n"],
    );
    check_main(
        "match 5 { 5..5 => {} _ => {} }",
        &["this range contains no values"],
    );
}

#[test]
fn names() {
    check_main(
        "match E::A { A => {} _ => {} }",
        &[
            "cannot find the enum value or the struct `A`",
            "help: write the name of the enum: `E::A`",
        ],
    );
    check_main(
        "match 1 { Other => {} }",
        &[
            "cannot find the enum value or the struct `Other`",
            "help: in a pattern, the name of a variable must start with a lowercase letter",
        ],
    );
    check(
        "enum E { a, b } fn main() { match E::a { a => {} } }",
        &[
            "the variable `a` has the same name as a value of the enum `E`",
            "help: to match the value, write `E::a`",
        ],
    );
    check_main(
        "match p() { main() => {} }",
        &["expected an enum value or a struct, found function `main`"],
    );
    check_main(
        "match E::A { E::A(x) => {} }",
        &[
            "the enum value `A` has no fields",
            "help: remove the fields: `E::A`",
        ],
    );
    check_main(
        "match p() { P => {} }",
        &[
            "the pattern of the struct `P` must have its fields",
            "help: write the patterns of the fields: `P { x, .. }`",
        ],
    );
    check_main(
        "match p() { P(x, y) => {} }",
        &["the pattern of the struct `P` must have its fields"],
    );
    check_main(
        "match p() { P::<i32> { .. } => {} }",
        &["`P` takes no generic arguments"],
    );
    check_main(
        "match 1 { x => {} } println!(x);",
        &["error[E0007]", "test.ad:1:42\n"],
    );
    check(
        "mod m { pub struct S { x: i32 } pub fn s() -> S { S { x: 1 } } } fn main() { match m::s() { m::S { x } => {} } }",
        &["field `x`", "private"],
    );
}

#[test]
fn fields() {
    check_main(
        "match p() { P { x } => {} }",
        &[
            "this pattern does not have the field `y` of `P`",
            "test.ad:1:25\n",
            "help: write `y: _` for a field that is not used, or `..` for the rest of the fields",
        ],
    );
    check_main(
        "match p() { P {} => {} }",
        &["this pattern does not have the fields `x` and `y` of `P`"],
    );
    check_main(
        "match p() { P { x, y, z } => {} }",
        &[
            "error[E0015]: no field `z` on type `P`",
            "test.ad:1:35\n",
            "help: `P` has `x` and `y`",
        ],
    );
    check_main(
        "match p() { P { z: 1, .. } => {} }",
        &["error[E0015]", "test.ad:1:29\n"],
    );
    check_main(
        "match p() { P { x: 1, x: 2, .. } => {} }",
        &["the field `x` is written more than once", "test.ad:1:35\n"],
    );
    for (fields, column) in [("..,", 29), ("x, .., y", 32)] {
        check_main(
            &format!("match p() {{ P {{ {fields} }} => {{}} _ => {{}} }}"),
            &[
                "`..` must be at the end of the fields",
                &format!("test.ad:1:{column}\n"),
                "due to 1 previous error",
            ],
        );
    }
    // 名前を書かないと、どのフィールドかが決まらない。後ろの分岐は、読み飛ばす
    for pattern in [
        "1, y",
        "..5, y",
        "y: 1, _",
        "x: P { 1, 2 }, y",
        "&x, y",
        "mut x: 1, y",
    ] {
        check_main(
            &format!("match p() {{ P {{ {pattern} }} => {{}} _ => {{}} }} let a = 1;"),
            &[
                "expected the name of a field",
                "help: write the name of the field before the pattern: `name: pattern`, or `..` for the rest of the fields",
                "due to 1 previous error",
            ],
        );
    }
    check_main(
        "match m::s() { m::S { a, .. } => {} } } mod m { pub struct S { a: i32 } pub fn s() -> S { S { a: 1 } }",
        &["error[E0031]", "field `a` of struct `S` is private"],
    );
    check_main(
        "match m::s() { m::S { b } => {} } } mod m { pub struct S { a: i32, pub b: i32 } pub fn s() -> S { S { a: 1, b: 2 } }",
        &[
            "`S` has private fields that cannot be used here",
            "help: write `..` at the end of the fields",
        ],
    );
}

#[test]
fn variables() {
    check_main(
        "match p() { P { x: a, y: a } => {} }",
        &[
            "the variable `a` is declared more than once in the same pattern",
            "test.ad:1:38\n",
        ],
    );
    check_main(
        "match p() { P { x: 1, y: a } | P { x: b, .. } => {} _ => {} }",
        &["the variable `a` is not declared in all the patterns separated by `|`"],
    );
    check_main(
        "match p() { P { x: 1, y: a } | P { x: mut a, .. } => {} }",
        &["`mut` must be written for `a` in all the patterns"],
    );
    check_main(
        "match v() { V { v: a, n: 1 } | V { n: a, .. } => {} }",
        &[
            "error[E0012]",
            "help: a variable must have the same type in all the patterns separated by `|`",
        ],
    );
    check_main(
        "match &p() { P { mut x, .. } => {} }",
        &[
            "`mut` cannot be used here",
            "help: copy the value into another variable in the arm: `let mut x = *x;`",
        ],
    );
    check_main("match 1 { x => { x = 2; } }", &["error[E0028]"]);
    check_main(
        "match 1 { mut _ => {} }",
        &["`mut` must be followed by the name of a variable"],
    );
    check_main(
        "match &p() { P { x, .. } => { let f = || *x; } }",
        &["cannot capture a reference `x` in a closure"],
    );
    check_main(
        "match Vec::new() { x => {} }",
        &["type annotations needed for `x`"],
    );
}

#[test]
fn types() {
    check_main(
        "match 1 { \"a\" => {} _ => {} }",
        &["error[E0012]", "test.ad:1:23\n"],
    );
    check_main(
        "match 1 { 1..='a' => {} _ => {} }",
        &["error[E0012]", "test.ad:1:27\n"],
    );
    check_main(
        "match p() { E::A => {} _ => {} }",
        &["error[E0012]", "test.ad:1:25\n"],
    );
    check_main(
        "match Box::new(p()) { P { .. } => {} }",
        &[
            "error[E0012]",
            "help: match on the value in the `Box`: `match &*x { .. }`",
        ],
    );
    check_main(
        "let a = match 1 { 1 => \"a\", _ => 2 };",
        &["error[E0012]", "test.ad:1:46\n"],
    );
    check_main("let a: string = match 1 { _ => 2 };", &["error[E0012]"]);
    check_main(
        "match 1 { x if x => {} _ => {} }",
        &["error[E0012]", "test.ad:1:28\n"],
    );
    check(
        "fn main() { println!(f()); } fn f() -> i32 { match 1 { 1 => 2, _ => {} } }",
        &["error[E0012]"],
    );
}

#[test]
fn syntax() {
    check_main(
        "match 1 { 1 = 2, _ => 3 }",
        &["expected `=>`", "test.ad:1:25\n"],
    );
    check_main(
        "match 1 { 1 => 2; _ => 3 }",
        &[
            "expected `,`, or `}`, found `;`",
            "help: write a statement in a block",
        ],
    );
    check_main(
        "match 1 { 1 || 2 => 2, _ => 3 }",
        &[
            "unexpected `||` in a pattern",
            "help: use a single `|` to separate patterns",
        ],
    );
    check_main(
        "match &1 { &x => 2 }",
        &["a reference cannot be written in a pattern"],
    );
    check_main("match 1 { + => 2 }", &["expected a pattern, found `+`"]);
    check_main(
        "match 1 { 1..= => 2 }",
        &["the end of the range is missing"],
    );
    check_main("match 1 { .. => 2 }", &["the end of the range is missing"]);
    check_main(
        "match \"a\" { \"a\"..\"b\" => 2 }",
        &["only numbers and characters can be used in a range"],
    );
    check_main(
        "match 1 { -'a' => 2 }",
        &["`-` must be followed by a number in a pattern"],
    );
    check_main(
        "match 1 { 1 => break, _ => {} }",
        &["cannot `break` outside of a loop"],
    );
    check_main("let match = 1;", &["error[E0003]"]);
}

#[test]
fn moves() {
    check_main(
        "let a = v(); match a { V { v, n: _ } => {} } println!(a.v.len());",
        &["use of moved value: `a.v`", "test.ad:1:67\n"],
    );
    check_main(
        "let a = v(); match a { b => {} } println!(a.n);",
        &["use of moved value: `a`"],
    );
    check_main(
        "let a = v(); loop { match a { V { v, .. } => {} } }",
        &["use of moved value: `a.v`"],
    );
    check_main(
        "let mut a = Vec::new(); a.push(v()); match a[0] { V { v, .. } => {} }",
        &[
            "cannot move a value of type `Vec<i32>` out of `Vec`",
            "help: to use it without moving, match on a reference",
        ],
    );
    check(
        "struct V { v: Vec<i32> } fn f(a: &V) { match *a { V { v } => {} } } fn main() { }",
        &["cannot move a value of type `Vec<i32>` out of a reference"],
    );
    check_main(
        "let a = v(); let f = || match a { V { v, .. } => 1 };",
        &[
            "cannot move `a.v` out of a closure",
            "help: the closure may be called more than once",
        ],
    );
    check_main(
        "match v() { V { v, .. } if gone(v) => {} _ => {} } } fn gone(v: Vec<i32>) -> bool { true",
        &["cannot move `v` in the condition of an arm"],
    );
    check_main(
        "let a = v().v; match 1 { x if gone(a) => {} _ => println!(a.len()) } } fn gone(v: Vec<i32>) -> bool { true",
        &["use of moved value: `a`"],
    );
    check(
        "struct P { x: i32 } fn f() -> &i32 { let p = P { x: 1 }; match &p { P { x } => x } } fn main() { }",
        &["cannot return a reference to the local variable `p`"],
    );
    check_main(
        "let a: i32; match 1 { 1 => a = 1, _ => {} } println!(a);",
        &["error[E0027]"],
    );
}
