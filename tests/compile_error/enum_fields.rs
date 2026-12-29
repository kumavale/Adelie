use super::check;

/// 型`E`を使う`stmts`が、`expects`のエラーになることを確認する
#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) -> String {
    check(
        &format!(
            "fn main() {{ {stmts} }}\nenum E {{ A, B(i32), C {{ x: i32, y: string }}, V(Vec<i32>) }} enum O<T> {{ N, S(T) }}"
        ),
        expects,
    )
}

#[test]
fn declaration() {
    let check = |code: &str, expects: &[&str]| check(&format!("{code} fn main() {{}}"), expects);
    check(
        "enum E { A(i32), B, A }",
        &["error[E0005]", "`A`", "test.ad:1:21\n"],
    );
    check("enum E { A { x: i32, x: i32 } }", &["error[E0005]", "`x`"]);
    check(
        "enum E { A(i32) } impl E { fn A() {} }",
        &["error[E0005]", "`A`"],
    );
    check(
        "enum E { A, B(i32) = 2 }",
        &[
            "a number cannot be specified for the values of an enum with fields",
            "test.ad:1:20\n",
        ],
    );
    check(
        "enum E { A(&i32) }",
        &["cannot store a reference in the field `0`"],
    );
    check(
        "enum E { A, B(E) }",
        &[
            "the enum `E` contains itself, so its size is infinite",
            "help: put the value in `Box` or `Vec`",
        ],
    );
    check(
        "enum E { A, B(S) } struct S { e: E }",
        &["contains itself, so its size is infinite"],
    );
    check("enum E { A(Nothing) }", &["`Nothing`"]);
    check(
        "extern { mod N { enum E { A(i32) } } }",
        &["the values of a .NET enum cannot have fields"],
    );
}

#[test]
fn construction() {
    check_main(
        "E::C(1, \"a\");",
        &[
            "the fields of the enum value `C` must be written in `{ }`",
            "help: write `E::C { .. }`",
        ],
    );
    check_main(
        "let c = E::C;",
        &["the fields of the enum value `C` must be written in `{ }`"],
    );
    check_main(
        "E::B { x: 1 };",
        &[
            "the fields of the enum value `B` must be written in `( )`",
            "help: write `E::B(..)`",
        ],
    );
    check_main(
        "E::A();",
        &[
            "the enum value `A` has no fields",
            "help: remove the fields: `E::A`",
        ],
    );
    check_main(
        "E::B(1, 2);",
        &["this value has 2 fields, but `B` has 1 field"],
    );
    check_main(
        "E::C { x: 1 };",
        &["error[E0017]: missing field `y` in initializer of `E::C`"],
    );
    check_main(
        "E::C { y: \"a\", z: 1 };",
        &["error[E0015]: no field `z` on type `E::C`"],
    );
    check_main(
        "E::C { y: \"a\", x: 1, y: \"b\" };",
        &["the field `y` is written more than once", "test.ad:1:34\n"],
    );
    // 書いた順番が違っても、それぞれのフィールドの型と比べる
    check_main("E::C { y: 1, x: 1 };", &["error[E0012]", "test.ad:1:23\n"]);
    check_main("E::B(\"a\");", &["error[E0012]", "test.ad:1:18\n"]);
    check_main("E::C { x: 1, y: 2 };", &["error[E0012]", "test.ad:1:29\n"]);
    check_main(
        "E { x: 1 };",
        &[
            "expected a struct, found enum `E`",
            "help: write one of its values, such as `E::A`",
        ],
    );
    check_main("E::D { x: 1 };", &["`D`"]);
    check_main("E::D(1);", &["error[E0013]", "`D`"]);
    check_main("let n = O::N;", &["type annotations needed"]);
    check_main(
        "let n = O::<i32, i32>::N;",
        &["`O` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check_main("let r = 1; let n = O::S(&r);", &["reference"]);
    check(
        "mod m { enum E { A(i32) } } fn main() { m::E::A(1); }",
        &["error[E0031]", "enum `E` is private"],
    );
}

#[test]
fn use_of_value() {
    check_main(
        "let x = E::A; x.y;",
        &[
            "error[E0015]",
            "help: use `match` to get the fields of the value of an enum",
        ],
    );
    check_main(
        "let x = E::A as i32;",
        &[
            "error[E0020]",
            "help: only an enum whose values have no fields can be converted into a number",
        ],
    );
    check_main("E::A == E::A;", &["`E`"]);
    check_main("println!(E::A);", &["cannot print a value of type `E`"]);
}

#[test]
fn pattern() {
    check_main(
        "match E::A { E::A(x) => {} _ => {} }",
        &[
            "the enum value `A` has no fields",
            "help: remove the fields: `E::A`",
        ],
    );
    check_main(
        "match E::A { E::B => {} _ => {} }",
        &["the fields of the enum value `B` must be written in `( )`"],
    );
    check_main(
        "match E::A { E::B(x, y) => {} _ => {} }",
        &["this pattern has 2 fields, but `B` has 1 field"],
    );
    check_main(
        "match E::A { E::C { x } => {} _ => {} }",
        &[
            "this pattern does not have the field `y` of `E::C`",
            "help: write `y: _` for a field that is not used, or `..` for the rest of the fields",
        ],
    );
    check_main(
        "match E::A { E::B(\"a\") => {} _ => {} }",
        &["error[E0012]", "test.ad:1:31\n"],
    );
    check_main(
        "match E::A { B(x) => {} _ => {} }",
        &[
            "cannot find the enum value, the struct or the constant `B` in this scope",
            "help: write the name of the enum: `E::B`",
        ],
    );
    check_main(
        "match E::A { O::N => {} _ => {} }",
        &["error[E0012]", "test.ad:1:26\n"],
    );
    check(
        "enum E { a, B(i32) } fn main() { match E::a { a => {} } }",
        &[
            "the variable `a` has the same name as a value of the enum `E`",
            "help: to match the value, write `E::a`",
        ],
    );
}

#[test]
fn missing_values() {
    check_main(
        "match E::A { E::B(_) => {} }",
        &[
            "non-exhaustive patterns: `E::A`, `E::C { .. }` and `E::V(_)` are not covered",
            "help: add the arm `E::A => ..`",
        ],
    );
    // 調べる値の数には、上限がある
    let many = "enum T { A, B, C, D, E, F, G, H, I, J } struct S { a: T, b: T, c: T, d: T, e: T }";
    let missing = check(
        &format!(
            "fn f(s: &S) {{ match s {{ S {{ a: T::A, b: T::B, c: T::C, d: T::D, e: T::E }} => {{}} S {{ a: T::B, b: _, c: T::C, d: _, e: T::D }} => {{}} S {{ a: _, b: T::B, c: _, d: T::B, e: _ }} => {{}} }} }} fn main() {{}} {many}"
        ),
        &["`S { a: T::A, b: T::A, .. }`"],
    );
    assert!(missing.contains(" more are not covered"));
    check_main(
        "match O::S(true) { O::N => {} O::S(true) => {} }",
        &["non-exhaustive patterns: `O::S(false)` is not covered"],
    );
    check_main(
        "match O::S(O::S(1)) { O::S(O::S(0..)) => {} }",
        &["non-exhaustive patterns: `O::N`, `O::S(O::N)` and `O::S(O::S(..<=-1))` are not covered"],
    );
    check_main(
        "match O::S(1) { O::S(_) => {} O::N => {} O::S(3) => {} }",
        &["unreachable pattern"],
    );
}

#[test]
fn moves() {
    check_main(
        "let e = E::V(Vec::new()); match e { E::V(v) => {} _ => {} } match e { _ => {} } match e { E::A => {} _ => {} }",
        &["use of moved value: `e`"],
    );
    check_main(
        "let e = E::V(Vec::new()); let r = &e; match *r { E::V(v) => {} _ => {} }",
        &[
            "cannot move a value of type `Vec<i32>` out of a reference",
            "help: to use it without moving, match on a reference",
        ],
    );
    check_main(
        "let v = Vec::new(); let e = E::V(v); v.len();",
        &["use of moved value: `v`"],
    );
    check_main(
        "let mut v = Vec::new(); v.push(E::A); match v[0] { E::V(v) => {} _ => {} }",
        &["cannot move a value of type `Vec<i32>` out of `Vec`"],
    );
    check_main(
        "match E::V(Vec::new()) { E::V(v) => v.push(1), _ => {} }",
        &["error[E0030]", "`v` is not declared as mutable"],
    );
}

#[test]
fn derive() {
    let check = |code: &str, expects: &[&str]| check(&format!("{code} fn main() {{}}"), expects);
    check(
        "#[derive(Copy, Clone)] enum E { A, B(Vec<i32>) }",
        &[
            "cannot derive `Copy` for `E`, because the type `Vec<i32>` of the field `B.0` does not implement it",
        ],
    );
    check(
        "#[derive(Default)] enum E { A, #[default] B(i32) }",
        &[
            "`#[default]` can be used only for a value without fields",
            "help: implement the trait: `impl Default for E { .. }`",
        ],
    );
    check(
        "#[derive(Default)] enum E { A, B(i32) }",
        &["no default value is specified for the enum `E`"],
    );
}
