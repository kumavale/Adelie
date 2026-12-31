use super::check;

/// `main`の外に`items`があるプログラム
#[track_caller]
fn check_items(items: &str, expects: &[&str]) {
    check(&format!("{items} fn main() {{}}"), expects);
}

/// 使う側の誤り
#[track_caller]
fn check_main(body: &str, expects: &[&str]) {
    let items = "const N: i32 = 1; const T: [i32; 2] = [1, 2]; const P: S = S { x: 1, t: [1] }; struct S { x: i32, t: [i32; 1] }";
    check(&format!("{items}\nfn main() {{ {body} }}"), expects);
}

#[test]
fn declaration() {
    check_items(
        "const max: i32 = 1;",
        &[
            "the name of the constant `max` must be in uppercase",
            "test.ad:1:7\n",
            "help: rename it to `MAX`",
        ],
    );
    check_items("const maxSize: i32 = 1;", &["rename it to `MAX_SIZE`"]);
    check_items("const _: i32 = 1;", &["must be in uppercase"]);
    check_items(
        "const A = 1;",
        &["the type of the constant is missing", "test.ad:1:9\n"],
    );
    check_items(
        "const A: i32;",
        &["expected `=`, found `;`", "due to 1 previous error"],
    );
    check_items(
        "const A: i32 = 1",
        &["expected `;`, found `fn`", "due to 1 previous error"],
    );
    check_items(
        "const A: i32 = 1 + ;",
        &[
            "expected an expression, found `;`",
            "due to 1 previous error",
        ],
    );
    check_items(
        "const A: i32 = \"a\";",
        &[
            "error[E0301]: expected `i32`, found `string`",
            "test.ad:1:16\n",
        ],
    );
    check_items("const A: i32 = ();", &["expected `i32`, found `()`"]);
    check_items("const A: () = ();", &["a constant must have a value"]);
    check_items("const A: i32 = B;", &["cannot find value `B`"]);
    check_items("const A: B = 1;", &["error[E0201]", "`B`"]);
    check_items(
        "const A: i32 = 1; const A: i32 = 2;",
        &["error[E0204]", "`A`"],
    );
    check_items("const A: i32 = 1; fn A() {}", &["error[E0204]", "`A`"]);
    check_items(
        "const fn f() {}",
        &["`const fn` is not supported", "help: remove `const`"],
    );
    check_items(
        "static A: i32 = 1;",
        &["error[E0101]", "help: use `const` for a constant"],
    );
    check_items(
        "trait T { const A: i32 = 1; }",
        &["constants are not supported in traits yet"],
    );
    check_items(
        "struct G<T> { x: T } impl<T> G<T> { const A: i32 = 1; }",
        &["constants are not supported in the `impl` of a type with generic parameters yet"],
    );
    check_items(
        "#[link(name = \"a\")] extern { const A: i32 = 1; }",
        &["a constant cannot be declared in an extern block"],
    );
    check(
        "fn main() { pub const A: i32 = 1; }",
        &["`pub` cannot be used in a function"],
    );
    check(
        "mod m { const A: i32 = 1; } fn main() { println!(\"{}\", m::A); }",
        &["error[E0205]: constant `A` is private"],
    );
}

/// 定数の値に書けない式
#[test]
fn value() {
    let help = "help: a constant can be made only of literals";
    for (value, message) in [
        ("f()", "cannot call a function in a constant"),
        ("\"a\".len()", "cannot call a function in a constant"),
        (
            "Vec::<i32>::new().len()",
            "cannot call a function in a constant",
        ),
        (
            "format!(\"\").len()",
            "cannot call a function in a constant",
        ),
        ("*&1", "cannot use a reference in a constant"),
        ("B[0]", "cannot use a part of another value in a constant"),
        (
            "if true { 1 } else { 2 }",
            "cannot use this expression in a constant",
        ),
        (
            "match 1 { _ => 2 }",
            "cannot use this expression in a constant",
        ),
        (
            "{ let a = 1; a }",
            "cannot use this expression in a constant",
        ),
        (
            "loop { break 1; }",
            "cannot use this expression in a constant",
        ),
    ] {
        check_items(
            &format!("const A: i32 = {value}; const B: [i32; 1] = [1]; fn f() -> i32 {{ 1 }}"),
            &[message, help],
        );
    }
    check_items(
        "const A: Vec<i32> = Vec::new();",
        &["cannot call a function in a constant"],
    );
    check_items(
        "const A: fn() = main;",
        &["cannot use a function in a constant"],
    );
    check_items(
        "const A: fn(i32) -> i32 = |x| x;",
        &["cannot use a closure in a constant"],
    );
    check_items(
        "const A: string = System::Environment::NewLine;",
        &["test.ad:1:19\n"],
    );
    check_items(
        "struct D {} impl Drop for D { fn drop(&mut self) {} } const A: D = D {};",
        &["a value of type `D` cannot be a constant", "`Drop`"],
    );
    check(
        "fn main() { let n = 1; const A: i32 = n; }",
        &[
            "cannot use the variable `n` in a constant",
            "test.ad:1:39\n",
        ],
    );
    check(
        "fn f<T>(x: T) { const A: Option<T> = None; } fn main() { f(1); }",
        &[
            "error[E0201]",
            "help: an item in a function cannot use the generic parameters",
        ],
    );
}

/// 計算の結果が、型の範囲に入らない場合
#[test]
fn overflow() {
    check_items(
        "const A: i32 = 2147483647 + 1;",
        &[
            "this calculation overflows `i32`",
            "test.ad:1:16\n",
            "help: the result is `2147483648`, but the range of `i32` is `-2147483648..<=2147483647`",
        ],
    );
    check_items("const A: u8 = 5 - 6;", &["overflows `u8`"]);
    check_items("const A: i64 = -i64::MIN;", &["overflows `i64`"]);
    check_items(
        "const A: u64 = u64::MAX * u64::MAX;",
        &["overflows `u64`", "help: the range of `u64`"],
    );
    check_items("const A: i32 = 1 / (1 - 1);", &["divides a number by zero"]);
    check_items("const A: i32 = 1 % 0;", &["divides a number by zero"]);
    check_items(
        "const A: i32 = 1 << 32;",
        &["cannot shift a value of type `i32` by 32 bits"],
    );
    check_items("const A: i32 = 1 >> -1;", &["by -1 bits"]);
    // 使わない値も調べる
    check_items(
        "const A: bool = true || 1 / 0 == 1;",
        &["divides a number by zero"],
    );
    check_items("const A: [i32; 1] = [i32::MAX + 1];", &["overflows `i32`"]);
}

#[test]
fn cycle() {
    check_items(
        "const A: i32 = A;",
        &[
            "the value of the constant `A` depends on itself",
            "test.ad:1:7\n",
        ],
    );
    check_items(
        "const A: i32 = B; const B: i32 = C + 1; const C: i32 = B;",
        &[
            "the value of the constant `B` depends on itself",
            "due to 1 previous error",
        ],
    );
    check_items(
        "struct S { a: [i32; S::N] } impl S { const N: i32 = S::N; }",
        &["the value of the constant `N` depends on itself"],
    );
}

/// 長く続く定数でも、スタックがあふれたり、メモリーを使い切ったりしない
#[test]
fn long_chain() {
    let mut source = "const A0: i32 = 2147480000;".to_string();
    for i in 1..=5000 {
        source += &format!("const A{i}: i32 = A{} + 1;", i - 1);
    }
    check_items(&source, &["this calculation overflows `i32`"]);

    let mut source = "const A0: string = \"0123456789abcdef\";".to_string();
    for i in 1..=100 {
        source += &format!("const A{i}: string = A{0} + A{0};", i - 1);
    }
    check_items(&source, &["this string is too long for a constant"]);
}

#[test]
fn usage() {
    check_main("N = 5;", &["error[E0317]"]);
    check_main(
        "N();",
        &[
            "`N` is a constant, not a function",
            "help: remove the parentheses",
        ],
    );
    check_main("let N = 5;", &["`N` is a constant, not a variable"]);
    let help = "help: copy it into a variable: `let mut x = T;`";
    check_main(
        "T[0] = 5;",
        &[
            "error[E0603]: cannot assign to an element of an array, as `T` is a constant",
            help,
        ],
    );
    check_main("T.sort();", &["as `T` is a constant", help]);
    check_main(
        "let a = &mut T; a[0] = 1;",
        &["cannot borrow `T` as mutable", help],
    );
    check_main(
        "let a = &mut T[0]; *a = 1;",
        &["as `T` is a constant", help],
    );
    check_main("let a = &mut N; *a = 1;", &["cannot borrow `N` as mutable"]);
    check_main(
        "P.x = 5;",
        &["cannot assign to field `x` of a temporary value"],
    );
    check_main("let a = &mut P.x; *a = 1;", &["as `P` is a constant"]);
    check_main(
        "let t = P.t; println!(\"{}\", t[0]);",
        &["cannot move a value of type `[i32; 1]` out of a constant"],
    );
    check_main("T[2];", &["index out of bounds"]);
    check_main("P.y;", &["`y`"]);
    check(
        "const A: i32 = 1; fn f() -> &i32 { &(A + 1) } fn main() { f(); }",
        &["cannot return a reference to a temporary value"],
    );
}

#[test]
fn pattern() {
    check_main(
        "match T { T => {} _ => {} }",
        &[
            "the constant `T` cannot be used in a pattern",
            "help: only numbers",
        ],
    );
    check_main(
        "match 1 { N(x) => {} _ => {} }",
        &["the constant `N` has no fields"],
    );
    check_main("match \"a\" { N => {} _ => {} }", &["error[E0301]"]);
    check_main("match 1 { N => {} }", &["`..<=0`"]);
    check_main("match 1 { N | 1 => {} _ => {} }", &["unreachable pattern"]);
    check_main(
        "match 1 { 5..<=N => {} _ => {} }",
        &["this range contains no values"],
    );
    check_main(
        "match 1 { X..<=N => {} _ => {} }",
        &["cannot find value `X`"],
    );
    check(
        "enum E { A, B } fn main() { match E::A { E::A..<=E::B => {} } }",
        &["`A` is not a constant"],
    );
    check(
        "const A: string = \"a\"; fn main() { match \"a\" { A.. => {} _ => {} } }",
        &["only numbers and characters can be used in a range"],
    );
}
