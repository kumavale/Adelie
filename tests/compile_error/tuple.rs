use super::check;

fn check_main(stmts: &str, expects: &[&str]) {
    check(&format!("fn main() {{ {stmts} }}"), expects);
}

#[test]
fn fields() {
    let two = "the fields of this tuple are `0` and `1`";
    check_main(
        "let t = (1, 2); t.\n2;",
        &[
            "no field `2` on type `({integer}, {integer})`",
            "2:1\n",
            two,
        ],
    );
    check_main("(1, 2).\nItem1;", &["no field `Item1`", "2:1\n", two]);
    check_main("(1, 2).\n00;", &["no field `00`", "2:1\n", two]);
    check_main(
        "(1, 2, 3).a;",
        &["no field `a`", "the fields of this tuple are `0` to `2`"],
    );
    check_main(
        "(1,).1;",
        &["no field `1`", "the only field of this tuple is `0`"],
    );
    check_main(
        "let t = (1, 2); t.0 = 3;",
        &["cannot assign to field `0`, as `t` is not declared as mutable"],
    );
    check_main(
        "(1, 2).0 = 3;",
        &["cannot assign to field `0` of a temporary value"],
    );
}

#[test]
fn types() {
    check_main(
        "let \nt: (i32, string) = (1, 2);",
        &[
            "error[E0012]: expected `(i32, string)`, found `(i32, {integer})`",
            "test.ad:2:1\n",
        ],
    );
    check_main(
        "let t: (i32, i32) = (1, 2, 3);",
        &["expected `(i32, i32)`, found `({integer}, {integer}, {integer})`"],
    );
    check_main(
        "let t: (i32,) = 1;",
        &["expected `(i32,)`, found `{integer}`"],
    );
    check_main(
        "let t = (Vec::new(), 1);",
        &["type annotations needed for `t`"],
    );
    check_main(
        "println!(\"{}\", (1, 2));",
        &["cannot print a value of type `({integer}, {integer})`"],
    );
    check_main("(1, 2) < (1, 2, 3);", &["error[E0024]"]);
    check(
        "struct S {} fn main() { (S {}, 1) == (S {}, 1); }",
        &["error[E0024]", "add `#[derive(Eq)]` to `S`"],
    );
    check(
        "fn f<T: Copy>(t: T) {} fn main() { f((Vec::<i32>::new(), 1)); }",
        &["the trait `Copy` is not implemented for `(Vec<i32>, {integer})`"],
    );
    let too_many = "a tuple can have at most 7 values, but this has 8";
    check_main("\n(1, 2, 3, 4, 5, 6, 7, 8);", &[too_many, "test.ad:2:1\n"]);
    check_main("let (a, b, c, d, e, f, g, h) = 1;", &[too_many]);
    check(
        "fn f(t: \n(i32, i32, i32, i32, i32, i32, i32, i32)) {} fn main() {}",
        &[too_many, "test.ad:2:1\n", "define a struct"],
    );
    let of_ref = "cannot store a reference in a tuple";
    check("fn f(t: (\n&i32, i32)) {} fn main() {}", &[of_ref, "2:1\n"]);
    check_main("let a = 1; (1, \n&a);", &[of_ref, "test.ad:2:1\n"]);
    check(
        "struct S { t: (i32, S) } fn main() {}",
        &["the struct `S` contains itself"],
    );
    check(
        "use System::ValueTuple; fn main() { ValueTuple::<i32, i32> { Item1: 3, Item2: 4 }; }",
        &[
            "a tuple cannot be created with `{ }`",
            "write the values in `( )`",
        ],
    );
}

#[test]
fn too_large() {
    // 1行ごとに型の大きさが2倍になるので、上限がないと、コンパイルが終わらない
    let lets = (0..40)
        .map(|i| format!("let a{} = (a{i}, a{i});", i + 1))
        .collect::<String>();
    let too_large = "the type of this expression is too large";
    check_main(&format!("let a0 = 1; {lets}"), &[too_large]);
    check_main(&format!("let a0 = None; {lets}"), &[too_large]);
    // 最後の代入で、前の変数の型が大きくなる
    let groups = ["a", "b", "c", "d"].map(|name| {
        let lets = (0..3).map(|i| {
            let elem = format!("{name}{i}");
            format!("let {name}{} = ({});", i + 1, [&*elem; 5].join(", "))
        });
        format!("let mut {name}0 = None; {}", lets.collect::<String>())
    });
    check_main(
        &format!(
            "{} a0 = Some(b3); b0 = Some(c3); c0 = Some(d3); d0 = Some(1);",
            groups.concat()
        ),
        &[too_large],
    );
    let calls = format!("{}1{}", "f(".repeat(40), ")".repeat(40));
    check(
        &format!("fn f<T: Copy>(x: T) -> (T, T) {{ (x, x) }} fn main() {{ {calls}; }}"),
        &[too_large],
    );
}

#[test]
fn syntax() {
    let one = "due to 1 previous error";
    check_main("(1, 2 3);", &["error[E0008]", "found `3`", one]);
    check(
        "fn f(t: (i32, i32 string)) {} fn main() {}",
        &["error[E0008]", "found `string`", one],
    );
    check(
        "struct P(i32, i32); struct Q<T>(T); fn main() {}",
        &[
            "tuple structs are not supported yet",
            "test.ad:1:9\n",
            "test.ad:1:32\n",
            "due to 2 previous errors",
        ],
    );
    check_main(
        "let mut a = 1; let mut b = 2; \n(a, b) = (b, a);",
        &["assigning to a tuple is not supported yet", "2:1\n", one],
    );
    for (ty, name) in [
        ("(i32, i32)", "(i32, i32)"),
        ("[i32; 3]", "[i32; 3]"),
        ("fn(i32)", "fn(i32)"),
        ("&i32", "&i32"),
    ] {
        check(
            &format!("impl {ty} {{ fn f(&self) {{}} }} fn main() {{}}"),
            &[
                &format!("cannot write `impl` for `{name}`, which is a built-in type"),
                "test.ad:1:6\n",
                one,
            ],
        );
    }
    check(
        "impl Clone for (i32, i32) { fn clone(&self) -> (i32, i32) { *self } } fn main() {}",
        &["conflicting implementations of the trait `Clone` for `(i32, i32)`"],
    );
}

#[test]
fn patterns() {
    check_main(
        "let \n(a, b, c) = (1, 2);",
        &[
            "this pattern has 3 fields, but `({integer}, {integer})` has 2 fields",
            "test.ad:2:1\n",
        ],
    );
    check_main("let (a,) = (1, 2);", &["this pattern has 1 field"]);
    check_main(
        "let (a, .., b, c) = (1, 2);",
        &["this pattern has 3 fields"],
    );
    check_main(
        "let \n(a, b) = 5;",
        &["expected `{integer}`, found `(_, _)`", "test.ad:2:1\n"],
    );
    check_main(
        "match (1, true) { (0, _) => (), (_, true) => () }",
        &["`(..=-1, false)` and `(1.., false)` are not covered"],
    );
    check_main("match (1,) { (0,) => () }", &["`(..=-1,)` and `(1..,)`"]);
    check_main("let (a, \na) = (1, 2);", &["the variable `a` is declared"]);
    for closure in ["|(a, b)| 1", "|(a, ..)| 1"] {
        check_main(
            &format!("let f = {closure};"),
            &["type annotations needed for this closure"],
        );
    }
}

#[test]
fn let_patterns() {
    let one = "due to 1 previous error";
    // `enum`の値の名前は、変数には使えない
    check_main(
        "let None = Some(1);",
        &[
            "`None` is a value of an enum, not a variable",
            "help: use another name for the variable, or `match` to compare the value",
            "test.ad:1:17\n",
            one,
        ],
    );
    check(
        "enum E { A, B } fn main() { use E::A; let f = |A| 1; assert_eq!(f(1), 1); }",
        &[
            "`A` is a value of an enum, not a variable",
            "test.ad:1:48\n",
            one,
        ],
    );
    check(
        "fn f(None: Option<i32>) {} fn main() {}",
        &[
            "`None` is a value of an enum, not a variable",
            "test.ad:1:6\n",
            one,
        ],
    );
    check_main(
        "let \nSome(x) = Some(1);",
        &[
            "the pattern of `let` must match all of the values, but `Option::None` is not covered",
            "test.ad:2:1\n",
            "use `match` or `if let`",
            one,
        ],
    );
    check_main(
        "let (0, x) = (1, 2);",
        &["but `(..=-1, _)` and `(1.., _)` are not covered"],
    );
    let no_value = "a pattern in `let` must have a value";
    check_main("let \n(a, b); a = 1;", &[no_value, "test.ad:2:1\n", one]);
    check_main("let (a, b): (i32, i32);", &[no_value, one]);
    check_main(
        "let Some(x) = Some(1) \nelse { return; }; x;",
        &[
            "`let` with `else` is not supported yet",
            "test.ad:2:1\n",
            one,
        ],
    );
    check_main(
        "let \n[a, b] = [1, 2]; 1;",
        &["array patterns are not supported yet", "test.ad:2:1\n", one],
    );
    check_main(
        "let \nmut (a, b) = (1, 2); 1;",
        &["`mut` must be written before each variable", "2:1\n", one],
    );
    // 構文エラーの後も、続きを解析できる
    check_main("let (a, \n+) = (1, 2); 1;", &["found `+`", "2:1\n", one]);
    check_main("let (a, b) \n+ 1; 1;", &["expected `=`, found `+`", one]);
    // 初期値では、まだ変数を使えない
    check_main("let (a, b) = (1, \na);", &["error[E0007]", "test.ad:2:1\n"]);
    check_main(
        "let v = Vec::<i32>::new(); let t = (v, 1); let (a, b) = t; \nt.0.len();",
        &["use of moved value: `t.0`", "test.ad:2:1\n"],
    );
    check_main(
        "let v = Vec::<i32>::new(); let r = &(v, 1); let (\na, b) = *r;",
        &["cannot move a value of type `Vec<i32>` out of a reference"],
    );
}

#[test]
fn param_patterns() {
    check(
        "fn f(\n(true, x): (bool, i32)) {} fn main() { |\nSome(x): Option<i32>| x; }",
        &[
            "the pattern of a parameter must match all of the values, but `(false, _)` is not",
            "test.ad:2:1\n",
            "but `Option::None` is not covered",
            "test.ad:3:1\n",
            "due to 2 previous errors",
        ],
    );
    for (params, position) in [
        ("(a, b): (i32, i32), \na: i32", "2:1\n"),
        ("a: i32, \n(a, b): (i32, i32)", "2:1\n"),
        ("(a, b): (i32, i32), \n(b, c): (i32, i32)", "2:1\n"),
    ] {
        check(
            &format!("fn f({params}) {{}} fn main() {{}}"),
            &["error[E0005]", position, "due to 1 previous error"],
        );
        check_main(&format!("|{params}| 1;"), &["error[E0005]", position]);
    }
    let one = "due to 1 previous error";
    check(
        "trait T { fn f(\n(a, b): (i32, i32)); } fn main() {}",
        &[
            "a pattern cannot be used in the parameters of a function without a body",
            "test.ad:2:1\n",
            one,
        ],
    );
    check(
        "fn f(\n[a, b]: [i32; 2], c: i32) {} fn main() {}",
        &["array patterns are not supported yet", "test.ad:2:1\n", one],
    );
    check(
        "fn f(\nmut (a, b): (i32, i32), c: i32) {} fn main() {}",
        &["`mut` must be written before each variable", "2:1\n", one],
    );
    check(
        "fn f((a, \n+): (i32, i32), c: i32) {} fn main() { |(a, \n+), b| 1; }",
        &["test.ad:2:1\n", "test.ad:3:1\n", "due to 2 previous errors"],
    );
}
