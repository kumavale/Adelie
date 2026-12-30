use super::check;

#[test]
fn argument_count() {
    check(
        "fn main() {\n    println!(\"{} {}\", 1);\n}\n",
        &[
            "2 placeholders but 1 argument was supplied",
            "test.ad:2:5\n",
        ],
    );
    check(
        "fn main() {\n    print!(\"{}\", 1, 2);\n}\n",
        &[
            "1 placeholder but 2 arguments were supplied",
            "test.ad:2:5\n",
        ],
    );
    check(
        "fn main() { panic!(\"{}\"); }",
        &["1 placeholder but 0 arguments were supplied"],
    );
    check(
        "fn main() { println!(\"{:.*}\", 1, 2.0); }",
        &["invalid format specifier: `{:.*}`"],
    );
    // 番号で指定した場合
    check(
        "fn main() { println!(\"{0} {2}\", 1, 2); }",
        &[
            "the format string uses the argument 2, but 2 arguments were supplied",
            "test.ad:1:22\n",
            "help: the arguments are numbered from 0",
            "this argument is not used in the format string",
            "test.ad:1:36\n",
        ],
    );
    check(
        "fn main() { println!(\"{:1$}\", 1); }",
        &["the format string uses the argument 1, but 1 argument was supplied"],
    );
    check(
        "fn main() { println!(\"{99999999999999999999}\"); }",
        &["but 0 arguments were supplied"],
    );
    for name in ["print", "eprint", "format"] {
        check(
            &format!("fn main() {{ {name}!(); }}"),
            &["requires at least a format string argument"],
        );
    }
}

#[test]
fn invalid_format_string() {
    check(
        "fn main() { println!(\"}\"); }",
        &["unmatched `}` found", "test.ad:1:22\n"],
    );
    check(
        "fn main() { println!(\"a{\"); }",
        &[
            "unmatched `{` found",
            "test.ad:1:22\n",
            "help: write `{{` to show `{`",
        ],
    );
    check(
        "fn main() { print!(\"{:+?}\", 1); }",
        &["`+` and `0` cannot be used with `?`: `{:+?}`"],
    );
    for spec in ["{:y}", "{:5x5}", "{:-5}", "{:.}", "{:5+}", "{:}<5}"] {
        check(
            &format!("fn main() {{ println!(\"{spec}\", 1); }}"),
            &["invalid format", "test.ad:1:22\n", "help: "],
        );
    }
    check(
        "fn main() { println!(\"{:#}\", 1); }",
        &["`#` requires `?`, `x`, `X`, `o` or `b`: `{:#}`"],
    );
    check(
        "fn main() { println!(\"{:65536} {:.99999999999}\", 1, 1.0); }",
        &["the width must be at most 65535: `65536`"],
    );
    check(
        "fn main() { println!(\"{:.99999999999}\", 1.0); }",
        &["the precision must be at most 65535: `99999999999`"],
    );
    check(
        "fn main() { println!(\"{:😀>5}\", 1); }",
        &["the character to fill with must fit in `char` (16 bits): `😀`"],
    );
    check(
        "fn main() { println!(1, 2); }",
        &["format argument must be a string literal"],
    );
}

/// `{..}`に書いた変数
#[test]
fn variables() {
    check(
        "fn main() { println!(\"{} {a}\", 1); }",
        &["cannot find value `a` in this scope", "test.ad:1:22\n"],
    );
    check(
        "fn main() { let a = 1; println!(\"{a}\", a); }",
        &["0 placeholders but 1 argument was supplied"],
    );
    check(
        "fn main() { let a: i32; println!(\"{a}\"); }",
        &["use of possibly-uninitialized variable: `a`"],
    );
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); println!(\"{v}\"); }",
        &["cannot print a value of type `Vec<i32>`", "test.ad:1:52\n"],
    );
    check(
        "struct A {} fn main() { let a = A {}; let b = a; panic!(\"{a}\"); }",
        &["use of moved value: `a`", "test.ad:1:57\n"],
    );
    check(
        "fn f(a: &mut i32) { || println!(\"{a}\"); } fn main() {}",
        &[
            "cannot capture the `&mut` reference `a` in a closure",
            "test.ad:1:33\n",
        ],
    );
}

/// `{..}`に書いた式のエラーは、文字列の中のその場所に報告する
#[test]
fn expressions() {
    let decl = "struct A { x: i32, v: Vec<i32> }\n";
    let check = |body: &str, expected: &[&str]| {
        check(
            &format!("{decl}fn main() {{ let a = A {{ x: 1, v: Vec::new() }};\n{body} }}"),
            expected,
        );
    };
    check(
        "println!(\"{a.y}\");",
        &["no field `y` on type `A`", "test.ad:3:14\n"],
    );
    check(
        "println!(\"\\t\\u{3042}あ{a.x + b}\");",
        &["cannot find value `b` in this scope", "test.ad:3:29\n"],
    );
    check(
        "println!(r#\"\"{a.x}\" {\n a.y}\"#);",
        &["no field `y` on type `A`", "test.ad:4:4\n"],
    );
    check(
        "println!(\"{a.v} {a.x:.1}\");",
        &[
            "cannot print a value of type `Vec<i32>`",
            "test.ad:3:14\n",
            "help: write `{:?}`",
        ],
    );
    check(
        "println!(\"{a.x:.1}\");",
        &["the format specifier `.` requires a floating-point number or a string"],
    );
    check(
        "let b = a; println!(\"{a.x}\"); println!(b.x);",
        &["use of moved value: `a`", "test.ad:3:23\n"],
    );
    check(
        "let mut n = 1; let r = &mut n; println!(\"{n + 1}\"); *r = a.x;",
        &["cannot use `n` because it is mutably borrowed"],
    );
    check(
        "println!(\"{a.x +}\");",
        &["expected an expression, found `}`", "test.ad:3:17\n"],
    );
}

/// `{..}`に書けない式
#[test]
fn unsupported_expressions() {
    let help = "help: pass the value as an argument, such as `println!(\"{}\", x + 1)`";
    for (content, message, col) in [
        ("x y", "unexpected `y` in `{}`", 41),
        ("x,5", "unexpected `,` in `{}`", 40),
        ("x = 1", "a value cannot be assigned in `{}`", 41),
        ("x += 1", "a value cannot be assigned in `{}`", 41),
        ("x >>= 1", "a value cannot be assigned in `{}`", 43),
        ("|| 1", "a closure cannot be used in `{}`", 39),
        ("f(|x| x)", "a closure cannot be used in `{}`", 41),
        ("x?", "`?` cannot be used in `{}`", 40),
        ("return", "`return` cannot be used in `{}`", 39),
        ("x // a", "a comment cannot be used in `{}`", 39),
        ("(x", "unclosed delimiter", 39),
        ("x)", "unexpected closing delimiter: `)`", 40),
        ("(x]", "unexpected closing delimiter: `]`", 41),
        ("/* */", "expected an expression", 44),
        (
            "if x { 1 }",
            "expected a variable or an expression in `{}`",
            37,
        ),
        (
            r#"\"a\": 1"#,
            "expected a variable or an expression in `{}`",
            37,
        ),
    ] {
        check(
            &format!("fn main() {{ let mut x = 1; println!(\"{{{content}}}\"); }}"),
            &[
                message,
                &format!("test.ad:1:{col}\n"),
                help,
                "due to 1 previous error",
            ],
        );
    }
    for (content, message) in [
        ("0x", "expected digits after the prefix of the number"),
        (
            "'ab'",
            "character literal must contain exactly one character",
        ),
        ("x /* a", "unterminated block comment"),
    ] {
        check(
            &format!("fn main() {{ let x = 1; println!(\"{{{content}}}\"); }}"),
            &[message, "due to 1 previous error"],
        );
    }
    // 式の入れ子の深さ
    let content = format!("{}1{}", "(".repeat(600), ")".repeat(600));
    check(
        &format!("fn main() {{ println!(\"{{{content}}}\"); }}"),
        &["the code is nested too deeply"],
    );
}

/// 値の型に使えない指定
#[test]
fn mismatched_specs() {
    for (spec, value, expect) in [
        (
            "{:x}",
            "1.5",
            "`x` requires an integer, but this value is `{float}`",
        ),
        (
            "{:X}",
            "'a'",
            "`X` requires an integer, but this value is `char`",
        ),
        ("{:o}", "true", "`o` requires an integer"),
        ("{:#b}", "\"a\"", "`b` requires an integer"),
        (
            "{:+}",
            "\"a\"",
            "`+` requires a number, but this value is `string`",
        ),
        ("{:05}", "'a'", "`0` requires a number"),
        (
            "{:.2}",
            "true",
            "`.` requires a floating-point number or a string",
        ),
        (
            "{:.2}",
            "Vec::new() as Vec<i32>",
            "this value is `Vec<i32>`",
        ),
        (
            "{:5}",
            "Vec::new() as Vec<i32>",
            "cannot print a value of type `Vec<i32>`",
        ),
    ] {
        let source = format!("fn main() {{ println!(\"{}{spec}\", 1, {value}); }}", "{}");
        check(&source, &[expect, "test.ad:1:"]);
    }
    check(
        "fn main() { println!(\"{:.2}\", 1); }",
        &[
            "`.` requires a floating-point number or a string, but this value is `{integer}`",
            "test.ad:1:31\n",
            "help: convert it with `as f64` to show the digits after the decimal point",
        ],
    );
    check(
        "fn f<T: Display>(t: T) { println!(\"{t:05}\"); } fn main() { f(1); }",
        &["`0` requires a number, but this value is `T`"],
    );
    check(
        "fn f<T>(t: T) { println!(\"{t:5}\"); } fn main() { f(1); }",
        &["cannot print a value of type `T`"],
    );
}

/// 引数や変数で指定した幅と桁数
#[test]
fn counts() {
    check(
        "fn main() { let w = 1.5; println!(\"{:w$}\", 1); }",
        &["expected `i32`, found `{float}`", "test.ad:1:35\n"],
    );
    check(
        "fn main() { println!(\"{:1$}\", 1, 5i64); }",
        &["expected `i32`, found `i64`"],
    );
    check(
        "fn main() { println!(\"{:width$}\", 1); }",
        &["cannot find value `width` in this scope"],
    );
}

#[test]
fn unprintable() {
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); println!(v); }",
        &[
            "cannot print a value of type `Vec<i32>`",
            "test.ad:1:52\n",
            "help: write `{:?}` to show the contents of the value",
        ],
    );
    check(
        "#[derive(Debug)] struct A {} fn main() { println!(\"{}\", A {}); }",
        &[
            "cannot print a value of type `A`",
            "help: write `{:?}` to show the contents of the value",
        ],
    );
    check(
        "struct A {} fn main() { println!(A {}); }",
        &[
            "cannot print a value of type `A`",
            "help: implement the trait: `impl Display for A { .. }`",
        ],
    );
}

/// `{:?}`で表示できない型
#[test]
fn debug() {
    check(
        "struct A {} fn main() { println!(\"{:?}\", A {}); }",
        &[
            "cannot show the contents of a value of type `A`",
            "test.ad:1:42\n",
            "help: add `#[derive(Debug)]` to `A`",
        ],
    );
    // 原因になった型を表示する
    check(
        "struct A {} fn main() { let v = Vec::<Option<A>>::new(); println!(\"{v:#?}\"); }",
        &[
            "cannot show the contents of a value of type `Vec<Option<A>>`",
            "help: add `#[derive(Debug)]` to `A`",
        ],
    );
    check(
        "fn f<T>(t: T) { println!(\"{t:?}\"); } fn main() { f(1); }",
        &["help: add a bound to the generic parameter: `T: std::fmt::Debug`"],
    );
    check(
        "fn main() { println!(\"{:?}\", || 1); }",
        &["cannot show the contents of a value of type"],
    );
    check(
        "fn main() { println!(\"{:?}\", System::Text::StringBuilder()); }",
        &["help: convert it to `string` with `.ToString()`"],
    );
    check(
        "struct A {} #[derive(Debug)] struct B { a: A } fn main() {}",
        &[
            "cannot derive `Debug` for `B`",
            "test.ad:1:22\n",
            "help: add `#[derive(Debug)]` to `A`",
        ],
    );
    // 組み込みの型の`Debug`は、変えられない
    check(
        "use std::fmt::{Debug, Formatter}; impl Debug for i32 { fn fmt(&self, f: &mut Formatter) {} } fn main() {}",
        &["conflicting implementations of the trait `Debug` for `i32`"],
    );
}

#[test]
fn dbg() {
    for args in ["", "1, 2"] {
        check(
            &format!("fn main() {{ dbg!({args}); }}"),
            &[
                "`dbg!` takes 1 argument, the value to show",
                "test.ad:1:13\n",
            ],
        );
    }
    check(
        "struct A {} fn main() { dbg!(A {}); }",
        &[
            "cannot show the contents of a value of type `A`",
            "test.ad:1:30\n",
        ],
    );
    // 値を返すので、移動する
    check(
        "#[derive(Debug)] struct A {} fn main() { let a = A {}; dbg!(a); dbg!(a); }",
        &["use of moved value: `a`"],
    );
}
