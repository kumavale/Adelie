//! 型の合わない値の、直し方の案内

use super::check;

/// `main`の中に書いた`body`のエラーに、直し方`help`が表示される
#[track_caller]
fn check_help(body: &str, help: &str) {
    let source = format!(
        "use std::collections::{{HashMap, HashSet}};\n\
         fn number(x: f64) {{ println!(x); }}\n\
         fn none() -> Option<i32> {{ None }}\n\
         fn main() {{\n{body}\n}}"
    );
    check(&source, &["error[E0", &format!("= help: {help}\n")]);
}

#[test]
fn numbers() {
    let cases = [
        (
            "let x: f64 = 1;",
            "write the number with a decimal point, such as `1.0`, or convert the value with `x as f64`",
        ),
        (
            "let n = 1i64; number(n);",
            "convert the value with `x as f64`",
        ),
        (
            "let x: i32 = 1.5;",
            "convert the value with `x as i32`, which discards the fraction",
        ),
        ("let x: i64 = 1i32;", "convert the value with `x as i64`"),
        ("let x: i16 = 1u8;", "convert the value with `x as i16`"),
        (
            "let x: u8 = 1i32;",
            "convert the value with `x as u8`, which discards the part that is out of range",
        ),
        (
            "let x: i8 = 1u8;",
            "convert the value with `x as i8`, which discards the part that is out of range",
        ),
        (
            "let i = 1i64; println!([1, 2][i]);",
            "convert the value with `x as i32`, which discards the part that is out of range",
        ),
        (
            "let x: i32 = \"1\";",
            "convert the string with `x.parse::<i32>()`, which returns a `Result`",
        ),
        ("let x: i32 = 'a';", "convert the value with `x as i32`"),
        (
            "let x: u8 = 'a';",
            "write `b'a'` to get the value of an ASCII character",
        ),
        (
            "let r = &1; let x: i32 = r;",
            "add `*` to use the value that the reference points to",
        ),
    ];
    for (body, help) in cases {
        check_help(body, help);
    }
}

#[test]
fn strings() {
    let cases = [
        (
            "let s: string = 1;",
            "convert the value with `x.to_string()`",
        ),
        (
            "let s: string = 'a';",
            "convert the value with `x.to_string()`",
        ),
        (
            "let c: char = \"a\";",
            "write a character with single quotes, such as `'a'`",
        ),
        ("let c: char = 65;", "convert the value with `x as char`"),
        (
            "let c: Vec<char> = \"ab\";",
            "write `x.chars()` to get the characters",
        ),
        (
            "let b: Vec<u8> = \"ab\";",
            "write `x.to_bytes()` to get the bytes in UTF-8",
        ),
        (
            "let s: string = \"ab\".chars();",
            "write `x.join(\"\")` to create a string from the characters",
        ),
        (
            "let s: string = \"ab\".to_bytes();",
            "write `string::from_utf8(&x)`, which returns a `Result`, to create a string from the bytes",
        ),
        (
            "let s = \"abc\"; println!(s[1]);",
            "write `x.chars()[..]` to get a character, or use a range such as `x[0..<2]`",
        ),
    ];
    for (body, help) in cases {
        check_help(body, help);
    }
}

#[test]
fn operators() {
    let cases = [
        (
            "println!(\"a\" + 1);",
            "convert the other value with `x.to_string()`, or use `format!(\"{a}{b}\")`",
        ),
        (
            "let mut s = \"a\"; s += 'b';",
            "convert the other value with `x.to_string()`, or use `format!(\"{a}{b}\")`",
        ),
        (
            "println!(\"1\" == 1);",
            "convert the other value with `x.to_string()`",
        ),
        (
            "println!('a' == \"a\");",
            "write a character with single quotes, such as `'a'`",
        ),
        (
            "let n = 1i32; println!(n * 1.5);",
            "convert the value with `x as f64`",
        ),
        (
            "println!(1u8 + 1i64);",
            "convert the `u8` value with `x as i64`",
        ),
        (
            "println!(1f32 + 1.0f64);",
            "convert the `f32` value with `x as f64`",
        ),
        (
            "println!('a' + 1);",
            "convert the character to a number with `x as i32`",
        ),
        (
            "println!(\"a\" * 3);",
            "write `x.repeat(n)` to repeat the string",
        ),
        (
            "println!(none() + 1);",
            "the value may be `None`, so take it out with `?`, `match`, `if let` or `unwrap_or(..)`",
        ),
        (
            "println!(none() == 1);",
            "write `Some(x)` to compare it with a value",
        ),
    ];
    for (body, help) in cases {
        check_help(body, help);
    }
}

#[test]
fn conditions() {
    let cases = [
        (
            "let mut x = 1; if x = 2 { }",
            "write `==` to compare the values",
        ),
        (
            "let x = 1; while x { }",
            "compare the value, such as `x != 0`",
        ),
        (
            "let x = 1.5; if !x { }",
            "compare the value, such as `x != 0.0`",
        ),
        (
            "let s = \"\"; if s { }",
            "write what to check, such as `!x.is_empty()`",
        ),
        (
            "if none() { }",
            "write `x.is_some()`, or `if let Some(y) = x` to use the value",
        ),
        (
            "if \"1\".parse::<i32>() { }",
            "write `x.is_ok()`, or `if let Ok(y) = x` to use the value",
        ),
        (
            "let r = &true; if r { }",
            "add `*` to use the value that the reference points to",
        ),
    ];
    for (body, help) in cases {
        check_help(body, help);
    }
}

#[test]
fn wrapped_values() {
    let unwrap = "so take it out with `?`, `match`, `if let` or `unwrap_or(..)`";
    let cases = [
        (
            "let x: Option<i32> = 1;",
            "write `Some(x)` to wrap the value",
        ),
        (
            "let x: i32 = none();",
            &format!("the value may be `None`, {unwrap}"),
        ),
        (
            "let x: i32 = \"1\".parse();",
            &format!("the value may be an error, {unwrap}"),
        ),
        (
            "let x: Box<i32> = 1;",
            "write `Box::new(x)` to put the value in a `Box`",
        ),
        (
            "let x: Option<Box<i32>> = none();",
            "write `Box::new(x)` to put the value in a `Box`",
        ),
    ];
    for (body, help) in cases {
        check_help(body, help);
    }
    let source = |body: &str| {
        format!("fn f(x: i32) -> Result<i32, string> {{ {body} }} fn main() {{ f(1).unwrap(); }}")
    };
    check(
        &source("if x > 0 { return \"a\"; } Ok(x)"),
        &["help: write `Err(x)` to return the error"],
    );
    check(&source("x"), &["help: write `Ok(x)` to wrap the value"]);
}

#[test]
fn collections() {
    let cases = [
        (
            "let v: Vec<i32> = [1];",
            "write `Vec::from(x)` to create a `Vec` from the array",
        ),
        (
            "let v: Vec<i32> = (0..<3).map(|x| x);",
            "write `x.collect()` to put the values in a `Vec`",
        ),
        (
            "let a = [1, 2]; let v: Vec<i32> = &a[1..];",
            "write `x.to_vec()` to copy the values into a `Vec`",
        ),
        (
            "let v = Vec::from([1]); let w: Vec<i32> = &v;",
            "write `x.clone()` to copy the value that the reference points to",
        ),
        (
            "let m: HashMap<string, i32> = [(\"a\", 1)];",
            "write `HashMap::from(x)`",
        ),
        (
            "let m: HashMap<string, i32> = [\"a\"].iter().map(|x| (x, 1)).collect();",
            "write `HashMap::from_iter(x.into_iter())`",
        ),
        (
            "let s: HashSet<i32> = (0..<3).filter(|x| *x > 1);",
            "write `HashSet::from_iter(x)`",
        ),
    ];
    for (body, help) in cases {
        check_help(body, help);
    }
    // 値の型が違う場合は、変換しても使えない
    let stderr = check(
        "fn main() { let v: Vec<string> = [1]; }",
        &["expected `Vec<string>`, found `[{integer}; 1]`"],
    );
    assert!(!stderr.contains("= help"), "{stderr}");
}

#[test]
fn patterns() {
    // 値の変換は、パターンには書けない
    let stderr = check(
        "fn main() { match 1 { \"a\" => {} _ => {} } }",
        &["expected `{integer}`, found `string`"],
    );
    assert!(!stderr.contains("= help"), "{stderr}");
}

#[test]
fn semicolon() {
    let help = "help: remove the `;` at the end of the block to use the value";
    for body in [
        "x + 1;",
        "if x > 0 { x } else { 2; }",
        "if x > 0 { x; } else { 2 }",
        "if x > 0 { x; } else { 2; }",
        "match x { 1 => 2, _ => { 3; } }",
        "match x { 1 => { 2; } _ => 3 }",
        "match x { 1 => 2, _ => 3 };",
        "let f: fn(i32) -> i32 = |x| { x; }; f(x)",
    ] {
        check(
            &format!("fn f(x: i32) -> i32 {{ {body} }} fn main() {{ println!(f(1)); }}"),
            &["error[E0301]: expected ", help],
        );
    }
    let stderr = check(
        "fn f(x: i32) -> i32 { println!(x); } fn main() { println!(f(1)); }",
        &["error[E0301]: expected `i32`, found `()`"],
    );
    assert!(!stderr.contains("= help"), "{stderr}");
}

#[test]
fn return_types() {
    let help = "write the type of the result after the parameters: `-> i32`";
    check(
        "fn f(x: i32) { x + 1 } fn main() { f(1); }",
        &[&format!("help: add `;` to discard the value, or {help}")],
    );
    check(
        "fn f(x: i32) { if x > 0 { return x; } println!(x); } fn main() { f(1); }",
        &[&format!("help: {help}")],
    );
    check(
        "fn f(x: i32) -> i32 { if x > 0 { return; } x } fn main() { f(1); }",
        &["help: write the value to return: `return x;`"],
    );
    check("fn main() { 1 }", &["help: add `;` to discard the value\n"]);
    check(
        "fn main() { return 1; }",
        &["help: `main` cannot return this value, so write only `return;`"],
    );
}
