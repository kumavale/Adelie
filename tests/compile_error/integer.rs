use super::check;

fn check_main(stmts: &str, expects: &[&str]) {
    check(&format!("fn main() {{ {stmts} }}"), expects);
}

#[test]
fn out_of_range() {
    for (ty, range, values) in [
        ("i8", "-128..<=127", ["-129", "128"]),
        ("i16", "-32768..<=32767", ["-32769", "32768"]),
        ("u8", "0..<=255", ["-1", "256"]),
        ("u16", "0..<=65535", ["-1", "65536"]),
        ("u32", "0..<=4294967295", ["-1", "4294967296"]),
        (
            "u64",
            "0..<=18446744073709551615",
            ["-1", "18446744073709551616"],
        ),
    ] {
        for value in values {
            let expects = [
                &format!("literal out of range for `{ty}`"),
                "test.ad:2:1\n",
                &format!("the range of `{ty}` is `{range}`"),
                "due to 1 previous error",
            ];
            check_main(&format!("let a: {ty} = \n{value};"), &expects);
            check_main(&format!("\n{value} as {ty};"), &expects);
            check_main(&format!("\n{value}{ty};"), &expects);
        }
    }
    check(
        "fn f(n: u8) { match n { 0..<=255 => {} \n256 => {} } } fn main() {}",
        &["literal out of range for `u8`", "test.ad:2:1\n"],
    );
}

/// `0`で割ることが、コンパイルする時に分かる場合
#[test]
fn division_by_zero() {
    let expects = ["this calculation divides a number by zero", "test.ad:2:1\n"];
    for statement in ["1 / 0;", "1u8 % 0;", "5i64 / 0;", "a /= 0;", "a %= 0;"] {
        check_main(&format!("let mut a = 1; a += 1;\n{statement}"), &expects);
    }
}

#[test]
fn mismatched() {
    check_main(
        "let a: u8 = 1; let \nb: i32 = a;",
        &["error[E0012]: expected `i32`, found `u8`", "test.ad:2:1\n"],
    );
    check_main(
        "\n1u8 + 1i8;",
        &["error[E0012]: expected `u8`, found `i8`", "test.ad:2:1\n"],
    );
    check_main(
        "let v = [1, 2]; v[\n0u8];",
        &["error[E0012]: expected `i32`, found `u8`"],
    );
    check_main("\"a\" as u8;", &["error[E0020]: cannot cast as `u8`"]);
    check_main("1u8 as bool;", &["error[E0020]: cannot cast as `bool`"]);
    check_main(
        "for x in 0u8..<5i32 {}",
        &["the types of both ends of the range are different: `u8` and `i32`"],
    );
    // 型の名前は、変数には使えない
    check_main("let \nu8 = 1;", &["error[E0003]", "test.ad:2:1\n"]);
}

#[test]
fn unsigned() {
    for ty in ["u8", "u16", "u32", "u64"] {
        check_main(
            &format!("let a: {ty} = 1; \n-a;"),
            &[
                &format!("error[E0021]: cannot apply unary operator `-` to type `{ty}`"),
                "test.ad:2:1\n",
                "unsigned values cannot be negated",
            ],
        );
        check(
            &format!("fn f<T: std::ops::Neg>(x: T) {{}} fn main() {{ f(1{ty}); }}"),
            &[&format!("`Neg` is not implemented for `{ty}`")],
        );
        let no_abs = format!("no method named `abs` found for type `{ty}`");
        check_main(&format!("let a: {ty} = 1; a.abs();"), &[&no_abs]);
        check_main(&format!("let a: {ty} = 1\n.abs();"), &[&no_abs]);
    }
}

#[test]
fn patterns() {
    check(
        "fn f(n: u8) { match \nn { 0..<=254 => {} } } fn main() {}",
        &["`255` is not covered", "test.ad:2:1\n"],
    );
    check(
        "fn f(n: i8) { match n { -127..<=127 => {} } } fn main() {}",
        &["`-128` is not covered"],
    );
    check(
        "fn f(n: u64) { match n { 0..<18446744073709551615 => {} } } fn main() {}",
        &["`18446744073709551615` is not covered"],
    );
}

#[test]
fn literal_types() {
    // 実装している型が2つあるので、リテラルの型が決まらない
    check(
        "trait T { fn f(&self) {} } impl T for u8 {} impl T for u16 {} fn main() { 5.f(); }",
        &["the trait `T` is not implemented for `{integer}`"],
    );
}
