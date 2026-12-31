use super::check;

const HEADER: &str = "use std::ops::{Add, Neg}; #[derive(Copy)] struct S { x: i32 } impl Add for S { fn add(self, other: S) -> S { self } }
        struct A { x: i32 } struct P<T> { x: T } impl<T: Add> Add for P<T> { fn add(self, other: P<T>) -> P<T> { P { x: self.x + other.x } } }";

fn check_main(body: &str, expect: &[&str]) {
    check(
        &format!("{HEADER} fn main() {{ let s = S {{ x: 1 }}; let a = A {{ x: 1 }};\n{body} }}"),
        expect,
    );
}

#[test]
fn not_implemented() {
    check_main(
        "a + a;",
        &[
            "error[E0307]",
            "`A` + `A`",
            "help:",
            "`impl Add for A { .. }`",
            "test.ad:3:1\n",
        ],
    );
    check_main(
        "s - s;",
        &[
            "error[E0307]",
            "`S` - `S`",
            "help:",
            "`impl std::ops::Sub for S { .. }`",
        ],
    );
    check_main(
        "-s;",
        &["error[E0307]", "`S`", "help:", "`impl Neg for S { .. }`"],
    );
    check_main(
        "let mut b = a; b += A { x: 2 };",
        &["error[E0307]", "`A` + `A`", "help:"],
    );
    check_main(
        "P { x: a } + P { x: A { x: 2 } };",
        &["error[E0307]", "help:", "`impl Add for A { .. }`"],
    );
    check_main(
        "P { x: 1 } * P { x: 2 };",
        &[
            "error[E0307]",
            "help:",
            "`impl std::ops::Mul for P<i32> { .. }`",
        ],
    );
    for (expr, expect) in [
        ("s << s", "`impl std::ops::Shl<S> for S { .. }`"),
        ("s >> 1", "`impl std::ops::Shr<i32> for S { .. }`"),
        ("s & s", "`impl std::ops::BitAnd for S { .. }`"),
        ("s * 2.5", "`impl std::ops::Mul<f64> for S { .. }`"),
        ("1 << s", "the right operand of `<<` must be an integer"),
        ("1 << 1.5", "the right operand of `<<` must be an integer"),
        ("true & false", "use `&&` instead"),
        ("true | false", "use `||` instead"),
        ("true ^ false", "use `!=` instead"),
    ] {
        check_main(&format!("{expr};"), &["error[E0307]", "help:", expect]);
    }
    check_main(
        "!s;",
        &[
            "cannot apply unary operator `!` to type `S`",
            "help: implement the trait: `impl std::ops::Not for S { .. }`",
        ],
    );
    check(
        "fn f<T>(x: T) -> T { x * 2.5 } fn main() {}",
        &["error[E0307]", "help:", "`T: std::ops::Mul<f64>`"],
    );
    check(
        "fn f<T: Eq>(x: T) -> T { -x } fn main() {}",
        &["error[E0307]", "help:", "`T: std::ops::Neg`"],
    );
    check(
        "fn f<T: std::ops::Add>(x: T) {} fn main() { f(true); }",
        &["the trait `Add` is not implemented for `bool`"],
    );
    check(
        "struct S {} fn f<T: std::ops::Add>(x: T) {} fn main() { f(S {}); }",
        &[
            "is not implemented for `S`",
            "help:",
            "`impl std::ops::Add for S { .. }`",
        ],
    );
    check(
        "struct S {} impl Add for S {} fn main() {}",
        &[
            "cannot find the trait `Add`",
            "help:",
            "`use std::ops::Add;`",
        ],
    );
    check(
        "struct S {} impl AddAssign for S {} fn main() {}",
        &[
            "cannot find the trait `AddAssign`",
            "help:",
            "implement `std::ops::Add` instead",
        ],
    );
    check(
        "#[derive(Add)] struct S {} fn main() {}",
        &[
            "`Add` can be derived only for a struct that has one field without a name, such as `struct Meters(f64);`",
            "help:",
            "`impl std::ops::Add for S { .. }`",
        ],
    );
    check(
        "fn main() { 1.add(2); }",
        &["error[E0202]", "`add`", "help:", "`use std::ops::Add;`"],
    );
}

/// 参照のまま計算した場合は、結果を使う所では、関係のないエラーを報告しない
#[test]
fn operand_of_reference() {
    let add = "help: add `*` to use the value that the reference points to";
    for (body, message) in [
        ("let r = &1;\nlet y = -r; println!(y + 1);", "error[E0307]"),
        (
            "let r = &true;\nlet y = !r; println!(y);",
            "cannot apply unary operator `!` to type `&bool`",
        ),
        (
            "let r = &1;\nlet y = [r + 1]; println!(y[0]);",
            "`&{integer}` + `{integer}`",
        ),
        (
            "let mut v = Vec::from([3, 1]);\nv.sort_by_key(|x| -x);",
            "error[E0307]",
        ),
        (
            "let mut v = Vec::from([3, 1]);\nv.sort_by_key(|x| x * 2);",
            "error[E0307]",
        ),
        (
            "let mut v = Vec::from([3, 1]);\nv.sort_by_key(|x| x << 2);",
            "error[E0307]",
        ),
    ] {
        check_main(
            body,
            &[message, add, "test.ad:4:", "due to 1 previous error\n"],
        );
    }
    check_main(
        "Vec::from([3, 1]).sort_by_key(|x| x);",
        &[
            "the result of the closure refers to its parameter",
            "so return a copy of the value instead, for example by adding `*`",
        ],
    );
}

/// 演算子の途中に空白は書けない
#[test]
fn separated() {
    check_main("println!(1 > = 2);", &["expected an expression, found `=`"]);
    check_main("println!(8 > > 2);", &["expected an expression, found `>`"]);
    check_main(
        "let mut a = 8; a >> = 2;",
        &["expected an expression, found `=`"],
    );
}

/// 同じ型の値だけを計算できる
#[test]
fn mismatched_operands() {
    let same_type = "both operands of `+` must have the same type";
    check_main(
        "s + 1;",
        &[
            "error[E0307]",
            "`S` + `",
            "help:",
            same_type,
            "test.ad:3:1\n",
        ],
    );
    check_main("s + a;", &["error[E0307]", "`S` + `A`", "help:", same_type]);
    check_main("1 + s;", &["error[E0301]", "test.ad:3:1\n"]);
    check_main(
        "let r = &s; r + r;",
        &[
            "error[E0307]",
            "`&S` + `&S`",
            "help:",
            "add `*` to use the value that the reference points to",
        ],
    );
    check_main("let r = &s; s + r;", &["error[E0307]", "help:", "add `*`"]);
    check_main("let r = &1; r + 1;", &["error[E0307]", "help:", "add `*`"]);
    check_main("let r = &1; -r;", &["error[E0307]", "help:", "add `*`"]);
    check_main(
        "Box::new(s) + Box::new(s);",
        &[
            "error[E0307]",
            "help:",
            "add `*` to use the value in the `Box`",
        ],
    );
    check(
        &format!("{HEADER} fn f<T: Add, U: Add>(a: T, b: U) {{ a + b; }} fn main() {{}}"),
        &["error[E0307]", "`T` + `U`", "help:", same_type],
    );
    check(
        &format!("{HEADER} fn f<T: Add>(a: T) -> T {{ a + 1 }} fn main() {{}}"),
        &["error[E0307]", "help:", same_type],
    );
}

#[test]
fn moved_value() {
    check_main(
        "P { x: \"\" } + P { x: \"\" }; let p = P { x: \"\" }; p + p;",
        &["use of moved value: `p`"],
    );
    check_main(
        "let mut p = P { x: \"\" }; p += p;",
        &["use of moved value: `p`"],
    );
    check(
        "fn f<T: std::ops::Add>(a: T) -> T { a + a } fn main() {}",
        &["use of moved value: `a`", "help:", "`T: Copy`"],
    );
    check(
        "fn f<T: std::ops::Neg>(a: &T) -> T { -*a } fn main() {}",
        &["cannot move a value of type `T` out of a reference"],
    );
    // `+=`の場合だけは、参照の先にある値も計算できる
    let check_total = |body: &str, expect: &[&str]| {
        check(
            &format!(
                "#[derive(Clone)] struct T {{ x: string }}
                impl std::ops::Add for T {{ fn add(self, other: T) -> T {{ other }} }}
                struct S {{ total: T }} impl S {{ fn f(&mut self, x: T) {{\n{body} }} }}
                fn main() {{}}"
            ),
            expect,
        );
    };
    let out_of_reference = "cannot move a value of type `T` out of a reference";
    check_total(
        "self.total = self.total + x;",
        &[
            out_of_reference,
            "help:",
            "use `.clone()`",
            "due to 1 previous error",
        ],
    );
    check_total(
        "self.total += self.total;",
        &[out_of_reference, "due to 1 previous error"],
    );
    check_total(
        "self.total += x; self.total += x;",
        &["use of moved value: `x`", "due to 1 previous error"],
    );
    check_main(
        "let mut p = P { x: \"\" }; let f = || { p += p; }; f();",
        &[
            "cannot move `p` out of a closure",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn implementation() {
    check(
        "use std::ops::Add; struct S {} impl Add for S { fn add(self, other: i32) -> S { self } } fn main() {}",
        &[
            "the type of `add` is different",
            "help:",
            "expected `fn add(self, S) -> S`, found `fn add(self, i32) -> S`",
        ],
    );
    check(
        "use std::ops::Add; struct S {} impl Add for S { fn add(self, other: S) -> i32 { 1 } } fn main() {}",
        &["the type of `add` is different"],
    );
    check(
        "use std::ops::Add; struct S {} impl Add for S { fn add(&self, other: S) -> S { S {} } } fn main() {}",
        &[
            "the type of `add` is different",
            "found `fn add(&self, S) -> S`",
        ],
    );
    check(
        "use std::ops::Add; struct S {} impl Add<i32> for S { fn add(self, other: S) -> S { self } } fn main() {}",
        &["expected `fn add(self, i32) -> S`, found `fn add(self, S) -> S`"],
    );
    check(
        "use std::ops::Mul; struct S {} impl Mul<S> for f64 { fn mul(self, other: S) -> f64 { self } } fn main() {}",
        &[
            "cannot change the meaning of `*` of `f64`",
            "help: implement the trait for the type of the other value",
            "test.ad:1:37\n",
        ],
    );
    check(
        "impl std::ops::BitOr<i32> for System::DayOfWeek { fn bitor(self, other: i32) -> Self { self } } fn main() {}",
        &["cannot change the meaning of `|` of `DayOfWeek`"],
    );
    check(
        "impl std::ops::Add for i32 { fn add(self, other: i32) -> i32 { 1 } } fn main() {}",
        &[
            "conflicting implementations of the trait `Add` for `i32`",
            "help:",
            "in the standard library",
        ],
    );
}

/// 右辺の型は、トレイトの型引数で決まる
#[test]
fn right_operand() {
    for (expr, help) in [
        ("v + 1.0", "help: call the method instead: `x.add(y)`"),
        ("v - 1.0", "no implementation for `V` - `{float}`"),
        (
            "now + now",
            "help: the right operand of `+` must be `Duration`",
        ),
        (
            "Duration::from_secs(1) + now",
            "help: both operands of `+` must have the same type",
        ),
        (
            "Duration::from_secs(1) * 2.0",
            "help: the right operand of `*` must be `i32`",
        ),
        (
            "2 * Duration::from_secs(1)",
            "help: write the value of `Duration` on the left, because the result of `*` has the same type as the left operand",
        ),
    ] {
        check(
            &format!(
                "use std::time::{{DateTime, Duration}}; struct V {{}} impl V {{ fn add(self, x: f64) {{}} }}\nfn main() {{ let now = DateTime::now(); let v = V {{}}; {expr}; }}"
            ),
            &["error[E0307]", help, "test.ad:2:"],
        );
    }
}
