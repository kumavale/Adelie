//! 標準ライブラリのトレイト

use super::check;

/// 実装していない場合は、実装する方法を案内する
#[test]
fn not_implemented() {
    let check_main = |stmt: &str, expects: &[&str]| {
        let header = "struct S { x: i32 } enum E { A } #[derive(Eq)] struct Q { x: i32 } #[derive(Copy)] struct W<T> { value: T }";
        check(
            &format!(
                "{header} fn f<T: Eq>(x: T) {{}} fn main() {{ let s = S {{ x: 1 }};\n{stmt} }}"
            ),
            expects,
        );
    };
    let derive_eq = "add `#[derive(Eq)]` to `S`";
    check_main(
        "s == s;",
        &[
            "error[E0307]",
            "`S` == `S`",
            "help:",
            derive_eq,
            "test.ad:2:1\n",
        ],
    );
    check_main(
        "s != s;",
        &["error[E0307]", "`S` != `S`", "help:", derive_eq],
    );
    check_main(
        "&s == &s;",
        &["error[E0307]", "`S` == `S`", "help:", derive_eq],
    );
    check_main(
        "s < s;",
        &[
            "error[E0307]",
            "`S` < `S`",
            "help:",
            "add `#[derive(Eq, Ord)]` to `S`",
        ],
    );
    check_main(
        "Q { x: 1 } < Q { x: 2 };",
        &["error[E0307]", "help:", "add `#[derive(Ord)]` to `Q`"],
    );
    check_main(
        "E::A == E::A;",
        &[
            "error[E0307]",
            "`E` == `E`",
            "help:",
            "add `#[derive(Eq)]` to `E`",
        ],
    );
    check_main(
        "Vec::<S>::new() == Vec::new();",
        &["error[E0307]", "`Vec<S>` == `Vec<S>`", "help:", derive_eq],
    );
    check_main(
        "f(s);",
        &[
            "the trait `Eq` is not implemented for `S`",
            "help:",
            derive_eq,
            "test.ad:2:1\n",
        ],
    );
    check_main(
        "s.clone();",
        &[
            "error[E0202]",
            "`clone`",
            "help:",
            "add `#[derive(Clone)]` to `S`",
            "test.ad:2:3\n",
        ],
    );
    check_main(
        "s.cmp(&s);",
        &["error[E0202]", "help:", "add `#[derive(Eq, Ord)]` to `S`"],
    );
    check_main(
        "S::default();",
        &[
            "error[E0202]",
            "`default`",
            "help:",
            "add `#[derive(Default)]` to `S`",
        ],
    );
    check_main(
        "Vec::<S>::new().clone();",
        &[
            "the trait `Clone` is not implemented for `S`",
            "help:",
            "add `#[derive(Clone)]` to `S`",
        ],
    );
    check_main(
        "W { value: Vec::<i32>::new() }.clone();",
        &[
            "the trait `Clone` is not implemented for `W<Vec<i32>>`",
            "help:",
            "add `#[derive(Clone)]` to `W`",
        ],
    );
    // 表示する方法は、自動的には決まらない
    let implement_display = "`impl Display for S { .. }`";
    check_main(
        "println!(s);",
        &[
            "cannot print a value of type `S`",
            "help:",
            implement_display,
            "test.ad:2:10\n",
        ],
    );
    check_main(
        "println!(\"{}\", &s);",
        &[
            "cannot print a value of type `S`",
            "help:",
            implement_display,
            "test.ad:2:16\n",
        ],
    );
    check_main(
        "s.to_string();",
        &["error[E0202]", "`to_string`", "help:", implement_display],
    );
}

#[test]
fn generic_parameters() {
    check(
        "fn f<T: Eq>(a: T, b: T) { a < b; } fn main() {}",
        &["error[E0307]", "`T` < `T`", "help:", "`T: Ord`"],
    );
    check(
        "fn f<T>(a: Vec<T>) { a == a; } fn main() {}",
        &["error[E0307]", "`Vec<T>` == `Vec<T>`", "help:", "`T: Eq`"],
    );
    check(
        "fn f<T>(a: T) { a.clone(); } fn main() {}",
        &["error[E0202]", "help:", "`T: Clone`"],
    );
    check(
        "fn f<T>() { T::default(); } fn main() {}",
        &["error[E0202]", "help:", "`T: Default`"],
    );
    check(
        "fn f<T>(a: T) { a.to_string(); } fn main() {}",
        &["error[E0202]", "help:", "`T: Display`"],
    );
    check(
        "fn f<T: Ord>(a: T) { println!(a); } fn main() {}",
        &["cannot print a value of type `T`", "help:", "`T: Display`"],
    );
}

#[test]
fn dotnet_types() {
    let check_main = |stmt: &str, expects: &[&str]| {
        check(
            &format!(
                "fn f<T: Eq>(x: T) {{}} fn main() {{ let date = System::DateTime::get_Now();\n{stmt} }}"
            ),
            expects,
        );
    };
    check_main(
        "date == date;",
        &[
            "error[E0307]",
            "help:",
            "use `.Equals(..)`",
            "`impl Eq for DateTime { .. }`",
        ],
    );
    check_main(
        "f(date);",
        &[
            "the trait `Eq` is not implemented for `DateTime`",
            "help:",
            "`impl Eq for DateTime { .. }`",
        ],
    );
    check_main(
        "println!(date);",
        &[
            "cannot print a value of type `DateTime`",
            "help:",
            "`.ToString()`",
        ],
    );
    check_main(
        "println!(date.get_DayOfWeek());",
        &[
            "cannot print a value of type `DayOfWeek`",
            "help:",
            "`.ToString()`",
        ],
    );
}

/// 参照と値は比較できない
#[test]
fn mismatched_operands() {
    check(
        "fn main() { let a = 1;\n&a == 1; }",
        &["error[E0301]", "help:", "add `*`", "test.ad:2:1\n"],
    );
    check(
        "fn main() { let a = 1;\n1 < &a; }",
        &["error[E0301]", "help:", "add `*`"],
    );
    check(
        "fn main() { let a = 1;\nassert_eq!(&a, 1); }",
        &["error[E0301]", "help:", "add `*`", "test.ad:2:1\n"],
    );
    check(
        "#[derive(Eq)] struct A {} #[derive(Eq)] struct B {} fn main() { A {} == B {}; }",
        &["error[E0307]", "`A` == `B`"],
    );
    check(
        "#[derive(Eq)] struct A {} fn main() { assert_eq!(A {}, 1); }",
        &["error[E0301]"],
    );
    check(
        "fn main() { Vec::<i32>::new() == Vec::<i64>::new(); }",
        &["error[E0307]", "`Vec<i32>` == `Vec<i64>`"],
    );
}

#[test]
fn moved_value() {
    let check_twice = |header: &str, value: &str, help: &str| {
        let source = format!(
            "{header} fn take<T>(x: T) {{}} fn main() {{ let a = {value}; take(a);\ntake(a); }}"
        );
        check(
            &source,
            &["use of moved value: `a`", "help:", help, "test.ad:2:6\n"],
        );
    };
    check_twice(
        "struct S { x: i32 }",
        "S { x: 1 }",
        "add `#[derive(Copy)]` to `S`",
    );
    check_twice("enum E { A }", "E::A", "add `#[derive(Copy)]` to `E`");
    check_twice("", "Vec::<i32>::new()", "use `.clone()`");
    check_twice(
        "#[derive(Clone)] struct S { v: Vec<i32> }",
        "S { v: Vec::new() }",
        "use `.clone()`",
    );
    check_twice(
        "#[derive(Copy, Clone)] struct W<T> { x: T }",
        "W { x: Vec::<i32>::new() }",
        "use `.clone()`",
    );
    check(
        "fn take<T>(x: T) {} fn f<T>(a: T) { take(a); take(a); } fn main() {}",
        &["use of moved value: `a`", "help:", "`T: Copy`"],
    );
    check(
        "#[derive(Eq)] struct S {} fn main() { let a = S {}; let b = a; a == b; }",
        &["use of moved value: `a`"],
    );
    check(
        "struct S {} fn main() { let a = S {}; let b = a; assert_eq!(b, a); }",
        &["use of moved value: `a`"],
    );
    check(
        "fn f<T: Clone>(x: &T) -> T { *x } fn main() {}",
        &["cannot move a value of type `T` out of a reference"],
    );
}

#[test]
fn copy() {
    check(
        "struct S { a: i32, v: Vec<i32> }\nimpl Copy for S {} fn main() {}",
        &[
            "cannot implement `Copy` for `S`",
            "the type `Vec<i32>` of the field `v`",
            "test.ad:2:6\n",
        ],
    );
    check(
        "struct S<T> { x: T } impl<T> Copy for S<T> {} fn main() {}",
        &[
            "cannot implement `Copy` for `S<T>`",
            "the type `T` of the field `x`",
            "help:",
            "`T: Copy`",
        ],
    );
    check(
        "struct A {} struct B { a: A } impl Copy for B {} fn main() {}",
        &[
            "the type `A` of the field `a`",
            "help:",
            "add `#[derive(Copy)]` to `A`",
        ],
    );
    for ty in ["Vec<i32>", "Box<i32>", "System::DateTime"] {
        check(
            &format!("impl Copy for {ty} {{}} fn main() {{}}"),
            &[
                "cannot implement `Copy` for",
                "help:",
                "only for the structs and the enums in the program",
            ],
        );
    }
    // 標準ライブラリの型にも、参照先を共有するものがある
    for item in [
        "impl Copy for std::embed::Dir {}",
        "impl<T> Copy for std::collections::HashSet<T> {}",
        "impl Copy for std::json::Value {}",
    ] {
        check(
            &format!("{item} fn main() {{}}"),
            &[
                "cannot implement `Copy` for",
                "help: only the standard library can implement it, because",
            ],
        );
    }
}

#[test]
fn implementation() {
    let in_std = "it is implemented in the standard library";
    check(
        "impl Eq for i32 { fn eq(&self, other: &i32) -> bool { true } } fn main() {}",
        &[
            "conflicting implementations of the trait `Eq` for `i32`",
            "help:",
            in_std,
            "test.ad:1:6\n",
        ],
    );
    check(
        "impl Clone for string { fn clone(&self) -> string { *self } } fn main() {}",
        &[
            "conflicting implementations of the trait `Clone` for `string`",
            "help:",
            in_std,
        ],
    );
    check(
        "impl Copy for i32 {} fn main() {}",
        &[
            "conflicting implementations of the trait `Copy`",
            "help:",
            in_std,
        ],
    );
    check(
        "impl Eq for System::DayOfWeek { fn eq(&self, other: &Self) -> bool { true } } fn main() {}",
        &[
            "conflicting implementations of the trait `Eq` for `DayOfWeek`",
            "help:",
            in_std,
        ],
    );
    check(
        "struct S {} impl Default for Vec<S> { fn default() -> Vec<S> { Vec::new() } } fn main() {}",
        &[
            "conflicting implementations of the trait `Default` for `Vec<S>`",
            "help:",
            in_std,
        ],
    );
    check(
        "struct S {} impl Eq for S {} fn main() {}",
        &["missing: `eq`"],
    );
    check(
        "use std::cmp::Ordering; struct S {} impl Ord for S { fn cmp(&self, other: &S) -> Ordering { Ordering::Equal } } fn main() {}",
        &[
            "the trait `Eq` is not implemented for `S`",
            "help:",
            "`Eq` is a supertrait of `Ord`",
        ],
    );
    check(
        "struct S {} impl Eq for S { fn eq(&self, other: S) -> bool { true } } fn main() {}",
        &[
            "the type of `eq` is different",
            "help:",
            "expected `fn eq(&self, &S) -> bool`",
        ],
    );
    check(
        "impl std::cmp::Ordering { fn f() {} } fn main() {}",
        &["cannot write `impl` for `Ordering`", "standard library"],
    );
    check(
        "trait A { fn eq(&self, x: &Self) {} } impl A for i32 {} fn main() {\n1.eq(&1); }",
        &[
            "is ambiguous: `A::eq` and `Eq::eq` are applicable",
            "test.ad:2:3\n",
        ],
    );
}
