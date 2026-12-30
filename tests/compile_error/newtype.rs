//! フィールドが1つの構造体`struct Meters(f64);`

use super::check;

const ONE: &str = "due to 1 previous error";

/// `items`と、`main`の本体`body`にある、1つのエラー
fn check_program(items: &str, body: &str, expect: &[&str]) {
    let header = "#[derive(Copy, Add)] struct M(f64); struct P { x: i32 } struct W<T>(T);";
    check(
        &format!("{header}\n{items}\nfn main() {{\n{body}\n}}"),
        &[expect, &[ONE]].concat(),
    );
}

#[test]
fn declarations() {
    let count = "the names of the fields can be omitted only if the struct has exactly one field";
    check_program(
        "struct A(i32, i32);",
        "",
        &[
            count,
            "help: write the names of the fields: `struct Point { x: i32, y: i32 }`",
            "test.ad:2:9\n",
        ],
    );
    let cases: [(&str, &[&str]); 10] = [
        (
            "struct A();",
            &[count, "help: write `{ }` instead: `struct A {}`"],
        ),
        (
            "struct A;",
            &[
                "error[E0001]: expected `{`, found `;`",
                "help: write `{ }` even if there are no fields: `struct A {}`",
            ],
        ),
        (
            "struct A(x: i32);",
            &[
                "a field in `( )` cannot have a name",
                "help: write the fields in `{ }` instead: `struct A { x: .. }`",
            ],
        ),
        ("struct A(i32)", &["expected `;`, found `fn`"]),
        (
            "struct A(i32 i32);",
            &["error[E0001]: expected `)`, found `i32`"],
        ),
        ("struct A(5);", &["error[E0002]"]),
        (
            "struct A(&mut i32);",
            &["cannot store a `&mut` reference in the field `0`"],
        ),
        (
            "struct A(A);",
            &[
                "a value of the struct `A` can never be created, because its field `0` always needs another `A`",
            ],
        ),
        (
            "struct A(i32); fn A() {}",
            &["error[E0005]: the name `A` is defined multiple times"],
        ),
        (
            "fn A() {} struct A(i32);",
            &["error[E0005]: the name `A` is defined multiple times"],
        ),
    ];
    for (items, expect) in cases {
        check_program(items, "", expect);
    }
    check_program(
        "#[link(name = \"mscorlib.dll\")] extern { struct A(i32); }",
        "",
        &["the fields of a .NET struct must have names"],
    );
}

#[test]
fn values() {
    let braces = "the fields of the struct `M` must be written in `( )`";
    let cases: [(&str, &[&str]); 13] = [
        ("M(\"a\");", &["expected `f64`, found `string`"]),
        ("M();", &["this value has 0 fields, but `M` has 1 field"]),
        (
            "M(1.0, 2.0);",
            &["this value has 2 fields, but `M` has 1 field"],
        ),
        (
            "M { value: 1.0 };",
            &[braces, "help: write `M(..)`", "test.ad:4:1\n"],
        ),
        ("let M { .. } = M(1.0);", &[braces, "test.ad:4:5\n"]),
        ("match M(1.0) { M => () }", &[braces, "test.ad:4:16\n"]),
        (
            "let M(_a, _b) = M(1.0);",
            &["this pattern has 2 fields, but `M` has 1 field"],
        ),
        (
            "let M(1.0) = M(1.0);",
            &["the pattern of `let` must match all of the values, but `M(_)` is not covered"],
        ),
        ("M(1.0).1;", &["error[E0015]: no field `1` on type `M`"]),
        ("M::new(1.0);", &["help: write its value in `( )`: `M(..)`"]),
        (
            "P(1);",
            &["help: write the names of its fields: `P { .. }`"],
        ),
        (
            "let M = 1;",
            &["`M` is a struct, not a variable", "test.ad:4:5\n"],
        ),
        (
            "W::<i32, i32>(1);",
            &["`W` takes 1 generic argument but 2 generic arguments were supplied"],
        ),
    ];
    for (body, expect) in cases {
        check_program("", body, expect);
    }
    check_program(
        "type A<T> = W<T>;",
        "A::<i32, i32>(1);",
        &["`A` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check_program(
        "type A = W<i32>;",
        "A(\"a\");",
        &["expected `i32`, found `string`"],
    );
    check_program("type A = M;", "let A { .. } = M(1.0);", &["`A(..)`"]);
}

/// フィールドが見えない場所では、値を作ることも、パターンで取り出すこともできない
#[test]
fn visibility() {
    let items = "mod a { pub struct Id(i32); pub type Alias = Id; pub fn make() -> Id { Id(1) } struct Own(pub i32); }";
    let private = "error[E0031]: field `0` of struct `Id` is private";
    let bodies = [
        "a::Id(1);",
        "a::Alias(1);",
        "let _f = a::Id;",
        "let a::Id(_x) = a::make();",
        "a::make().0;",
    ];
    for body in bodies {
        check_program(items, body, &[private]);
    }
    check_program(
        items,
        "a::Own(1);",
        &["error[E0031]: struct `Own` is private"],
    );
}

#[test]
fn calculations() {
    let cases: [(&str, &[&str]); 6] = [
        (
            "M(1.0) + 1.0;",
            &[
                "no implementation for `M` + `f64`",
                "help: both operands of `+` must have the same type",
            ],
        ),
        (
            "M(1.0) - M(1.0);",
            &[
                "no implementation for `M` - `M`",
                "help: add `#[derive(Sub)]` to `M`",
            ],
        ),
        (
            "M(1.0) * 2.0;",
            &[
                "no implementation for `M` * `{float}`",
                "help: add `#[derive(Mul)]` to `M`",
            ],
        ),
        (
            "M(1.0) * M(2.0);",
            &[
                "no implementation for `M` * `M`",
                "help: implement the trait: `impl std::ops::Mul for M { .. }`",
            ],
        ),
        (
            "M(1.0) | M(2.0);",
            &["help: implement the trait: `impl std::ops::BitOr for M { .. }`"],
        ),
        (
            "M(1.0) % M(2.0);",
            &["help: implement the trait: `impl std::ops::Rem for M { .. }`"],
        ),
    ];
    for (body, expect) in cases {
        check_program("", body, expect);
    }
    check_program(
        "#[derive(Copy, Add)] struct Feet(f64);",
        "M(1.0) + Feet(1.0);",
        &["no implementation for `M` + `Feet`"],
    );
    check_program(
        "#[derive(Mul, Copy)] struct A(i32);",
        "A(1) * A(2);",
        &["help: the right operand of `*` must be `i32`"],
    );
}

#[test]
fn derive() {
    let cases: [(&str, &[&str]); 6] = [
        (
            "#[derive(Sub)] struct A(string);",
            &[
                "cannot derive `Sub` for `A`, because the type `string` of the field `0` does not implement it",
            ],
        ),
        (
            "#[derive(Neg)] struct A(u32);",
            &[
                "cannot derive `Neg` for `A`, because the type `u32` of the field `0` does not implement it",
            ],
        ),
        (
            "#[derive(Mul)] struct A(P);",
            &[
                "cannot derive `Mul` for `A`, because the type `P` of the field `0` does not implement it",
            ],
        ),
        (
            "#[derive(Rem)] struct A(i32);",
            &["the trait `Rem` cannot be derived"],
        ),
        (
            "#[derive(From)] struct A(i32);",
            &["`From` cannot be derived for `A`"],
        ),
        (
            "#[derive(Add)] struct A(i32); impl std::ops::Add for A { fn add(self, other: A) -> A { other } }",
            &["conflicting implementations of the trait `Add` for `A`"],
        ),
    ];
    for (items, expect) in cases {
        check_program(items, "", expect);
    }
    for item in ["struct A { x: i32 }", "enum A { B(i32) }"] {
        check_program(
            &format!("#[derive(Neg)] {item}"),
            "",
            &[
                "`Neg` can be derived only for a struct that has one field without a name, such as `struct Meters(f64);`",
                "help: implement the trait: `impl std::ops::Neg for A { .. }`",
            ],
        );
    }
}
