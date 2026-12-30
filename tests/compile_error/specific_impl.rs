//! `impl Stack<i32>`のような、特定の型だけの`impl`

use super::check;

const ONE: &str = "due to 1 previous error";

/// `items`と、`main`の本体`body`にある、1つのエラー
fn check_program(items: &str, body: &str, expect: &[&str]) {
    let header = "struct S<T> { x: T } struct P<A, B> { a: A, b: B } enum E<T> { A, B(T) } impl<T> S<T> { fn all(&self) {} }";
    check(
        &format!("{header}\n{items}\nfn main() {{\n{body}\n}}"),
        &[expect, &[ONE]].concat(),
    );
}

/// 同じ名前の関数は、両方に当てはまる型がなければ定義できる
#[test]
fn overlap() {
    let f = "error[E0005]: the name `f` is defined multiple times";
    let cases: [(&str, &[&str]); 9] = [
        (
            "impl S<i32> {\nfn all(&self) {} }",
            &[
                "error[E0005]: the name `all` is defined multiple times",
                "help: it is already defined for `S<T>`, and some types are both `S<T>` and `S<i32>`",
            ],
        ),
        (
            "impl S<i32> {\nfn f() {} } impl<T> S<T> { fn f() {} }",
            &[f, "`S<T>` and `S<i32>`"],
        ),
        (
            "impl S<i32> { fn f() {} } impl S<i32> {\nfn f() {} }",
            &[f, "help: it is already defined for `S<i32>`\n"],
        ),
        ("impl S<i32> { fn f() {}\nfn f() {} }", &[f]),
        (
            "impl S<i32> { const F: i32 = 1;\nfn F() {} }",
            &["error[E0005]: the name `F` is defined multiple times"],
        ),
        (
            "impl<T> S<Vec<T>> { fn f() {} } impl S<Vec<i32>> {\nfn f() {} }",
            &[f, "both `S<Vec<T>>` and `S<Vec<i32>>`"],
        ),
        (
            "impl<T> P<T, i32> { fn f() {} } impl<T> P<string, T> {\nfn f() {} }",
            &[f, "both `P<T, i32>` and `P<string, T>`"],
        ),
        (
            "type I = i32; impl S<I> { fn f() {} } mod a { impl super::S<i32> {\nfn f() {} } }",
            &[f],
        ),
        (
            "impl E<i32> {\nfn B() {} }",
            &["error[E0005]: the name `B` is defined multiple times"],
        ),
    ];
    for (items, expect) in cases {
        check_program(items, "", &[expect, &["test.ad:3:"]].concat());
    }
}

#[test]
fn types() {
    let cases: [(&str, &[&str]); 11] = [
        (
            "impl<T, U> S<Vec<T>> { fn f() {} }",
            &[
                "the generic parameter `U` is not used in `S<Vec<T>>`",
                "test.ad:2:12\n",
            ],
        ),
        (
            "impl<I: Iterator> S<I::Item> { fn f() {} }",
            &["the generic parameter `I` is not used in `S<I::Item>`"],
        ),
        (
            "impl<I: Iterator> P<I, I::Item> { fn f() {} }",
            &[
                "cannot use the associated type `I::Item` in the type of an `impl`",
                "help: add a generic parameter for it, such as `T` of `impl<I: Iterator<Item = T>, T>`",
            ],
        ),
        (
            "impl S<i32, i32> { fn f() {} }",
            &["`S` takes 1 generic argument but 2 generic arguments were supplied"],
        ),
        (
            "struct A {} impl A<i32> { fn f() {} }",
            &["`A` takes no generic arguments"],
        ),
        (
            "enum A { B } impl A<i32> { fn f() {} }",
            &["`A` takes no generic arguments"],
        ),
        ("impl S<A> { fn f() {} }", &["error[E0016]", "`A`"]),
        ("impl S<Vec<A>> { fn f() {} }", &["error[E0016]", "`A`"]),
        (
            "impl Option<i32> { fn f() {} }",
            &["cannot write `impl` for `Option`, which is defined in the standard library"],
        ),
        (
            "impl System::Collections::Generic::Stack<i32> { fn f() {} }",
            &["which is a .NET type"],
        ),
        (
            "type A = S<i32>; impl A { fn f() {} }",
            &["cannot write `impl` for the type alias `A`"],
        ),
    ];
    for (items, expect) in cases {
        check_program(items, "", expect);
    }
}

/// 型引数のある`impl`には、定数を書けない
#[test]
fn constants() {
    check_program(
        "impl<T> S<Vec<T>> { const N: i32 = 1; }",
        "",
        &["constants are not supported in the `impl` of a type with generic parameters yet"],
    );
}

#[test]
fn calls() {
    let items = "impl S<i32> { fn f(&self) {} fn make() {} const N: i32 = 1; }\nimpl S<f64> { fn f(&self) {} fn make() {} const N: i32 = 1; }\nimpl<T: Display> S<Vec<T>> { fn show(&self) {} fn with<U>(&self, u: U) {} }\nimpl S<bool> { fn clear(&mut self) { self.x = false; } fn take(self) {} fn at(&self) -> &bool { &self.x } }\nfn unknown<T>() -> S<T> { panic!(); }";
    let only = "help: it is defined only for `S<i32>` and `S<f64>`";
    let ambiguous = |name: &str| {
        format!(
            "cannot decide which `{name}` to use, because the type `S<_>` is not known yet, and it is defined for `S<i32>` and `S<f64>`"
        )
    };
    let cases: [(&str, &[&str]); 13] = [
        (
            "S { x: \"a\" }.f();",
            &["no method named `f` found for type `S<string>`", only],
        ),
        (
            "S::<string>::make();",
            &["no method named `make` found for type `S<string>`", only],
        ),
        ("S::<string>::N;", &["`N`", only]),
        ("unknown().f();", &[&ambiguous("f")]),
        ("S::make();", &[&ambiguous("make")]),
        ("S::N;", &[&ambiguous("N")]),
        ("S::<i64>::f(&S { x: 1i64 });", &[only]),
        (
            "S::<i32>::f(&S { x: 1.5 });",
            &["error[E0012]", "`&S<{float}>`"],
        ),
        (
            "S { x: Vec::from([S { x: 1 }]) }.show();",
            &["the trait `Display` is not implemented for `S<{integer}>`"],
        ),
        (
            "S { x: Vec::from([1]) }.with::<i32, i32>(1);",
            &["`with` takes 1 generic argument but 2 generic arguments were supplied"],
        ),
        (
            "let s = S { x: true }; s.clear();",
            &["error[E0030]", "`clear`"],
        ),
        (
            "let s = S { x: true }; s.take(); s.take();",
            &["use of moved value: `s`"],
        ),
        (
            "let mut s = S { x: true }; let x = s.at(); s.clear(); println!(*x);",
            &["cannot borrow `s` as mutable because it is already borrowed"],
        ),
    ];
    for (body, expect) in cases {
        check_program(items, body, expect);
    }
    // 型引数のままの型には使えない
    check_program(
        "impl S<i32> { fn f(&self) {} } fn g<T>(s: &S<T>) { s.f(); }",
        "",
        &[
            "no method named `f` found for type `S<T>`",
            "help: it is defined only for `S<i32>`\n",
        ],
    );
    check_program(
        "mod a { impl super::S<i32> { fn f(&self) {} } }",
        "S { x: 1 }.f();",
        &["error[E0031]: method `f` is private"],
    );
}
