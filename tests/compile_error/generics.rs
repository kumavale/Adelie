use super::check;

#[test]
fn arguments() {
    check(
        "fn f<T>() {} fn main() { f(); }",
        &[
            "type annotations needed for the generic arguments of `f`",
            "help:",
            "`f::<i32>`",
        ],
    );
    check(
        "struct S<T> { v: Vec<T> } fn main() { let s = S { v: Vec::new() }; }",
        &["type annotations needed for `s`", "test.ad:1:43\n"],
    );
    check(
        "struct S<T> { x: i32 } fn main() { S { x: 1 }; }",
        &["type annotations needed for the generic arguments of `S`"],
    );
    check(
        "fn f<T>(x: T) { let v = Vec::new(); f(v); } fn main() {}",
        &["type annotations needed for `v`"],
    );
    check(
        "fn f<T>(x: T) {} fn main() { let g = f; }",
        &["type annotations needed for this function"],
    );
    check(
        "struct S<T> { x: T } fn f(s: S) {} fn main() {}",
        &["missing generics for `S`", "test.ad:1:30\n"],
    );
    check(
        "struct S<T> { x: T } fn f(s: S<i32, i32>) {} fn main() {}",
        &["`S` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check(
        "fn f<T>(x: T) {} fn main() { f::<i32, i32>(1); }",
        &["`f` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check(
        "fn f<T>(x: T) {} fn main() { f::<i32>(\"a\"); }",
        &["error[E0301]", "test.ad:1:39\n"],
    );
    check(
        "fn f<T>(a: T, b: T) {} fn main() { f(1, \"a\"); }",
        &["error[E0301]", "test.ad:1:41\n"],
    );
    check(
        "struct P<T> { a: T, b: T } fn main() { P { a: 1, b: \"a\" }; }",
        &["error[E0301]", "test.ad:1:53\n"],
    );
    check(
        "struct S<T> { x: T } fn main() { let mut s = S { x: 1 }; s.x = \"a\"; }",
        &["error[E0301]", "test.ad:1:58\n"],
    );
    // .NETの型引数にできない型
    let usage = "a `&mut` reference can only be used as a variable, a parameter or a result";
    check(
        "fn f<T>(x: T) {} fn main() { let mut a = 1; f(&mut a); }",
        &["generic argument `T` of `f`", usage],
    );
    check(
        "struct S<T> { x: T } fn main() { let mut a = 1; S { x: &mut a }; }",
        &["generic argument `T` of `S`", usage],
    );
    check(
        "struct S<T> { x: T } fn f(s: S<&mut i32>) {} fn main() {}",
        &["cannot use a `&mut` reference as a generic argument of `S`"],
    );
    check(
        "fn main() { Some(1).map(|x| -> ! { panic!() }); }",
        &["cannot use `!` as the generic argument `U` of `map`: it must have a value"],
    );
}

/// 型引数は、どの型になるか分からないので、どの型でもできることだけができる
#[test]
fn opaque() {
    check(
        "fn f<T>(a: T, b: T) -> T { a + b } fn main() {}",
        &["error[E0307]", "`T` + `T`", "help:", "`T: std::ops::Add`"],
    );
    check(
        "fn f<T>(a: T, b: T) -> bool { a == b } fn main() {}",
        &["error[E0307]", "`T` == `T`", "help:", "`T: Eq`"],
    );
    check(
        "fn f<T>(a: T) { a.foo(); } fn main() {}",
        &["error[E0202]", "`foo` found for type `T`"],
    );
    check(
        "fn f<T>(a: T) { a.x; } fn main() {}",
        &["error[E0202]", "no field `x` on type `T`"],
    );
    check(
        "fn f<T>(a: T) { println!(a); } fn main() {}",
        &["cannot print a value of type `T`", "help:", "`T: Display`"],
    );
    check(
        "fn f<T>(a: T) -> i32 { a } fn main() {}",
        &["error[E0301]", "test.ad:1:24\n"],
    );
    check(
        "fn f<T>() -> T { 1 } fn main() {}",
        &["error[E0301]", "test.ad:1:18\n"],
    );
    check(
        "fn f<T, U>(a: T, b: U) -> T { b } fn main() {}",
        &["error[E0301]", "test.ad:1:31\n"],
    );
    check(
        "fn f<T>(a: T) { a as i32; } fn main() {}",
        &["error[E0308]"],
    );
    check(
        "fn f<T>() { T::new(); } fn main() {}",
        &["error[E0202]", "`new` found for type `T`", "test.ad:1:13\n"],
    );
    check("fn f<T>() { T {}; } fn main() {}", &["error[E0201]", "`T`"]);
    // `Vec`などの、移動する型になることもある
    check(
        "fn g<T>(x: T) {} fn f<T>(x: T) { g(x); g(x); } fn main() {}",
        &["use of moved value: `x`"],
    );
    check(
        "fn f<T>(x: &T) -> T { *x } fn main() {}",
        &["cannot move a value of type `T` out of a reference"],
    );
    check(
        "fn f<T>(v: Vec<T>) -> T { v[0] } fn main() {}",
        &["cannot move a value of type `T` out of `Vec`"],
    );
    check(
        "struct P<T> { a: T } fn f<T>(p: P<T>) { let a = p.a; let q = p; } fn main() {}",
        &["use of moved value: `p.a`"],
    );
}

#[test]
fn declaration() {
    check(
        "fn f<T, T>() {} fn main() {}",
        &[
            "the name `T` is already used for a generic parameter",
            "test.ad:1:9\n",
        ],
    );
    check(
        "struct S<T> { x: T } impl<T> S<T> { fn f<T>() {} } fn main() {}",
        &["the name `T` is already used", "test.ad:1:42\n"],
    );
    check(
        "fn f<T(x: T) {} fn main() {}",
        &["error[E0101]", "test.ad:1:7\n"],
    );
    check(
        "fn f<T>(x: T<i32>) {} fn main() {}",
        &["`T` takes no generic arguments"],
    );
    check(
        "fn f<T>() {} fn g(x: T) {} fn main() {}",
        &["error[E0201]", "`T`", "test.ad:1:22\n"],
    );
    check(
        "fn main<T>() {}",
        &["`main` cannot have generic parameters"],
    );
    check(
        "enum E<T: Copy> { A(T) } fn main() {}",
        &[
            "bounds are not allowed for an enum",
            "help: write them on `impl`, such as `impl<T: Show> E<T>`",
        ],
    );
    check(
        "#[link(name=\"System.Runtime\")] extern { class A<T> {} } fn main() {}",
        &["generic parameters are not allowed in `extern` blocks"],
    );
    for item in [
        "class A where i32: Copy {}",
        "class A {} impl A { fn f() where i32: Copy; }",
    ] {
        check(
            &format!("#[link(name=\"System.Runtime\")] extern {{ {item} }} fn main() {{}}"),
            &["error[E0112]: `where` is not allowed in `extern` blocks"],
        );
    }
}

/// 型引数のない型
#[test]
fn no_parameters() {
    for (item, name) in [
        ("fn f<T>(x: T<i32>) {}", "T"),
        ("fn f<T: A>(x: T::Item<i32>) {}", "T::Item"),
        ("fn f<T: A>() { T::<i32>::g(); }", "T"),
        ("fn f() -> i32 { i32::<i32>::MAX }", "i32"),
        (
            "struct S {} impl S { fn f() { Self::<i32>::g(); } fn g() {} }",
            "S",
        ),
    ] {
        check(
            &format!("trait A {{ type Item; fn g(); }} {item} fn main() {{}}"),
            &[
                "error[E0304]",
                &format!("`{name}` takes no generic arguments"),
                "due to 1 previous error",
            ],
        );
    }
}

#[test]
fn implementation() {
    let check_impl = |im: &str, expect: &[&str]| {
        check(
            &format!("struct S<T, U> {{ x: T, y: U }} {im} {{ fn f() {{}} }} fn main() {{}}"),
            expect,
        )
    };
    check_impl("impl S<T, U>", &["error[E0201]", "`T`"]);
    check_impl("impl<T, U> S", &["missing generics for `S`"]);
    check_impl(
        "impl<T, U, V> S<T, U>",
        &["the generic parameter `V` is not used in `S<T, U>`"],
    );
    // 型引数のない型の場合
    for item in ["struct P {}", "enum P { A }", "enum P { A(i32) }"] {
        check(
            &format!("impl<U> P {{ fn f(u: U) {{}} }} {item} fn main() {{}}"),
            &["the generic parameter `U` is not used in `P`"],
        );
    }
    check(
        "impl<T> Vec<T> { fn f() {} } fn main() {}",
        &["cannot write `impl` for `Vec`"],
    );
    for ty in ["&V", "&&V", "&mut V", "(V, V)"] {
        check(
            &format!("impl {ty} {{ fn f() {{}} }} struct V {{}} fn main() {{}}"),
            &[&format!(
                "error[E0405]: cannot write `impl` for `{ty}`, which is a built-in type"
            )],
        );
    }
}

/// 型引数が大きくなり続ける、同じ型を含む型は、.NETが読み込めない
#[test]
fn expanding_struct() {
    let expect = |name: &str| {
        format!("the struct `{name}` contains itself with generic arguments that grow without end")
    };
    for ty in [
        "Option<Box<A<(T, T)>>>",
        "Option<Box<A<Option<T>>>>",
        "Vec<A<W<T>>>",
        "Option<fn() -> A<W<T>>>",
        "Vec<A<R<T, T>>>",
        "Vec<A<R<i32, T>>>",
        "Option<A<W<T>>>",
        "(Option<A<(T, T)>>, i32)",
    ] {
        check(
            &format!(
                "struct W<T> {{ x: T }} struct R<T, U> {{ x: T, y: U }} fn main() {{}}\nstruct A<T> {{ v: T, next: {ty} }}"
            ),
            &[
                &expect("A"),
                "help:",
                "test.ad:2:8\n",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "enum A<T> { Leaf(T), Node(Box<A<(T, T)>>) } fn main() {}",
        &["the enum `A` contains itself with generic arguments that grow without end"],
    );
    // 別の型を通して含む場合
    check(
        "struct A<T> { x: Vec<B<i32, T>> } struct B<T, U> { x: Vec<A<Vec<U>>>, y: T } fn main() {}",
        &[&expect("A"), &expect("B")],
    );
    check(
        "struct A<T, U> { x: T, y: U, next: Vec<A<U, Option<T>>> } fn main() {}",
        &[&expect("A")],
    );
}

/// 参照を渡す引数に、値を渡した場合
#[test]
fn missing_reference() {
    let functions = "fn f<T>(x: &T) {} fn g<T>(x: &mut Vec<T>) {} fn h(x: &i32) {}";
    for (stmt, message, help) in [
        (
            "f([1]);",
            "expected `&_`, found `[{integer}; 1]`",
            "add `&` to pass a reference to the value",
        ),
        (
            "g(Vec::from([1]));",
            "expected `&mut Vec<_>`, found `Vec<{integer}>`",
            "add `&mut` to pass a reference to the value",
        ),
        (
            "h(1);",
            "expected `&i32`, found `{integer}`",
            "add `&` to pass a reference to the value",
        ),
    ] {
        check(
            &format!("{functions}\nfn main() {{ {stmt} }}"),
            &["error[E0301]", message, help, "test.ad:2:1"],
        );
    }
}
