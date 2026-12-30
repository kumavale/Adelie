use super::check;

/// `main`の外に`items`があるプログラム
#[track_caller]
fn check_items(items: &str, expects: &[&str]) {
    check(&format!("{items} fn main() {{}}"), expects);
}

/// 使う側の誤り
#[track_caller]
fn check_main(body: &str, expects: &[&str]) {
    let items = "type N = i32; type P<T> = (T, T); type V = Vec<i32>; type O<T> = Option<T>; type S = R<i32>; struct R<T> { x: T }";
    check(&format!("{items}\nfn main() {{ {body} }}"), expects);
}

#[test]
fn declaration() {
    check_items("type A;", &["expected `=`, found `;`", "test.ad:1:7\n"]);
    check_items("type A = ;", &["expected a type, found `;`"]);
    check_items(
        "type A = i32",
        &["expected `;`, found `fn`", "due to 1 previous error"],
    );
    check_items("type = i32;", &["expected an item, found `type`"]);
    check_items(
        "type A = &mut i32;",
        &[
            "a type alias cannot be a `&mut` reference",
            "test.ad:1:10\n",
            "help: write `&mut` where the type alias is used",
        ],
    );
    check_items(
        "type A<T> = T;",
        &["the type alias `A` is the same as `T`", "test.ad:1:13\n"],
    );
    check_items("type A = _;", &["the placeholder `_` is not allowed"]);
    check_items("type A = Self;", &["`Self` is only available in impls"]);
    check_items(
        "type A<T: Copy> = (T, T);",
        &[
            "bounds are not allowed for a type alias",
            "test.ad:1:7\n",
            "help: write them on the functions that use the type",
        ],
    );
    check_items(
        "type A<T> = T::Item;",
        &["cannot find the associated type `Item` of `T`"],
    );
    check_items(
        "type A = i32; struct A { x: i32 }",
        &["the name `A` is defined multiple times", "test.ad:1:15\n"],
    );
    check_items(
        "#[link(name=\"a.dll\")] extern { type A = i32; }",
        &[
            "a type alias cannot be declared in an extern block",
            "help: declare it outside",
        ],
    );
    check_items(
        "#[derive(Clone)] type A = i32;",
        &["`derive` can be used only for the structs and the enums"],
    );
    check(
        "fn main() { type A = i32; }",
        &[
            "`type` cannot be used in a function",
            "test.ad:1:13\n",
            "help: move it out of the function",
        ],
    );
}

/// 使っていない別名も調べる
#[test]
fn target() {
    check_items(
        "type A = Missing1;",
        &["`Missing1` in this scope", "test.ad:1:10\n"],
    );
    check_items("type A = Clone;", &["expected type, found trait `Clone`"]);
    check_items("type A = std::fs;", &["found module `std::fs`"]);
    check_items("type A = Vec;", &["missing generics for `Vec`"]);
    check_items(
        "mod m { struct S { x: i32 } } type A = m::S;",
        &["struct `S` is private"],
    );
}

#[test]
fn cycle() {
    for (items, name) in [
        ("type A = A;", "A"),
        ("type A = Vec<A>;", "A"),
        ("type A = (A, A);", "A"),
        ("type A = B; type B = C; type C = A;", "A"),
        ("type A = A::B;", "A"),
        ("use self::A as B; type A = B;", "A"),
        ("type A<T> = Option<A<T>>;", "A"),
    ] {
        check_items(
            items,
            &[
                &format!("the type alias `{name}` refers to itself"),
                "due to 1 previous error",
            ],
        );
    }
    check(
        "type A = A::B; type C = A; fn main() { let a = C::f(); match a { A { x } => x } }",
        &["the type alias `A` refers to itself"],
    );
}

/// たどる深さと、型の大きさを制限しないと、コンパイラが止まらなくなる
#[test]
fn too_large() {
    let chain = |target: &str| {
        let aliases = (1..2000).map(|i| format!("type A{i} = A{};\n", i - 1));
        format!("type A0 = {target};\n{}", aliases.collect::<String>())
    };
    check(
        &format!("{}fn main() {{ A1999::Some(1); }}", chain("Option<i32>")),
        &["the type aliases are nested too deeply"],
    );
    let reversed = (0..2000).map(|i| format!("type A{i} = A{};\n", i + 1));
    check_items(
        &format!("{}type A2000 = i32;", reversed.collect::<String>()),
        &["the type aliases are nested too deeply"],
    );
    let doubled = (1..60).map(|i| format!("type A{i} = (A{0}, A{0});\n", i - 1));
    check_items(
        &format!("type A0 = i32;\n{}", doubled.collect::<String>()),
        &["the type `A9` is too large"],
    );
    let nested = format!("{}i32{}", "D<".repeat(60), ">".repeat(60));
    check_items(
        &format!("type D<T> = (T, T); type A = {nested};"),
        &["the type `D` is too large"],
    );
}

#[test]
fn usage() {
    check_main("let a: P = (1, 2);", &["missing generics for `P`"]);
    check_main(
        "let a: P<i32, i32> = (1, 2);",
        &["`P` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check_main("let a: N<i32> = 1;", &["`N` takes no generic arguments"]);
    check_main(
        "let a: P<&mut i32> = 1;",
        &["cannot use a `&mut` reference as a generic argument of `P`"],
    );
    check_main("let a: N = \"x\";", &["expected `i32`, found `string`"]);
    check_main(
        "let a: P<i32> = (1, \"x\");",
        &["expected `(i32, i32)`, found `(i32, string)`"],
    );
    check_main("N::f();", &["no method named `f` found for type `i32`"]);
    check_main("let a = N;", &["cannot find value `N` in this scope"]);
    check_main("let a = N(1);", &["cannot find function `N` in this scope"]);
    check_main("let a = N { x: 1 };", &["`i32` is not a struct"]);
    check_main(
        "match 1 { N => (), _ => () }",
        &["expected an enum value or a struct, found type alias `N`"],
    );
}

/// 別名に書いた型引数は、型に属する関数などでも使われる
#[test]
fn type_arguments() {
    check_main(
        "let mut v = V::new(); v.push(\"x\");",
        &["expected `i32`, found `string`"],
    );
    check_main("O::<string>::Some(1);", &["expected `string`, found"]);
    check_main(
        "O::<string, i32>::Some(1);",
        &["`O` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check_main("S { x: \"a\" };", &["expected `i32`, found `string`"]);
    check_main(
        "let r = R { x: true }; let S { x } = r;",
        &["expected `R<bool>`, found `R<i32>`"],
    );
    check_main(
        "let r = R { x: 1 }; let S::<i32> { x } = r;",
        &["`S` takes no generic arguments"],
    );
}

#[test]
fn items() {
    check_items(
        "type A = S; struct S { x: i32 } impl A { fn f() {} }",
        &[
            "cannot write `impl` for the type alias `A`",
            "test.ad:1:38\n",
            "help: write the name of the type itself",
        ],
    );
    check_items(
        "type A = i32; fn f<T: A>(x: T) {}",
        &["expected a trait, found type alias `A`"],
    );
    check_items(
        "type A = i32; impl A for i32 {}",
        &["expected a trait, found type alias `A`"],
    );
    check_items(
        "type A = S; #[derive(Clone)] struct S { x: i32 } impl Clone for A { fn clone(&self) -> A { A { x: 1 } } }",
        &["conflicting implementations of the trait `Clone` for `S`"],
    );
    check_items(
        "type A = i32; use A::*;",
        &["`A` is not a module or an enum"],
    );
    check(
        "mod m { type A = i32; } fn main() { let a: m::A = 1; }",
        &["type alias `A` is private"],
    );
    check(
        "mod m { struct S { x: i32 } pub type A = S; } fn main() { m::A { x: 1 }; }",
        &["field `x` of struct `S` is private"],
    );
}
