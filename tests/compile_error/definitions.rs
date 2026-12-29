use super::check;

#[test]
fn main_function() {
    check("", &["`main` function not found in `test.ad`"]);
    check(
        "fn foo() {} mod a { fn main() {} }",
        &["`main` function not found in `test.ad`"],
    );
    check(
        "fn main(a: i32) {}",
        &["`main` cannot take arguments", "test.ad:1:8\n"],
    );
    check(
        "fn main() -> i32 { 1 }",
        &[
            "`main` can only return `()` or `Result<(), E>`",
            "test.ad:1:14\n",
        ],
    );
    check(
        "fn main() -> Result<i32, string> { Ok(1) }",
        &["`main` can only return `()` or `Result<(), E>`"],
    );
    check(
        "type R = (i32, string); fn main() -> R { (1, \"x\") }",
        &["`main` can only return `()` or `Result<(), E>`"],
    );
    check(
        "enum E { A(i32) } fn main() -> Result<(), E> { Ok(()) }",
        &[
            "the trait `Display` is not implemented for `E`",
            "test.ad:1:32\n",
            "help: the error that `main` returns is shown with `Display`",
        ],
    );
    check(
        "fn main() -> Result<(), string> { println!(1); }",
        &[
            "expected `Result<(), string>`, found `()`",
            "help: write `Ok(())` at the end of the function",
        ],
    );
}

#[test]
fn duplicated() {
    check(
        "struct A {} struct A {} fn main() {}",
        &["`A` is defined multiple times", "test.ad:1:13\n"],
    );
    check(
        "struct A {} impl A { fn f() {} } impl A { fn f() {} } fn main() {}",
        &["`f` is defined multiple times", "test.ad:1:46\n"],
    );
    check(
        "enum A { X, Y } impl A { fn f() {} } impl A {\nfn g() {}\nfn f() {} } fn main() {}",
        &["`f` is defined multiple times", "test.ad:3:4\n"],
    );
    for fields in ["", "(i32)"] {
        check(
            &format!(
                "enum A {{ X{fields} }} impl A {{\nfn f() {{}}\npub fn X() {{}} }} fn main() {{}}"
            ),
            &["`X` is defined multiple times", "test.ad:3:8\n"],
        );
    }
    check(
        "struct A {} enum A {} fn main() {}",
        &["`A` is defined multiple times", "test.ad:1:13\n"],
    );
    check(
        "enum A {} struct A {} fn main() {}",
        &["`A` is defined multiple times", "test.ad:1:11\n"],
    );
    check(
        "struct A {} impl A { fn a() {} fn a() {} } fn main() {}",
        &["`a` is defined multiple times"],
    );
}

#[test]
fn enum_numbers() {
    let message = "the number of `B` is `1`, which is already used by `A`";
    check(
        "enum E { A = 1, B = 1 } fn main() {}",
        &[message, "test.ad:1:21\n"],
    );
    check(
        "enum E { A = 1, C = 0, B } fn main() {}",
        &[message, "test.ad:1:24\n"],
    );
    check(
        "enum E { A = -2147483649 } fn main() {}",
        &["literal out of range for `i32`", "test.ad:1:14\n"],
    );
    check(
        "enum E { A = -x, B } fn main() {}",
        &[
            "expected an integer, found `x`",
            "test.ad:1:15\n",
            "due to 1 previous error",
        ],
    );
}

/// 継承と、中に書く`class`や`impl`は、`extern`のクラスだけで使える
#[test]
fn struct_body() {
    for source in [
        "struct A: A { x: i32 }",
        "struct B {} struct A: B { x: i32 }",
        "struct A: i32 {}",
    ] {
        let source = format!("{source} fn main() {{}}");
        check(
            &source,
            &[
                "a struct cannot inherit from another type",
                "help: add a field",
            ],
        );
    }
    check(
        "struct A { x: i32, impl A { fn f() {} } } fn main() {}",
        &["expected an identifier, found `impl`", "test.ad:1:20\n"],
    );
}

/// 継承元を調べ続けて、スタックがあふれていた
#[test]
fn cyclic_inheritance() {
    let check = |classes: &str, messages: &[&str]| {
        let source = format!(
            "#[link(name=\"System.Runtime.dll\")] extern {{ mod Foo {{\n{classes}\nimpl A {{ fn f(&self) {{}} }} }} }}
            fn f(a: Foo::A) {{ a.g(); a.h; }} fn main() {{}}"
        );
        check(&source, messages);
    };
    check(
        "class A : A {}",
        &["the class `A` inherits from itself", "test.ad:2:7\n"],
    );
    check(
        "class A : B {} class B : A {}",
        &["the class `A` inherits from itself", "test.ad:2:7\n"],
    );
    check(
        "class A : B {} class B : C::D {} class C : B { class D : C {} }",
        &["the class `B` inherits from itself", "test.ad:2:22\n"],
    );
    let classes: String = (0..600)
        .map(|i| format!("class C{i} : C{} {{}}\n", i + 1))
        .collect();
    check(
        &format!("class A : C0 {{}}\n{classes}class C600 {{}}"),
        &["the class `A` has too many base classes", "test.ad:2:7\n"],
    );
}

#[test]
fn attributes() {
    check(
        "#[foo(a = \"b\")] fn main() {}",
        &["cannot find attribute `foo` in this scope", "test.ad:1:3\n"],
    );
    check(
        "#[inline] fn main() {}",
        &["cannot find attribute `inline` in this scope"],
    );
    check(
        "#[lang(name = \"Box\")] struct A {} fn main() {}",
        &["cannot find attribute `lang`"],
    );
    check(
        "fn main() {} mod a { #[derive(Eq)] }",
        &["expected an item, found `}`"],
    );
    check(
        "fn main() {} #[derive(Eq)]",
        &["expected an item, found end of file"],
    );
    check(
        "#[link(name = \"a.dll\")] struct A {} fn main() {}",
        &[
            "`#[link(..)]` can be used only for an `extern` block",
            "test.ad:1:3\n",
        ],
    );
}

#[test]
fn undefined_type() {
    check(
        "fn main() {\n    let a: Foo;\n}\n",
        &["error[E0016]", "`Foo`", "test.ad:2:12\n"],
    );
    check(
        "fn f(a: Box<Foo>) {} fn main() {}",
        &["error[E0016]", "test.ad:1:13\n"],
    );
}

#[test]
fn self_outside_of_impl() {
    check(
        "fn f(&self) {} fn main() {}",
        &["only allowed in methods", "test.ad:1:7\n"],
    );
    check(
        "fn f(mut self) {} fn main() {}",
        &["only allowed in methods", "test.ad:1:10\n"],
    );
}

#[test]
fn self_param() {
    let check_params = |params: &str, expect: &[&str]| {
        check(
            &format!("struct S {{}} impl S {{ fn f(\n{params}) {{}} }} fn main() {{}}"),
            expect,
        )
    };
    check_params(
        "a: i32, self",
        &[
            "`self` must be the first parameter",
            "test.ad:2:9\n",
            "due to 1 previous error",
        ],
    );
    check_params(
        "a: i32, &mut self, b: i32",
        &[
            "`self` must be the first parameter",
            "test.ad:2:9\n",
            "due to 1 previous error",
        ],
    );
    check_params(
        "self: S",
        &[
            "the type of `self` cannot be specified",
            "help:",
            "`self`, `&self` or `&mut self`",
            "test.ad:2:5\n",
            "due to 1 previous error",
        ],
    );
    check_params("self b: i32", &["error[E0008]", "test.ad:2:6\n"]);
    check_params(
        "&mut x: i32",
        &[
            "variable declaration cannot be a reference",
            "test.ad:2:1\n",
        ],
    );
    check(
        "#[link(name=\"System.Runtime\")] extern { class A {} impl A { fn f(self) {} } } fn main() {}",
        &["must take `&self` or `&mut self`", "test.ad:1:66\n"],
    );
}

/// `extern`の中の、入れ子のクラス
#[test]
fn nested_classes() {
    let check_classes = |classes: &str, main: &str, expects: &[&str]| {
        check(
            &format!(
                "#[link(name=\"a.dll\")] extern {{ mod A {{\n{classes}\n}} }}\nfn main() {{ {main} }}"
            ),
            expects,
        );
    };
    check_classes(
        "class X { class N {} class N {} } class N {}",
        "",
        &[
            "error[E0005]: the name `N` is defined multiple times",
            "test.ad:2:28\n",
            "due to 1 previous error",
        ],
    );
    check_classes(
        "class X { class N {} } class Y { class N {} } impl Y { fn f(n: Y::N) {} }",
        "let _f = |n: A::X::N| A::Y::f(n);",
        &["expected `Y::N`, found `X::N`", "due to 1 previous error"],
    );
    // 外側のクラスの名前が必要になる
    let outer = "help: write the class that contains it: `X::Y::N`";
    check_classes(
        "class X { class Y { class N {} } }",
        "let _f = |n: A::N| {};",
        &["cannot find struct", "test.ad:4:26\n", outer],
    );
    check_classes(
        "class X { class Y { class N {} impl N { fn f(n: N, y: Y) {} } } }\nimpl X { fn g(n: N) {} }",
        "",
        &["test.ad:3:18\n", outer, "due to 1 previous error"],
    );
    // 基本型と同じ名前でも、別の型になる
    check(
        "#[link(name=\"a.dll\")] extern { mod System { class X { class String {} } } }
        fn main() { let _s: System::X::String = \"a\"; }",
        &["expected `X::String`, found `string`"],
    );
    // 他のエラーだけを報告する
    check(
        "extern { mod A { class X { class N {} } } } fn main() { let _f = |n: A::X::N| {}; }",
        &["specify the `.dll` file", "due to 1 previous error"],
    );
    check(
        "struct S { class N {} impl N { fn f() {} } n: N } fn main() {}",
        &[
            "`class` must be inside an extern block",
            "due to 1 previous error",
        ],
    );
}
