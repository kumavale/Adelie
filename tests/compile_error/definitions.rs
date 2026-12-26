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
        &["`main` can only return `()`", "test.ad:1:14\n"],
    );
    check(
        "fn main() -> Result<(), string> { Ok(()) }",
        &["`main` can only return `()`"],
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
        &["`f` is defined multiple times", "test.ad:1:34\n"],
    );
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
    check_params("self b: i32", &["error[E0009]", "test.ad:2:6\n"]);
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
