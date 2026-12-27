use super::check;

const VARIABLE: &str = "a function cannot use the variables of the function outside of it";

#[test]
fn outer_variable() {
    check(
        "fn main() { let x = 1; fn f() -> i32 { x } f(); }",
        &[
            "cannot find value `x` in this scope",
            "test.ad:1:40\n",
            VARIABLE,
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { let x = || 1; fn f() -> i32 { x() } f(); }",
        &[
            "cannot find function `x` in this scope",
            "test.ad:1:43\n",
            VARIABLE,
            "due to 1 previous error",
        ],
    );
    // クロージャの中の関数からも、2つ外側の関数の変数は使えない
    check(
        "fn main() { let x = 1; let c = |y| { fn f() -> i32 { fn g() -> i32 { x } g() } y + f() }; c(1); }",
        &[
            "cannot find value `x` in this scope",
            VARIABLE,
            "due to 1 previous error",
        ],
    );
}

#[test]
fn outer_generics() {
    check(
        "fn f<T>(a: T) { fn g(b: T) {} g(a); }\nfn main() { f(1); }",
        &[
            "cannot find struct, variant or union type `T` in this scope",
            "test.ad:1:25\n",
            "a function cannot use the generic parameters of the function outside of it: declare `T` again",
            "due to 1 previous error",
        ],
    );
    check(
        "struct S {}\nimpl S { fn f(&self) { fn g(s: Self) {} } }\nfn main() {}",
        &[
            "`Self` is only available in impls",
            "test.ad:2:32\n",
            "due to 1 previous error",
        ],
    );
    check(
        "struct S {}\nimpl S { fn f(&self) { fn g(&self) {} } }\nfn main() {}",
        &[
            "`self` parameter is only allowed in methods",
            "test.ad:2:30\n",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn scope() {
    check(
        "fn main() { { fn f() {} } f(); }",
        &["cannot find function `f` in this scope", "test.ad:1:27\n"],
    );
    check(
        "fn main() { fn f() {}\nfn f() {} }",
        &["the name `f` is defined multiple times", "test.ad:2:1\n"],
    );
    check(
        "fn main() { loop { fn f() { break; } } }",
        &["cannot `break` outside of a loop", "test.ad:1:29\n"],
    );
}

#[test]
fn body() {
    // 使っていない関数の本体も調べる
    check(
        "fn main() { fn f(x: i32) -> string { x } }",
        &[
            "expected `string`, found `i32`",
            "test.ad:1:38\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { f(); }\nfn f() -> i32 { fn g() {} }",
        &[
            "expected `i32`, found `()`",
            "test.ad:2:17\n",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn unsupported_items() {
    for item in [
        "struct S { x: i32 }",
        "enum E { A, B }",
        "trait T { fn f(&self); }",
        "impl S { fn f(&self) {} }",
        "mod m { fn f() {} }",
        "extern { struct S {} }",
    ] {
        let keyword = item.split(' ').next().unwrap();
        check(
            &format!("fn main() {{ {item} }}"),
            &[
                &format!("`{keyword}` cannot be used in a function"),
                "test.ad:1:13\n",
                "move it out of the function",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "fn main() { pub fn f() {} f(); }",
        &[
            "`pub` cannot be used in a function",
            "test.ad:1:13\n",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn incomplete() {
    for source in [
        "fn main() { fn }",
        "fn main() { fn f }",
        "fn main() { fn f( }",
        "fn main() { fn f() }",
        "fn main() { fn f() { }",
        "fn main() { struct }",
        "fn main() { pub }",
    ] {
        check(source, &["test.ad:1:"]);
    }
}
