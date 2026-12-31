//! 関数の中の`struct`、`enum`、`trait`、`impl`、`type`

use super::check;

/// 書いたブロックの外では、使えない
#[test]
fn scope() {
    for source in [
        "fn main() { { struct S {} } let _s = S {}; }",
        "fn main() { { type S = i32; } let _s: S = 1; }",
        "fn f() { struct S {} }\nfn main() { let _s = S {}; }",
    ] {
        check(
            source,
            &["cannot find struct, variant or union type `S` in this scope"],
        );
    }
    check(
        "fn main() { { enum S { A } } let _s = S::A; }",
        &["use of undeclared crate or module `S`", "test.ad:1:39\n"],
    );
    check(
        "fn main() { { trait T {} } fn f<X: T>(x: X) {} }",
        &["cannot find the trait `T` in this scope", "test.ad:1:36\n"],
    );
    check(
        "fn main() { struct S {}\nenum S { A } }",
        &["the name `S` is defined multiple times", "test.ad:2:1\n"],
    );
}

/// トレイトの関数も、書いたブロックの外では使えない
#[test]
fn trait_scope() {
    check(
        "fn f() { trait Show { fn show(&self); } impl Show for i32 { fn show(&self) {} } }
fn main() { 1.show(); }",
        &[
            "no method named `show` found",
            "test.ad:2:15\n",
            "it is a function of the trait `Show`, which can be used only in the block where it is written",
        ],
    );
    let output = check(
        "fn f() { trait Show { fn show(&self); } }
fn g<T: Display>(x: T) { x.show(); }
fn main() {}",
        &["no method named `show` found for type `T`"],
    );
    assert!(!output.contains("add a bound"), "{output}");
    check(
        "struct S {}
fn f() { impl Display for S { fn to_string(&self) -> string { \"\" } } }
fn g() { impl Display for S { fn to_string(&self) -> string { \"\" } } }
fn main() {}",
        &[
            "conflicting implementations of the trait `Display` for `S`",
            "test.ad:3:15\n",
        ],
    );
}

/// 外側の関数の変数、型引数、`Self`は使えない
#[test]
fn outer_names() {
    check(
        "fn main() { let x = 1; struct S {} impl S { fn f(&self) -> i32 { x } } S {}.f(); }",
        &[
            "cannot find value `x` in this scope",
            "test.ad:1:66\n",
            "an item in a function cannot use the variables of the function",
        ],
    );
    check(
        "fn f<T>(a: T) { struct S { x: T } }\nfn main() {}",
        &[
            "cannot find struct, variant or union type `T` in this scope",
            "test.ad:1:31\n",
            "an item in a function cannot use the generic parameters of the function: declare `T` again",
            "due to 1 previous error",
        ],
    );
    check(
        "struct S {}\nimpl S { fn f(&self) { struct T { s: Self } } }\nfn main() {}",
        &[
            "`Self` is only available in impls",
            "test.ad:2:38\n",
            "write the name of the type instead",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { loop { struct S {} impl S { fn f(&self) { break; } } } }",
        &["cannot `break` outside of a loop", "test.ad:1:55\n"],
    );
}

/// 使っていない型の関数の本体も調べる
#[test]
fn body() {
    check(
        "fn main() { struct S {} impl S { fn f(&self) -> i32 { \"\" } } }",
        &["expected `i32`, found `string`", "test.ad:1:55\n"],
    );
    check(
        "fn main() { struct S { s: S } }",
        &["a value of the struct `S` can never be created"],
    );
    check(
        "fn main() { trait T { fn f(&self); } struct S {} impl T for S {} }",
        &["test.ad:1:55\n", "`f`"],
    );
}

/// 同じ名前の型は、書いた関数の名前も表示して区別する
#[test]
fn same_name() {
    check(
        "struct S {}\nfn f(s: S) {}\nfn main() { struct S {} f(S {}); }",
        &[
            "expected `crate::S`, found `crate::main::S`",
            "test.ad:3:27\n",
        ],
    );
}

#[test]
fn unsupported_items() {
    for item in ["mod m { fn f() {} }", "extern { struct S {} }"] {
        let keyword = item.split(' ').next().unwrap();
        for attr in ["", "#[derive(Copy)] "] {
            check(
                &format!("fn main() {{ {attr}{item} }}"),
                &[
                    &format!("`{keyword}` cannot be used in a function"),
                    &format!("test.ad:1:{}\n", 13 + attr.len()),
                    "move it out of the function",
                    "due to 1 previous error",
                ],
            );
        }
    }
    for item in ["fn f() {}", "struct S {}", "enum E { A }", "type A = i32;"] {
        check(
            &format!("fn main() {{ pub {item} }}"),
            &[
                "`pub` cannot be used in a function",
                "test.ad:1:13\n",
                "the items in a function can be used only in the same block",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "fn main() { class C {} }",
        &[
            "`class` must be inside an extern block",
            "write `struct` to define your own type",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn attribute() {
    for item in ["fn f() {}", "struct S {}"] {
        check(
            &format!("fn main() {{ #[test] {item} }}"),
            &[
                "`#[test]` cannot be used in a function",
                "test.ad:1:15\n",
                "move the test out of the function",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "fn main() { #[derive(Copy)] let x = 1; println!(x); }",
        &[
            "expected an item, found `let`",
            "test.ad:1:29\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { #[derive(Copy)] fn f() {} }",
        &["`derive` can be used only for the structs and the enums"],
    );
    check(
        "fn main() { # # }",
        &["expected `[`, found `#`", "due to 1 previous error"],
    );
}

#[test]
fn incomplete() {
    for source in [
        "fn main() { struct }",
        "fn main() { struct S }",
        "fn main() { struct S(i32) }",
        "fn main() { struct S { x: }",
        "fn main() { enum }",
        "fn main() { enum E { A, }",
        "fn main() { trait }",
        "fn main() { trait T { fn f( }",
        "fn main() { impl }",
        "fn main() { impl S",
        "fn main() { type A }",
        "fn main() { type A = }",
        "fn main() { pub }",
        "fn main() { #[ }",
        "fn main() { #[derive }",
        "fn main() { #[derive(Copy)] }",
    ] {
        check(source, &["test.ad:1:"]);
    }
}

/// 深く入れ子にしても、コンパイラのスタックがあふれない
#[test]
fn nested_too_deeply() {
    let depth = 2000;
    check(
        &format!(
            "struct S {{}} fn main() {{ {}{} }}",
            "impl S { fn f() { ".repeat(depth),
            "} } ".repeat(depth)
        ),
        &["the code is nested too deeply", "due to 1 previous error"],
    );
}
