//! 演算子のトレイト

use super::check;

const ONE: &str = "due to 1 previous error";

#[test]
fn declaration() {
    check(
        "trait A { type T; type T; } fn main() {}",
        &["error[E0005]", "`T`", "test.ad:1:19\n", ONE],
    );
    check(
        "trait A { type T } fn main() {}",
        &["error[E0001]", "expected `;`", "test.ad:1:18\n"],
    );
    check(
        "trait A { type T: Display; } fn main() {}",
        &[
            "bounds of associated types are not supported yet",
            "help:",
            "`where Self::T: Display`",
            "test.ad:1:11\n",
            ONE,
        ],
    );
    check(
        "trait A { type T = i32; } fn main() {}",
        &[
            "default types of associated types are not supported yet",
            ONE,
        ],
    );
    check(
        "trait A { type T; } trait B: A {} fn main() {}",
        &[
            "supertraits with associated types are not supported yet",
            "test.ad:1:30\n",
            ONE,
        ],
    );
    check(
        "trait A { type T; fn f(&self) -> Self::U; } fn main() {}",
        &[
            "cannot find the associated type `U` in this trait",
            "help:",
            "`type U;`",
            "test.ad:1:34\n",
            ONE,
        ],
    );
    check(
        "struct S {} impl S { type T = i32; } fn main() {}",
        &[
            "associated types can be written only in a trait and its implementations",
            "test.ad:1:22\n",
        ],
    );
    check(
        "struct S {} impl S { fn f(x: Self::T) {} } fn main() {}",
        &[
            "`Self::T` can be used only in a trait and its implementations",
            "test.ad:1:30\n",
        ],
    );
}

#[test]
fn implementation() {
    let header = "trait A { type T; fn f(&self) -> Self::T; } struct S {}";
    let check_impl =
        |im: &str, expect: &[&str]| check(&format!("{header}\n{im} fn main() {{}}"), expect);
    check_impl(
        "impl A for S { fn f(&self) -> i32 { 1 } }",
        &[
            "not all associated types of the trait `A` are specified, missing: `T`",
            "help:",
            "`type T = i32;`",
            "test.ad:2:6\n",
            ONE,
        ],
    );
    check_impl(
        "impl A for S { type T = i32; type U = i32; fn f(&self) -> i32 { 1 } }",
        &[
            "`U` is not an associated type of the trait `A`",
            "test.ad:2:30\n",
            ONE,
        ],
    );
    check_impl(
        "impl A for S { type T = i32; type T = i64; fn f(&self) -> i32 { 1 } }",
        &["error[E0005]", "`T`", "test.ad:2:30\n", ONE],
    );
    check_impl(
        "impl A for S { type T = &i32; fn f(&self) -> i32 { 1 } }",
        &[
            "cannot use a reference as the associated type `T`",
            "test.ad:2:16\n",
            ONE,
        ],
    );
    check_impl(
        "impl A for S { type T = i32; fn f(&self) -> string { \"\" } }",
        &[
            "different from the declaration in the trait `A`",
            "expected `fn f(&self) -> i32`, found `fn f(&self) -> string`",
            ONE,
        ],
    );
    check_impl(
        "impl A for S { type T = i32; fn f(&self) -> Self::U { 1 } }",
        &[
            "cannot find the associated type `U` in this `impl`",
            "`type U = i32;`",
            ONE,
        ],
    );
    check_impl(
        "impl A<T = i32> for S { type T = i32; fn f(&self) -> i32 { 1 } }",
        &[
            "the associated types can be written only in a bound",
            "help:",
            "`type T = i32;`",
        ],
    );
    check_impl(
        "impl std::ops::Add for S { type Output = i32; fn add(self, x: S) -> S { x } }",
        &[
            "`Output` is not an associated type of the trait `Add`",
            "help:",
            "the result of `+` always has the same type",
        ],
    );
}

#[test]
fn generic_param() {
    let header = "trait A { type T; } trait B { type T; }";
    let check_fn =
        |func: &str, expect: &[&str]| check(&format!("{header}\n{func} fn main() {{}}"), expect);
    check_fn(
        "fn f<X: A>(x: X::U) {}",
        &[
            "cannot find the associated type `U` of `X`",
            "test.ad:2:15\n",
            ONE,
        ],
    );
    check_fn(
        "fn f<X: A + B>(x: X::T) {}",
        &[
            "the associated type `T` of `X` is ambiguous: `A` and `B` have it",
            "test.ad:2:19\n",
            ONE,
        ],
    );
    check_fn(
        "fn f<X: A<U = i32>>(x: X) {}",
        &[
            "`U` is not an associated type of the trait `A`",
            "test.ad:2:11\n",
            ONE,
        ],
    );
    check_fn(
        "fn f<X: A<T = i32, T = i32>>(x: X) {}",
        &["error[E0005]", "test.ad:2:20\n", ONE],
    );
    check_fn(
        "fn f<X: A<T = X::T>>(x: X) {}",
        &["the associated type `X::T` is defined by itself", ONE],
    );
    check_fn(
        "fn f<X: A>(x: X::T::T) {}",
        &[
            "the associated types of `X::T` are not supported yet",
            "help:",
            ONE,
        ],
    );
    check_fn(
        "struct S<X> { x: X::T }",
        &[
            "cannot find the associated type `T` of `X`",
            "help:",
            "bounds are not allowed for a struct",
            ONE,
        ],
    );
    check_fn(
        "fn f<X: A>(x: X::T) { println!(x); }",
        &[
            "cannot print a value of type `X::T`",
            "help:",
            "`X::T: Display`",
            ONE,
        ],
    );
    check(
        "trait A { type T; } fn f<X>(x: X::T) {} fn main() {}",
        &[
            "cannot find the associated type `T` of `X`",
            "help:",
            "`X: A`",
            ONE,
        ],
    );
}

#[test]
fn call() {
    let header = "trait A { type T; fn g(&self) -> Self::T; } struct S {} impl A for S { type T = i32; fn g(&self) -> i32 { 1 } }";
    let check_call = |items: &str, main: &str, expect: &[&str]| {
        check(&format!("{header} {items} fn main() {{\n{main} }}"), expect)
    };
    check_call(
        "fn f<X: A<T = string>>(x: X) {}",
        "f(S {});",
        &[
            "expected the associated type `T` of `S` to be `string`, found `i32`",
            "help:",
            "required by a bound of `f`",
            "test.ad:2:1\n",
            ONE,
        ],
    );
    check_call(
        "struct R<X> { x: X } impl<X: A<T = string>> A for R<X> { type T = i32; fn g(&self) -> i32 { 1 } } fn f<X: A>(x: X) {}",
        "f(R { x: S {} });",
        &[
            "expected the associated type `T` of `S` to be `string`",
            "for `R<S>` to implement `A`",
            "test.ad:2:1\n",
            ONE,
        ],
    );
    check_call(
        "fn f<X: A>(x: X, y: X::T) {}",
        "f(S {}, \"\");",
        &["error[E0012]", "test.ad:2:9\n", ONE],
    );
    check_call(
        "fn f<X: A>(x: X, y: X::T) {}",
        "f::<S, i32>(S {}, 1);",
        &["`f` takes 1 generic argument but 2"],
    );
    check_call(
        "fn f<X: A>(y: X::T) {}",
        "f(1);",
        &[
            "type annotations needed for the generic arguments of `f`",
            "help:",
            "`f::<i32>`",
        ],
    );
    check_call("", "let x: string = (S {}).g();", &["error[E0012]", ONE]);
}
