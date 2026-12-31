//! 演算子のトレイト

use super::check;

const ONE: &str = "due to 1 previous error";

#[test]
fn declaration() {
    check(
        "trait A { type T; type T; } fn main() {}",
        &["error[E0204]", "`T`", "test.ad:1:19\n", ONE],
    );
    check(
        "trait A { type T } fn main() {}",
        &["error[E0101]", "expected `;`", "test.ad:1:18\n"],
    );
    // 型の後ろに、余分なものを書いた場合
    for (source, position) in [
        ("trait A { type T => i32; } fn main() {}", "test.ad:1:18\n"),
        (
            "trait A { type T; } impl A for i32 { type T = i32 string; } fn main() {}",
            "test.ad:1:51\n",
        ),
        (
            "trait A { type T; } impl A for i32 { type T = i32 != 5; } fn main() {}",
            "test.ad:1:51\n",
        ),
        (
            "trait A { type T; } impl A for i32 { type T = i32 } fn main() {}",
            "test.ad:1:51\n",
        ),
    ] {
        check(source, &["error[E0101]", "expected `;`", position, ONE]);
    }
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

/// 継承元のトレイトの関連型
#[test]
fn inherited() {
    let header = "trait A { type T; fn a(&self) -> Self::T; } trait B: A { fn b(&self) -> Self::T; } struct S {}";
    let implemented =
        format!("{header} impl A for S {{ type T = i32; fn a(&self) -> i32 {{ 1 }} }}");
    let check = |header: &str, rest: &str, expect: &[&str]| {
        check(
            &format!("{header}\n{rest} fn main() {{}}"),
            &[expect, &[ONE]].concat(),
        );
    };
    check(
        header,
        "trait C: B { type T; }",
        &[
            "`T` is already an associated type of the supertrait `A`",
            "help: remove it, and use `Self::T` as it is",
            "test.ad:2:14\n",
        ],
    );
    check(
        header,
        "trait A2 { type T; } trait C: A + A2 {}",
        &[
            "the supertraits `A` and `A2` have associated types with the same name `T`",
            "test.ad:2:31\n",
        ],
    );
    check(
        header,
        "trait I<X> { type O; } trait C: I<i32> + I<string> {}",
        &["the supertraits `I<i32>` and `I<string>` have associated types with the same name `O`"],
    );
    check(
        header,
        "trait C: B { fn c<X>(&self, x: X) {} }",
        &[
            "`c` cannot have generic parameters, because the trait `C` inherits the associated type `T`",
            "help: write a function outside the trait, with the bound `T: C`",
            "test.ad:2:",
        ],
    );
    check(
        header,
        "trait I<X> {} trait C: I<Self::O> { type O; }",
        &["cannot use the associated type `O` before the body of the trait"],
    );
    check(
        header,
        "trait C: B { fn c(&self) -> Self::U; }",
        &["cannot find the associated type `U` in this trait"],
    );
    check(
        header,
        "trait C: Unknown { fn c(&self) -> Self::U; }",
        &["cannot find the trait `Unknown` in this scope"],
    );
    check(
        header,
        "trait X<Y>: X<Vec<Y>> { type U; fn f(&self) -> Self::U; }",
        &["the trait `X` is a supertrait of itself"],
    );
    check(
        &implemented,
        "impl B for S { type T = i32; fn b(&self) -> i32 { 1 } }",
        &[
            "`T` is an associated type of the supertrait `A`, so it cannot be specified here",
            "help: remove it, and use `Self::T` as it is",
            "test.ad:2:16\n",
        ],
    );
    check(
        &implemented,
        "impl B for S { fn b(&self) -> string { \"\" } }",
        &["expected `fn b(&self) -> i32`, found `fn b(&self) -> string`"],
    );
    check(
        &implemented,
        "impl B for S { fn b(&self) -> Self::U { 1 } }",
        &["cannot find the associated type `U` in this `impl`"],
    );
    for rettype in ["i32", "Self::T"] {
        check(
            header,
            &format!("impl B for S {{ fn b(&self) -> {rettype} {{ 1 }} }}"),
            &[
                "the trait `A` is not implemented for `S`",
                "help: it is required, because `A` is a supertrait of `B`",
            ],
        );
    }
    let implemented = format!("{implemented} impl B for S {{ fn b(&self) -> i32 {{ 1 }} }}");
    check(
        &implemented,
        "fn f<X: B<T = string>>(x: X) {} fn g() { f(S {}); }",
        &["expected the associated type `T` of `S` to be `string`, found `i32`"],
    );
    check(
        &implemented,
        "fn f(x: dyn B) {}",
        &["the associated type `T` of `dyn B` is not specified"],
    );
    check(
        &implemented,
        "fn f(x: dyn B<T = i32>) -> dyn A<T = string> { x }",
        &["expected the associated type `T` of `dyn B<T = i32>` to be `string`, found `i32`"],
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
        &["error[E0204]", "`T`", "test.ad:2:30\n", ONE],
    );
    check_impl(
        "impl A for S { type T = &mut i32; fn f(&self) -> i32 { 1 } }",
        &[
            "cannot use a `&mut` reference as the associated type `T`",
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
        &["error[E0204]", "test.ad:2:20\n", ONE],
    );
    check_fn(
        "fn f<X: A<T = X::T>>(x: X) {}",
        &["the associated type `X::T` is defined by itself", ONE],
    );
    check_fn(
        "fn f<X: A<T = Vec<X::T>>>(x: X) {}",
        &[
            "the associated type `X::T` is defined by itself",
            "test.ad:2:19\n",
            ONE,
        ],
    );
    check_fn(
        "fn f<X: A<T = Vec<Y::T>>, Y: A<T = Vec<X::T>>>(x: X, y: Y) -> X::T { x.f(1) }",
        &["is defined by itself", ONE],
    );
    // 関数がいくつあっても、1回だけ報告する
    for ty in ["X::T", "Vec<X::T>"] {
        check_fn(
            &format!(
                "struct S<X> {{ x: X }} impl<X: A<T = {ty}>> S<X> {{ fn f(&self) {{}} fn g(&self) {{}} }}"
            ),
            &["the associated type `X::T` is defined by itself", ONE],
        );
    }
    let params = (0..30).map(|i| format!("X{i}: A<T = (X{0}::T, X{0}::T)>", i + 1));
    check_fn(
        &format!(
            "fn f<{}, X30: A<T = i32>>() {{}}",
            params.collect::<Vec<_>>().join(", ")
        ),
        &[
            "the associated type `X1::T` is too large",
            "test.ad:2:17\n",
            ONE,
        ],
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

/// `where Self: A<T = i32>`と書いた、トレイトの関数
#[test]
fn restricted_self() {
    let header = "trait A { type T; fn g(&self) -> Self::T;\nfn f(&self) -> i32 where Self: A<T = i32> { self.g() }";
    let mismatch = |ty: &str, actual: &str| {
        format!("expected the associated type `T` of `{ty}` to be `i32`, found `{actual}`")
    };
    check(
        &format!(
            "{header} }} impl A for i64 {{ type T = string; fn g(&self) -> string {{ \"\" }} }} fn main() {{\n(1 as i64).f(); }}"
        ),
        &[
            &mismatch("i64", "string"),
            "required by a bound of `f`",
            "test.ad:3:12\n",
            ONE,
        ],
    );
    check(
        &format!("{header} }} fn h<X: A>(x: X) {{\nx.f(); }} fn main() {{}}"),
        &[&mismatch("X", "X::T"), "test.ad:3:3\n", ONE],
    );
    check(
        &format!("{header}\nfn h(&self) -> i32 {{ self.f() }} }} fn main() {{}}"),
        &[&mismatch("Self", "Self::T"), "test.ad:3:27\n", ONE],
    );
    check(
        &format!(
            "{header}\nfn h(&self) -> Self::T where Self: A<T = i32> {{ \"\" }} }} fn main() {{}}"
        ),
        &["error[E0301]: expected `i32`, found `string`", ONE],
    );
    check(
        &format!("{header}\nfn h(&self) where Self: A<T = Vec<Self::T>> {{}} }} fn main() {{}}"),
        &["the associated type `Self::T` is defined by itself", ONE],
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
        &["error[E0301]", "test.ad:2:9\n", ONE],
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
    check_call("", "let x: string = (S {}).g();", &["error[E0301]", ONE]);
}
