use super::check;

const NO_IMPL: &str = "the trait `A` is not implemented for";

#[test]
fn unsatisfied() {
    let header = "trait A { fn a(&self) {} } fn f<T: A>(x: T) {} struct S {}";
    check(
        &format!("{header} fn main() {{\nf(S {{}}); }}"),
        &[
            NO_IMPL,
            "`S`",
            "help:",
            "required by a bound of `f`",
            "test.ad:2:1\n",
        ],
    );
    check(
        &format!("{header} impl<T: A> A for Vec<T> {{}} fn main() {{\nf(Vec::<S>::new()); }}"),
        &[
            NO_IMPL,
            "`S`",
            "help:",
            "for `Vec<S>` to implement `A`",
            "test.ad:2:1\n",
        ],
    );
    check(
        &format!("{header} fn g<T>(x: T) {{\nf(x); }} fn main() {{}}"),
        &[
            NO_IMPL,
            "`T`",
            "help:",
            "add a bound",
            "`T: A`",
            "test.ad:2:1\n",
        ],
    );
    check(
        &format!("{header} impl A for i64 {{}} impl A for u8 {{}} fn main() {{\nf(1); }}"),
        &[
            NO_IMPL,
            "help:",
            "it is implemented for `i64`",
            "`1i64`",
            "test.ad:2:1\n",
        ],
    );
    check(
        "trait A {} struct S<T> { x: T } impl<T: A> S<T> { fn f(&self) {} } fn main() {\nS { x: \"\" }.f(); }",
        &[NO_IMPL, "`string`", "test.ad:2:13\n"],
    );
    check(
        "trait A {} fn f() where i32: A {} fn main() {\nf(); }",
        &[NO_IMPL, "`i32`", "test.ad:2:1\n"],
    );
}

/// 終わらない条件と、多すぎる条件
#[test]
fn too_deep() {
    let message = |ty: &str| {
        format!("the implementation of `A` for `{ty}` depends on too many other implementations")
    };
    for (source, ty) in [
        (
            "trait A { fn a(&self) {} } trait B {}
            impl<T: B> A for T {} impl<T: A> B for T {}
            fn main() {\n1.a(); }",
            "{integer}",
        ),
        // 型が、大きくなり続ける
        (
            "trait A { fn a(&self) {} } impl<T> A for T where (T, T): A {}
            fn main() {\n\"\".a(); }",
            "string",
        ),
        (
            "trait A { type O; fn a(&self) {} } trait B { type O; }
            impl<T, X, Y> A for T where (T, T): B<O = X> + A<O = Y> { type O = X; }
            impl<T, X, Y> B for T where (T, T): A<O = X> + B<O = Y> { type O = X; }
            fn main() {\n().a(); }",
            "()",
        ),
        // `A`と`B`の実装を表す型が、1段ごとに2倍になる
        (
            "trait A { fn a(&self) {} } trait B {} struct W<T> { x: T }
            impl A for i32 {} impl B for i32 {}
            impl<T: A + B> A for W<T> {} impl<T: A + B> B for W<T> {}
            fn w<T>(x: T) -> W<W<W<W<T>>>> { W { x: W { x: W { x: W { x } } } } }
            fn main() {\nw(w(w(w(w(w(w(w(1)))))))).a(); }",
            &format!("{}i32{}", "W<".repeat(32), ">".repeat(32)),
        ),
    ] {
        let position = format!("test.ad:{}:", source.lines().count());
        check(source, &[&message(ty), "128 levels", &position]);
    }
}

#[test]
fn method() {
    let header = "mod m { pub trait A { fn a(&self) {} fn b() {} } impl A for i32 {} trait P { fn p(&self) {} } impl P for i32 {} }";
    check(
        &format!("{header} fn main() {{\n1.a(); }}"),
        &[
            "error[E0014]",
            "`a`",
            "help:",
            "the trait must be in scope: `use crate::m::A;`",
            "test.ad:2:3\n",
        ],
    );
    check(
        &format!("{header} fn main() {{\n1.p(); }}"),
        &[
            "error[E0014]",
            "`p`",
            "help:",
            "the trait `crate::m::P` is private",
        ],
    );
    check(
        &format!("{header} use m::A; fn main() {{\n1.b(); }}"),
        &["error[E0014]", "`b`"],
    );
    // `*`を続けても、見えないトレイトは使えない
    check(
        "mod a { mod b { pub(super) trait T { fn t(&self) {} } impl T for i32 {} } pub use self::b::*; } use a::*;
        fn main() {\n1.t(); }",
        &[
            "error[E0014]",
            "the trait `crate::a::b::T` is private",
            "test.ad:3:3\n",
        ],
    );
    check(
        "mod m { pub trait T { fn t(&self) {} } impl T for i32 {} } use m::*; struct T {} fn main() {\n1.t(); }",
        &[
            "error[E0014]",
            "the trait must be in scope: `use crate::m::T;`",
        ],
    );
    let private = "mod m { pub trait T { fn t(&self) {} fn u() {} }
        #[derive(Default)] pub struct S {} impl S { fn t(&self) {} fn u() {} } impl T for S {}
        pub enum E { A } impl E { fn t(&self) {} fn u() {} } impl T for E {} }";
    for (code, expect) in [
        ("S::default().t()", "method `t` is private"),
        ("S::u()", "function `u` is private"),
        ("E::A.t()", "method `t` is private"),
        ("E::u()", "function `u` is private"),
    ] {
        check(
            &format!("{private} fn main() {{\nm::{code}; }}"),
            &["error[E0031]", expect, "test.ad:4:"],
        );
    }
    check(
        &format!("{header} use m::A; fn main() {{\n\"a\".a(); }}"),
        &["error[E0014]", "`a` found for type `string`"],
    );
    check(
        "trait A { fn a(&self) {} } fn f<T>(x: T) {\nx.a(); } fn main() {}",
        &[
            "error[E0014]",
            "`a` found for type `T`",
            "help:",
            "add a bound",
            "`T: A`",
            "test.ad:2:3\n",
        ],
    );
    check(
        "trait A { fn a() {} } fn f<T>() {\nT::a(); } fn main() {}",
        &["error[E0014]", "`T`", "help:", "`T: A`", "test.ad:2:1\n"],
    );
    check(
        "trait A { fn a(&self) { self.b(); } } fn main() {}",
        &["error[E0014]", "`b` found for type `Self`"],
    );
    check(
        "trait A { fn a(&self, x: i32) {} } impl A for i32 {} fn main() { 1.a(); }",
        &["error[E0029]", "takes 1 argument"],
    );
    check(
        "trait A { fn a(&self, x: i32) {} } impl A for i32 {} fn main() { 1.a(\"\"); }",
        &["error[E0012]", "test.ad:1:70\n"],
    );
    check(
        "trait A { fn a<T>(&self) {} } impl A for i32 {} fn main() { 1.a::<i32, i32>(); }",
        &["`a` takes 1 generic argument but 2"],
    );
    check(
        "trait A { fn a(&mut self) {} } impl A for i32 {} fn main() { let x = 1; x.a(); }",
        &["error[E0030]", "`x`"],
    );
    check(
        "trait A { fn a(x: Self) {} } impl<T> A for Vec<T> {} fn main() { let v = Vec::<i32>::new(); Vec::<i32>::a(v); v.len(); }",
        &["use of moved value: `v`"],
    );
    check(
        "trait A { fn a() -> Self; } impl A for i32 { fn a() -> i32 { 1 } } fn main() {\nlet x = A::a(); }",
        &["type annotations needed for `x`"],
    );
    check(
        "trait A { fn a() {} } fn main() {\nA::a(); }",
        &[
            "type annotations needed for `Self` of `A::a`",
            "help:",
            "`S::a(..)`",
            "test.ad:2:1\n",
        ],
    );
    check(
        "trait A {} fn main() { A::a(); }",
        &["could not find `a` in the trait `A`"],
    );
}

#[test]
fn ambiguous() {
    let header = "trait A { fn f(&self) {} fn s() {} } trait B { fn f(&self) {} fn s() {} }";
    check(
        &format!("{header} impl A for i32 {{}} impl B for i32 {{}} fn main() {{\n1.f(); }}"),
        &[
            "is ambiguous: `A::f` and `B::f` are applicable",
            "test.ad:2:3\n",
        ],
    );
    check(
        &format!("{header} impl A for i32 {{}} impl B for i32 {{}} fn main() {{\ni32::s(); }}"),
        &["`s` of `i32` is ambiguous", "test.ad:2:1\n"],
    );
    check(
        &format!("{header} fn f<T: A + B>(x: T) {{\nx.f(); }} fn main() {{}}"),
        &["`f` of `T` is ambiguous", "test.ad:2:3\n"],
    );
}

#[test]
fn declaration() {
    check(
        "trait A<T> {} fn main() {}",
        &[
            "generic parameters are not allowed for a trait",
            "test.ad:1:8\n",
        ],
    );
    check(
        "trait A { pub fn a(); } fn main() {}",
        &[
            "`pub` is not permitted on the functions of a trait",
            "test.ad:1:11\n",
        ],
    );
    check(
        "trait A { fn a(); fn a(); } fn main() {}",
        &["error[E0005]", "test.ad:1:22\n"],
    );
    check("trait A {} struct A {} fn main() {}", &["error[E0005]"]);
    check(
        "trait A { fn a() } fn main() {}",
        &["error[E0001]", "test.ad:1:18\n"],
    );
    check(
        "trait A: B {} trait B: A {} fn main() {}",
        &[
            "the trait `A` is a supertrait of itself",
            "the trait `B` is a supertrait of itself",
            "test.ad:1:10\n",
        ],
    );
    check(
        "trait A { fn a() -> i32 { \"\" } } fn main() {}",
        &["error[E0012]", "test.ad:1:27\n"],
    );
    check(
        "#[link(name=\"System.Runtime\")] extern { trait A {} } fn main() {}",
        &["not supported in `extern` blocks"],
    );
    check(
        "trait A {} fn f(x: A) {} fn main() {}",
        &[
            "expected type, found trait `A`",
            "help:",
            "`fn f<T: A>(x: T)`",
            "test.ad:1:20\n",
        ],
    );
    check(
        "mod m { trait A {} } use m::A; fn main() {}",
        &["error[E0031]", "trait `A` is private"],
    );
    check(
        "mod m { pub trait A { fn a() {} } } use m::A::a; fn main() {}",
        &["error[E0032]", "`A` is not a module or an enum"],
    );
}

#[test]
fn bounds() {
    check(
        "fn f<T: A>() {} fn main() {}",
        &["cannot find the trait `A`", "test.ad:1:9\n"],
    );
    check(
        "mod m { pub trait A {} } fn f<T: A>() {} fn main() {}",
        &["cannot find the trait `A`", "help:", "`use crate::m::A;`"],
    );
    check(
        "struct S {} fn f<T: S>() {} fn main() {}",
        &["expected a trait, found struct `S`"],
    );
    check(
        "fn f<T: i32>() {} fn main() {}",
        &["expected a trait, found `i32`"],
    );
    check(
        "trait A {} fn f<T: A +>() {} fn main() {}",
        &["expected a trait, found `>`"],
    );
    check(
        "trait A {} fn f<T: A B>() {} fn main() {}",
        &["error[E0001]", "test.ad:1:22\n"],
    );
    check(
        "trait A {} fn f<T>() where T {} fn main() {}",
        &["error[E0001]", "`:`", "test.ad:1:30\n"],
    );
    check(
        "trait A {} fn f<T>() where &T: A {} fn main() {}",
        &["a reference cannot implement a trait", "test.ad:1:28\n"],
    );
    check(
        "trait A {} struct S<T: A> { x: T } fn main() {}",
        &[
            "bounds are not allowed for a struct",
            "help:",
            "`impl<T: Show> S<T>`",
            "test.ad:1:20\n",
        ],
    );
    check(
        "trait A {} struct S<T> where T: A { x: T } fn main() {}",
        &["bounds are not allowed for a struct"],
    );
    check(
        "trait A {} fn main() where i32: A {}",
        &["`main` cannot have a `where` clause"],
    );
}

#[test]
fn implementation() {
    let header = "trait A { fn a(&self) -> i32; fn b(x: Self) {} } struct S {}";
    let check_impl =
        |im: &str, expect: &[&str]| check(&format!("{header}\n{im} fn main() {{}}"), expect);
    check_impl(
        "impl A for S {}",
        &[
            "not all functions of the trait `A` are implemented, missing: `a`",
            "test.ad:2:6\n",
        ],
    );
    check_impl(
        "impl A for S { fn a(&self) -> i32 { 1 } fn c() {} }",
        &["`c` is not a function of the trait `A`", "test.ad:2:44\n"],
    );
    check_impl(
        "impl A for S { fn a(&self) -> i32 { 1 } fn a(&self) -> i32 { 1 } }",
        &["error[E0005]", "test.ad:2:44\n"],
    );
    let different = "is different from the declaration in the trait `A`";
    check_impl(
        "impl A for S { fn a(&self) -> string { \"\" } }",
        &[
            different,
            "expected `fn a(&self) -> i32`, found `fn a(&self) -> string`",
            "test.ad:2:19\n",
        ],
    );
    check_impl(
        "impl A for S { fn a(&mut self) -> i32 { 1 } }",
        &[different, "found `fn a(&mut self) -> i32`"],
    );
    check_impl(
        "impl A for S { fn a() -> i32 { 1 } }",
        &[different, "found `fn a() -> i32`"],
    );
    check_impl(
        "impl A for S { fn a(self) -> i32 { 1 } }",
        &[
            different,
            "expected `fn a(&self) -> i32`, found `fn a(self) -> i32`",
        ],
    );
    check_impl(
        "impl A for S { type B = i32; fn a(&self) -> i32 { 1 } }",
        &[
            "`B` is not an associated type of the trait `A`",
            "test.ad:2:16\n",
            "due to 1 previous error",
        ],
    );
    check_impl(
        "impl A for S { fn a<T>(&self) -> i32 { 1 } }",
        &[different, "found `fn a<T>(&self) -> i32`"],
    );
    check_impl(
        "impl A for S { fn a(&self) -> i32 { 1 } fn b(x: i32) {} }",
        &[different, "expected `fn b(S)`, found `fn b(i32)`"],
    );
    check_impl(
        "impl<T> A for S { fn a(&self) -> i32 { 1 } }",
        &["the generic parameter `T` is not used in `S`"],
    );
    check_impl(
        "impl A for &S { fn a(&self) -> i32 { 1 } }",
        &["cannot implement a trait for the reference `&S`"],
    );
    check_impl(
        "impl B for S {}",
        &["cannot find the trait `B`", "test.ad:2:6\n"],
    );
    check_impl("impl S for S {}", &["expected a trait, found struct `S`"]);
    check_impl("impl A for B {}", &["error[E0016]", "`B`"]);
    check_impl(
        "impl A for S { pub fn a(&self) -> i32 { 1 } }",
        &[
            "`pub` is not permitted on the functions of a trait",
            "test.ad:2:16\n",
        ],
    );
    check_impl("impl A { fn f() {} }", &["expected type, found trait `A`"]);
    check_impl(
        "impl A for i32 { fn a(&self) -> i32 { Self { x: 1 }; 1 } }",
        &["`i32` is not a struct"],
    );
    check(
        "trait B {} trait A { fn a<T>(x: T); } impl A for i32 { fn a<T: B>(x: T) {} } fn main() {}",
        &[
            "the bound `T: B` of `a` is not in the declaration",
            "test.ad:1:59\n",
        ],
    );
    check(
        "trait B {} trait A: B {} impl A for i32 {} fn main() {}",
        &[
            "the trait `B` is not implemented for `i32`",
            "help:",
            "`B` is a supertrait of `A`",
            "test.ad:1:31\n",
        ],
    );
}

#[test]
fn overlap() {
    let check_overlap = |first: &str, second: &str| {
        let source = format!(
            "trait A {{}} trait B {{}} struct P<T, U> {{ x: T, y: U }}\n{first} {{}}\n{second} {{}} fn main() {{}}"
        );
        check(
            &source,
            &["conflicting implementations of the trait `A`", "test.ad:3:"],
        );
    };
    check_overlap("impl A for i32", "impl A for i32");
    check_overlap("impl<T> A for Vec<T>", "impl A for Vec<string>");
    check_overlap("impl<T: B> A for T", "impl A for i32");
    check_overlap("impl<T> A for P<T, T>", "impl<T> A for P<T, i32>");
    check_overlap(
        "impl<T, U> A for P<Vec<T>, U>",
        "impl<T, U> A for P<U, Vec<T>>",
    );
    check_overlap("impl<T> A for P<T, T>", "impl<T> A for P<Vec<T>, Vec<i32>>");
    check_overlap("impl<T> A for fn(&T)", "impl A for fn(&i32)");
    // 比べる部分の数が、型引数ごとに2倍になる
    let list = |f: &dyn Fn(usize) -> String| (0..=40).map(f).collect::<Vec<_>>().join(", ");
    let names = list(&|i| format!("T{i}"));
    let pairs = list(&|i| match i {
        40 => "i32".to_string(),
        i => format!("(T{0}, T{0})", i + 1),
    });
    let params = list(&|i| format!("T{i}, U{i}"));
    let source = format!(
        "trait A {{}} struct S<{params}, X> {{ x: X }}\nimpl<{names}> A for S<{names}, {pairs}, T0> {{}}\nimpl<{names}> A for S<{pairs}, {names}, T0> {{}} fn main() {{}}"
    );
    check(&source, &["conflicting implementations of the trait `A`"]);
}

/// `&T`と`&mut T`を受け取る関数は、違う型になる
#[test]
fn ref_kind() {
    let header = "trait A { type O; fn a(&self) -> Self::O; } struct S {} impl A for S { type O = fn(&mut i32); fn a(&self) -> fn(&mut i32) { |x| *x = 5 } }";
    check(
        &format!(
            "{header} trait B {{ fn b(&self) {{}} }} impl B for fn(&i32) {{}} fn main() {{ let f = (S {{}}).a();\nf.b(); }}"
        ),
        &[
            "error[E0014]",
            "`b` found for type `fn(&mut i32)`",
            "test.ad:2:3\n",
        ],
    );
    check(
        &format!("{header} fn f<T: A<O = fn(&i32)>>(x: T) {{}} fn main() {{\nf(S {{}}); }}"),
        &[
            "expected the associated type `O` of `S` to be `fn(&i32)`, found `fn(&mut i32)`",
            "test.ad:2:1\n",
        ],
    );
}

/// 自分で定義した列挙型の、普通の`impl`
#[test]
fn enum_impl() {
    check(
        "enum E { A } impl E { fn A() {} } fn main() {}",
        &["error[E0005]", "`A`"],
    );
    check(
        "enum E { A } impl E { fn f() {} } impl E { fn f() {} } fn main() {}",
        &["error[E0005]", "`f`"],
    );
    check(
        "enum E { A } fn main() { E::A.f(); }",
        &["error[E0014]", "`f` found for type `E`"],
    );
    check(
        "enum E { A } fn main() { E::f(); }",
        &["error[E0013]", "`f`"],
    );
    check(
        "mod m { pub enum E { A } impl E { fn f(&self) {} } } fn main() { m::E::A.f(); }",
        &["error[E0031]", "`f` is private"],
    );
    check(
        "enum E { A } impl E { fn f() {} } use E::*; fn main() { f(); }",
        &["error[E0013]", "`f`"],
    );
    check(
        "impl System::DayOfWeek { fn f() {} } fn main() {}",
        &[
            "cannot write `impl` for `DayOfWeek`, which is a .NET type",
            "test.ad:1:6\n",
        ],
    );
}
