//! .NETの上限を超える大きさの値

use crate::check;

/// 32KBの`C`を定義する
fn header() -> String {
    let fields = |ty: &str| (0..16).map(|i| format!("f{i}: {ty}, ")).collect::<String>();
    let mut source =
        "use System::Collections::Generic::Dictionary; use System::Linq::Enumerable;".to_string();
    for (name, field) in [("A", "i64"), ("B", "A"), ("C", "B")] {
        source += &format!(
            " #[derive(Copy, Clone, Default)] struct {name} {{ {} }}",
            fields(field)
        );
    }
    source + " fn c() -> C { C::default() }\n"
}

#[track_caller]
fn check_items(items: &str, expects: &[&str]) {
    let errors = check(&format!("{}{items}", header()), expects);
    let is_single = errors.contains("could not compile due to 1 previous error");
    assert!(is_single, "{errors}");
}

/// 配列の要素
#[test]
fn items() {
    for (items, ty, help) in [
        (
            "struct D { a: C, b: C } fn main() { let v = Vec::<D>::new(); println!(v.len()); }",
            "Vec<D>",
            "put each item in a `Box`, as in `Vec<Box<D>>`",
        ),
        (
            "struct D { a: C, b: C } fn main() { let v = Some(Vec::<Option<D>>::new()); println!(v.is_some()); }",
            "Vec<Option<D>>",
            "put each item in a `Box`",
        ),
        (
            "enum D { A(C, C), B } fn main() { let v = Vec::from([D::B]); println!(v.len()); }",
            "Vec<D>",
            "put each item in a `Box`",
        ),
        (
            "struct D<T> { v: Vec<(T, T, i32)> } fn main() { let d = D::<C> { v: Vec::new() }; println!(d.v.len()); }",
            "Vec<(C, C, i32)>",
            "put each item in a `Box`",
        ),
        (
            "fn main() { let v = [c()]; println!(Enumerable::Count(Enumerable::Select(&v, |c| (c, c)))); }",
            "IEnumerable<(C, C)>",
            "put the large values in a `Box`",
        ),
        (
            "struct D { a: C, b: C } fn main() { let v = [D { a: c(), b: c() }]; println!(v.len()); }",
            "[D; 1]",
            "put the large values in a `Box`",
        ),
        (
            "fn main() { let a = System::ArraySegment::<(C, C)>(Vec::new()); println!(a.get_Count()); }",
            "ArraySegment<(C, C)>",
            "put the large values in a `Box`",
        ),
        // 1つの値は小さくても、.NETや標準ライブラリの型の中で、並べて配列に入れることがある
        (
            "fn main() { let d = Dictionary::<C, C>(); println!(d.get_Count()); }",
            "Dictionary<C, C>",
            "put the large values in a `Box`",
        ),
        (
            "fn main() { let mut m = std::collections::HashMap::new(); m.insert(1u8, (c(), c())); println!(m.len()); }",
            "HashMap<u8, (C, C)>",
            "put the large values in a `Box`",
        ),
    ] {
        check_items(
            items,
            &[
                &format!(
                    "error[E0113]: the items of `{ty}` are too large, because .NET supports only items of up to 64 KB"
                ),
                &format!("help: {help}"),
            ],
        );
    }
}

/// 構造体のフィールドの上限は、配列の要素よりも大きい
#[test]
fn fields() {
    let mut items = String::new();
    for (name, field) in [("D", "C"), ("E", "D"), ("F", "E")] {
        items += &format!(
            "struct {name} {{ {} }} ",
            (0..16)
                .map(|i| format!("f{i}: {field}, "))
                .collect::<String>()
        );
    }
    let main = "fn f(value: Option<Box<F>>) {} fn main() { f(None); }";
    check_items(
        &(items + main),
        &[
            "error[E0113]: the values of `F` are too large, because .NET supports only values of up to 128 MB",
            "help: put the large values in a `Box`",
        ],
    );
}

/// ジェネリックな関数の中の型は、呼び出す場所で調べる
#[test]
fn generic_functions() {
    for (items, name) in [
        (
            "fn f<T: Copy>(x: T) -> i32 { Vec::from([(x, x)]).len() } fn main() { println!(f(1) + f(c())); }",
            "f",
        ),
        (
            "fn f<T: Copy>(x: T) -> i32 { let g = || Vec::from([(x, x)]).len(); g() } fn main() { println!(f(c())); }",
            "f",
        ),
        (
            "fn f<T: Copy>(x: T) -> i32 { Vec::from([(x, x)]).len() } fn g<T: Copy>(x: T) -> i32 { f(x) } fn main() { println!(g(c())); }",
            "g",
        ),
        (
            "struct S<T> { x: T } impl<T: Copy> S<T> { fn f(&self) -> i32 { Vec::from([(self.x, self.x)]).len() } } fn main() { println!(S { x: c() }.f()); }",
            "f",
        ),
        (
            "trait F { fn f(self) -> i32; } struct S<T> { x: T } impl<T: Copy> F for S<T> { fn f(self) -> i32 { Vec::from([(self.x, self.x)]).len() } } fn g<U: F>(u: U) -> i32 { u.f() } fn main() { println!(g(S { x: c() })); }",
            "g",
        ),
        (
            "trait F { fn f<U: Copy>(&self, u: U) -> i32; } impl F for i32 { fn f<U: Copy>(&self, u: U) -> i32 { Vec::from([(u, u)]).len() } } fn g<T: F>(t: T) -> i32 { t.f(c()) } fn main() { println!(g(1)); }",
            "g",
        ),
        (
            "trait F: Copy { fn f(self) -> i32 { Vec::from([(self, self)]).len() } } impl F for C {} fn main() { println!(c().f()); }",
            "f",
        ),
    ] {
        check_items(
            items,
            &[&format!(
                "error[E0113]: `{name}` uses `Vec<(C, C)>`, whose items are too large, because"
            )],
        );
    }
}
