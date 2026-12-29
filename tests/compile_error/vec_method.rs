//! `Vec`と配列のメソッド

use super::check;

fn check_main(source: &str, expects: &[&str]) {
    check(&format!("fn main() {{ {source} }}"), expects);
}

/// 要素の型が、必要なトレイトを実装していない場合
#[test]
fn bounds() {
    for (stmt, message, help) in [
        ("v.sort();", "the trait `Ord` is not", "#[derive(Eq, Ord)]"),
        (
            "v.contains(&a());",
            "the trait `Eq` is not",
            "#[derive(Eq)]",
        ),
        ("v.dedup();", "the trait `Eq` is not", "#[derive(Eq)]"),
        (
            "v.join(\"\");",
            "the trait `Display` is not",
            "impl Display for A",
        ),
        (
            "v.sort_by_key(|_| a());",
            "the trait `Ord` is not",
            "#[derive(Eq, Ord)]",
        ),
        (
            "[a()].sort();",
            "the trait `Ord` is not",
            "#[derive(Eq, Ord)]",
        ),
    ] {
        check(
            &format!(
                "fn main() {{ let mut v = Vec::from([a()]); {stmt} }} struct A {{ n: i32 }} fn a() -> A {{ A {{ n: 1 }} }}"
            ),
            &[message, "implemented for `A`", help, "test.ad:1:4"],
        );
    }
    check(
        "fn main() { Vec::from([a()]).first(); } struct A {} fn a() -> A { A {} }",
        &[
            "cannot use `first` for `Vec<A>`, because it copies the value, but `A` does not implement `Copy`",
            "`&v[0]`",
        ],
    );
    check(
        "fn f<T>(mut v: Vec<T>) { v.sort(); } fn main() { f(Vec::from([1])); }",
        &["`T: Ord`", "test.ad:1:28\n"],
    );
}

#[test]
fn arguments() {
    let v = "let mut v = Vec::from([1]);";
    for (stmt, message) in [
        ("v.sort(1);", "error[E0029]"),
        ("v.sort::<i32>();", "`sort` takes no generic arguments"),
        (
            "v.sort_by(|a, b| a < b);",
            "expected `Ordering`, found `bool`",
        ),
        ("v.retain(|x| x);", "expected `bool`, found `&{integer}`"),
        ("v.contains(1);", "expected `&{integer}`, found `{integer}`"),
        ("v.join(1);", "expected `string`, found `{integer}`"),
        (
            "v.extend(Vec::from([1]));",
            "the trait `Iterator` is not implemented for `Vec<i32>`",
        ),
        (
            "v.extend([\"a\"].iter());",
            "expected the associated type `Item`",
        ),
        (
            "Vec::<i32>::from([\"a\"]);",
            "expected `[i32; _]`, found `[string; 1]`",
        ),
        ("Vec::<i32, i32>::from([1]);", "`Vec` takes 1 generic"),
        ("Vec::from();", "error[E0029]"),
        ("let e = Vec::from([]);", "type annotations needed for `e`"),
        (
            "Vec::sort([3, 1]);",
            "expected `&mut Vec<_>`, found `[{integer}; 2]`",
        ),
        ("Vec::foo();", "no method named `foo` found for type `Vec`"),
        (
            "let f = Vec::sort;",
            "cannot use the method `sort` as a value",
        ),
        // 長さを変えるメソッドは、配列にはない
        (
            "let mut a = [1]; a.retain(|_| true);",
            "no method named `retain` found for type `[{integer}; 1]`",
        ),
        (
            "let mut a = [1]; a.extend(1..<2);",
            "no method named `extend` found",
        ),
    ] {
        check_main(&format!("{v} {stmt} v.push(1);"), &[message]);
    }
}

#[test]
fn borrow() {
    for (stmt, message) in [
        (
            "let v = Vec::from([1]); v.sort();",
            "cannot call `sort` that takes `&mut self`",
        ),
        (
            "let a = [1]; a.reverse();",
            "cannot call `reverse` that takes `&mut self`",
        ),
        (
            "let mut v = Vec::from([1]); let r = &v[0]; v.sort(); println!(*r);",
            "cannot borrow `v` as mutable because it is already borrowed",
        ),
        (
            "let mut v = Vec::from([1]); for _ in &v { v.reverse(); }",
            "cannot borrow `v` as mutable because it is already borrowed",
        ),
        (
            "let mut v = Vec::from([1]); v.retain(|x| { v.push(1); true });",
            "the closure cannot change `v` because it is mutably borrowed",
        ),
        (
            "let v = Vec::from([1]); let _w = v; v.is_empty();",
            "use of moved value: `v`",
        ),
    ] {
        check_main(stmt, &[message]);
    }
}

/// 標準ライブラリ以外では、型のメソッドを増やせない
#[test]
fn extension() {
    for ty in ["Vec<T>", "[T; 3]"] {
        check(
            &format!("impl<T> {ty} {{ fn f(&self) {{}} }} fn main() {{}}"),
            &["error: cannot write `impl` for", "test.ad:1:9\n"],
        );
    }
}
