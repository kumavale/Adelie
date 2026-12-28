//! `std::collections`と、`map[&key]`

use super::check;

fn check_main(source: &str, expects: &[&str]) {
    let uses = "use std::collections::{BinaryHeap, HashMap, HashSet, VecDeque};";
    let items = "struct A { n: Vec<i32> } fn a() -> A { A { n: Vec::new() } }";
    check(
        &format!("{uses} {items}\nfn main() {{ {source} }}"),
        expects,
    );
}

/// 必要なトレイトを実装していない型
#[test]
fn missing_trait() {
    check_main(
        "let mut m = HashMap::new(); m.insert(a(), 1);",
        &[
            "the trait `Hash` is not implemented for `A`",
            "add `#[derive(Hash)]` to `A`",
        ],
    );
    check_main(
        "HashSet::from([a()]);",
        &["the trait `Hash` is not implemented for `A`"],
    );
    check_main(
        "let mut h = BinaryHeap::new(); h.push(a());",
        &["the trait `Ord` is not implemented for `A`"],
    );
    check(
        "#[derive(Hash)] struct A { b: B } struct B {} fn main() {}",
        &["cannot derive `Hash` for `A`"],
    );
}

/// 値をコピーするメソッドの代わりに、参照を使う方法を説明する
#[test]
fn copied_values() {
    for (stmt, name, help) in [
        ("HashMap::from([(1, a())]).get(&1);", "get", "`&map[&key]`"),
        (
            "HashMap::from([(1, a())]).values();",
            "values",
            "`for (key, value) in &map`",
        ),
        (
            "HashMap::from([(1, a())]).iter();",
            "iter",
            "`for (key, value) in &map`",
        ),
        ("VecDeque::from([a()]).get(0);", "get", "`&queue[i]`"),
        ("VecDeque::from([a()]).front();", "front", "`&queue[0]`"),
        (
            "VecDeque::from([a()]).back();",
            "back",
            "`&queue[queue.len() - 1]`",
        ),
        ("VecDeque::from([a()]).iter();", "iter", "`for x in &queue`"),
        ("BinaryHeap::<A>::new().peek();", "peek", "`for x in &heap`"),
    ] {
        check_main(
            stmt,
            &[
                &format!("cannot use `{name}` for `"),
                "but `A` does not implement `Copy`",
                help,
            ],
        );
    }
}

/// `map[&key]`は、値への`&`の参照になる
#[test]
fn index() {
    let map = "let mut m = HashMap::from([(1, a())]);";
    let help = "`[..]` only refers to the value. Use the methods such as `modify` to change it";
    for (stmt, expects) in [
        (
            "m[&1] = a();",
            [
                "cannot assign to this value, because `[..]` only refers to it",
                "use the methods such as `insert` and `modify`",
            ],
        ),
        (
            "m[&1].n = Vec::new();",
            ["cannot assign to field `n`, as it is a `&` reference", help],
        ),
        (
            "m[&1].n.push(1);",
            [
                "cannot call `push` that takes `&mut self`, as it is a `&` reference",
                help,
            ],
        ),
        ("let r = &mut m[&1];", ["as mutable", help]),
        (
            "let b = m[&1];",
            [
                "cannot move a value of type `A` out of a reference",
                "test.ad:2:61\n",
            ],
        ),
        (
            "let b = &m[&1]; m.clear(); println!(b.n.len());",
            [
                "cannot borrow `m` as mutable because it is already borrowed",
                "used later through `b`",
            ],
        ),
        (
            "&m[1];",
            ["expected `&{integer}`, found `{integer}`", "test.ad:2:55\n"],
        ),
        (
            "&m[&\"a\"];",
            ["expected `&{integer}`, found `&string`", "test.ad:2:55\n"],
        ),
    ] {
        check_main(&format!("{map} {stmt}"), &expects);
    }
    check_main(
        "let mut m = HashMap::from([(1, 2)]); m[&1] += 1;",
        &["cannot assign to this value"],
    );
    check_main(
        "let q = VecDeque::from([1]); q[\"a\"];",
        &["expected `i32`, found `string`"],
    );
    check_main(
        "let s = HashSet::from([1]); s[0];",
        &["cannot index into a value of type `HashSet<{integer}>`"],
    );
    check_main(
        "let o = Some(1); o[0];",
        &["cannot index into a value of type `Option<{integer}>`"],
    );
    // プログラムの型の`index`は、`[..]`では呼び出さない
    check(
        "struct S {} impl S { fn index(&self, i: &i32) -> &i32 { i } } fn main() { let s = S {}; s[&1]; }",
        &["cannot index into a value of type `S`"],
    );
}

/// 参照したキーの参照は、値の参照には含まれない
#[test]
fn returned_reference() {
    let main = "use std::collections::HashMap; fn main() {}";
    check(
        &format!(
            "{main} fn f(m: &HashMap<i32, string>) -> &string {{ let k = 1; g(&m[&k]) }} fn g(s: &string) -> &string {{ let t = *s; &t }}"
        ),
        &["cannot return a reference to the local variable `t`"],
    );
    check(
        &format!("{main} fn f() -> &string {{ let m = HashMap::from([(1, \"a\")]); &m[&1] }}"),
        &["cannot return a reference to the local variable `m`"],
    );
}

#[test]
fn iterate() {
    let map = "let mut m = HashMap::from([(1, a())]);";
    for (stmt, expects) in [
        (
            "for (k, _) in &m { m.remove(k); }",
            [
                "cannot borrow `m` as mutable because it is already borrowed",
                "the loop is iterating over `m`",
            ],
        ),
        (
            "for (_, v) in &mut m { v.n.push(1); }",
            [
                "cannot iterate over a value of type `&mut HashMap<{integer}, A>`",
                "use `&` instead of `&mut`",
            ],
        ),
        (
            "for (k, _) in m { println!(k); } println!(m.len());",
            ["use of moved value: `m`", "test.ad:2:94\n"],
        ),
        (
            "for (_, v) in &m { v.n.push(1); }",
            ["cannot call `push` that takes `&mut self`", "reference"],
        ),
    ] {
        check_main(&format!("{map} {stmt}"), &expects);
    }
}
