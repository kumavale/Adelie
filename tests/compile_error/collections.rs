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

/// `get`などは、値が`Copy`かによって、値のコピーか、値への参照を返す
#[test]
fn copied_or_borrowed() {
    let v = "let mut v = Vec::from([a()]);";
    let m = "let mut v = HashMap::from([(1, a())]);";
    let s = "let mut v = HashSet::from([\"a\"]);";
    let q = "let mut v = VecDeque::from([a()]);";
    for (stmt, value) in [
        (v, "v.get(0).unwrap()"),
        (v, "v.first().unwrap()"),
        (v, "v.last()"),
        (v, "v.iter()"),
        (v, "v.iter().rev()"),
        (v, "v.iter().map(|a| &a.n)"),
        (v, "v.iter().filter(|a| a.n.is_empty()).collect()"),
        (m, "v.get(&1).unwrap()"),
        (m, "v.values()"),
        (m, "v.iter().next().unwrap().1"),
        (q, "v.get(0)"),
        (q, "v.front().unwrap()"),
        (q, "v.back().unwrap()"),
        (q, "v.iter()"),
    ] {
        check_main(
            &format!("{stmt} let r = {value}; v.clear(); drop(r);"),
            &[
                "cannot borrow `v` as mutable because it is already borrowed",
                "used later through `r`",
            ],
        );
    }
    // `Vec`の`iter`は、コピーする場合も、`Vec`を使いながら1つずつコピーする
    check_main(
        "let mut v = Vec::from([1]); let r = v.iter(); v.clear(); drop(r);",
        &["cannot borrow `v` as mutable because it is already borrowed"],
    );
    // 値をコピーした後は、元のコレクションを変更できる
    check_main(
        &format!("{s} let r = v.iter(); v.clear(); drop(r); let () = 1;"),
        &[
            "expected `{integer}`, found `()`",
            "due to 1 previous error",
        ],
    );
    check(
        "use std::collections::HashSet; use std::hash::Hash; fn main() {} fn f<T: Hash + Eq>(a: HashSet<T>, mut b: HashSet<T>) { let r = a.union(&b); b.clear(); drop(r); }",
        &["cannot borrow `b` as mutable because it is already borrowed"],
    );
    check(
        "fn f(v: &Vec<string>) -> std::slice::Iter<string> { v.iter() } fn main() {}",
        &["expected `Iter<string>`, found `IntoIter<string>`"],
    );
    check(
        "fn f<T>(v: Vec<T>) -> std::slice::Iter<T> { v.iter() } fn main() {}",
        &["cannot return a value that refers to the local variable `v`"],
    );
}

/// 値の型が分からないうちに呼び出した場合は、`Copy`だと仮定する
#[test]
fn decided_later() {
    let message = "the type of the values was not known when `iter` was called, but it is `A`";
    check_main(
        "let mut v = Vec::new(); println!(v.iter().count()); v.push(a());",
        &[
            message,
            "write the type of the variable: `let x: Vec<A> = ..;`",
        ],
    );
    check_main(
        "let mut m = HashMap::new(); m.get(&1).is_some(); m.insert(1, a());",
        &["was not known when `get` was called, but it is `A`"],
    );
}

/// 値の型が分からないと、どちらのメソッドを使うのかを決められない
#[test]
fn as_function() {
    let help = "call it as a method, such as `v.get(..)`";
    check_main(
        "Vec::get(&Vec::from([1]), 0);",
        &["cannot use `Vec::get` as a function", help],
    );
    check_main(
        "let f = HashMap::<i32, i32>::get;",
        &["cannot use `HashMap::get` as a function", help],
    );
    check_main(
        "Vec::from([1]).get_copied(0);",
        &["error[E0205]: method `get_copied` is private"],
    );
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
