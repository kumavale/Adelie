//! `x[i]`のためのトレイト

use super::check;

const ONE: &str = "due to 1 previous error";

/// `R`は値を読むだけで、`W`は値を変更できる
const HEADER: &str = "use std::ops::{Index, IndexMut}; struct S { v: Vec<i32> }
    struct R { v: Vec<i32> } impl Index<i32> for R { type Output = i32; fn index(&self, i: i32) -> &i32 { &self.v[i] } }
    struct W { v: Vec<i32> } impl Index<(i32, i32)> for W { type Output = i32; fn index(&self, (x, y): (i32, i32)) -> &i32 { &self.v[x + y] } }
    impl IndexMut<(i32, i32)> for W { fn index_mut(&mut self, (x, y): (i32, i32)) -> &mut i32 { &mut self.v[x + y] } }
    struct N { v: Vec<Vec<i32>> } impl Index<i32> for N { type Output = Vec<i32>; fn index(&self, i: i32) -> &Vec<i32> { &self.v[i] } }
    impl IndexMut<i32> for N { fn index_mut(&mut self, i: i32) -> &mut Vec<i32> { &mut self.v[i] } }";

fn check_items(items: &str, expect: &[&str]) {
    check(
        &format!("{HEADER}\n{items} fn main() {{}}"),
        &[expect, &[ONE]].concat(),
    );
}

/// `x`は、それぞれの構造体の値
fn check_with(params: &str, body: &str, expect: &[&str]) {
    check_items(&format!("fn f({params}) {{\n{body} }}"), expect);
}

#[test]
fn not_implemented() {
    check_with(
        "x: S",
        "x[0];",
        &[
            "cannot index into a value of type `S`",
            "help: implement the trait: `impl Index<i32> for S { .. }`",
            "test.ad:8:2\n",
        ],
    );
    check_with(
        "x: S",
        "x[0, \"a\"] = 1;",
        &["help: implement the trait: `impl Index<(i32, string)> for S { .. }`"],
    );
    check_items(
        "fn f<T>(x: T) { x[0]; }",
        &[
            "cannot index into a value of type `T`",
            "help: add a bound to the generic parameter: `T: Index<i32>`",
        ],
    );
    check_with(
        "x: Box<W>",
        "x[0, 1];",
        &[
            "cannot index into a value of type `Box<W>`",
            "help: add `*` to use the value in the `Box`, such as `(*x)[..]`",
        ],
    );
    check_with(
        "x: R",
        "x[0..<1];",
        &["cannot use a range as the index of a value of type `R`"],
    );
}

#[test]
fn types() {
    check_with(
        "x: W",
        "x[0];",
        &["expected `(i32, i32)`, found `{integer}`", "test.ad:8:3\n"],
    );
    check_with("x: R", "x[\"a\"];", &["expected `i32`, found `string`"]);
    check_with(
        "mut x: W",
        "x[0, 1] = \"a\";",
        &["expected `i32`, found `string`"],
    );
    let each = "help: write each index in its own `[ ]`: `x[..][..]`";
    check_with(
        "x: Vec<Vec<i32>>",
        "x[0, 1];",
        &["expected `i32`, found `({integer}, {integer})`", each],
    );
    check_with(
        "x: [[i32; 2]; 2]",
        "x[0, 1];",
        &["expected `i32`, found `({integer}, {integer})`", each],
    );
    check_with(
        "x: Vec<i32>",
        "x[0, 1];",
        &["expected `i32`, found `({integer}, {integer})`"],
    );
    check_with(
        "x: R",
        "x[0, 1, 2, 3, 4, 5, 6, 7];",
        &[
            "a tuple can have at most 7 values, but this has 8",
            "test.ad:8:3\n",
        ],
    );
    check(
        "fn main() { let x = [1]; x[0,]; }",
        &["expected an expression, found `]`", "test.ad:1:31\n"],
    );
}

#[test]
fn changes() {
    let bodies = ["x[0] = 1;", "x[0] += 1;", "let r = &mut x[0]; *r = 1;"];
    for body in bodies {
        check_with(
            "mut x: R",
            body,
            &[
                "cannot change this value, because `IndexMut<i32>` is not implemented for `R`",
                "help: implement the trait: `impl IndexMut<i32> for R { .. }`",
            ],
        );
    }
    check_items(
        "fn f<T: Index<i32, Output = i32>>(x: &mut T) { x[0] = 1; }",
        &[
            "cannot change this value, because `IndexMut<i32>` is not implemented for `T`",
            "help: add a bound to the generic parameter: `T: IndexMut<i32>`",
        ],
    );
    let bodies = [
        "x[0, 1] = 1;",
        "x[0, 1] += 1;",
        "let r = &mut x[0, 1]; *r = 1;",
        "let f = |i| { x[i, 1] = 1; }; f(0);",
    ];
    for body in bodies {
        let expect = "cannot change this value, as `x` is not declared as mutable";
        check_with("x: W", body, &["error[E0603]", expect]);
    }
    for body in ["x[0].push(1);", "x[0][1] = 1;"] {
        let expect = "cannot change this value, as `x` is not declared as mutable";
        check_with("x: N", body, &["error[E0603]", expect]);
    }
    check_with(
        "x: &W",
        "x[0, 1] = 1;",
        &[
            "cannot change this value, as `x` is a `&` reference",
            "help: receive `&mut W` instead of `&W`",
        ],
    );
    check_with(
        "mut x: W",
        "let r = &mut x[0, 1]; x[0, 0] = 2; *r = 1;",
        &["cannot borrow `x` as mutable because it is already mutably borrowed"],
    );
}

#[test]
fn moves() {
    check_with(
        "x: N",
        "let _y = x[0];",
        &[
            "cannot move a value of type `Vec<i32>` out of a reference",
            "help: use `.clone()`",
        ],
    );
    // `index`と`index_mut`が同じ場所を返すとは限らないので、元の値を移動できない
    let header = "struct M { v: Vec<i32> } impl std::ops::Add for M { fn add(self, other: M) -> M { other } }
        struct L { v: Vec<M> } impl Index<i32> for L { type Output = M; fn index(&self, i: i32) -> &M { &self.v[i] } }
        impl IndexMut<i32> for L { fn index_mut(&mut self, i: i32) -> &mut M { &mut self.v[0] } }";
    check_items(
        &format!("{header} fn f(mut x: L, m: M) {{ x[0] += m; }}"),
        &["cannot move a value of type `M` out of a reference"],
    );
}

#[test]
fn implementations() {
    check_items(
        "impl IndexMut<i32> for S { fn index_mut(&mut self, i: i32) -> &mut i32 { &mut self.v[i] } }",
        &[
            "the trait `Index<i32>` is not implemented for `S`",
            "help: it is required, because `Index<i32>` is a supertrait of `IndexMut`",
        ],
    );
    let types = [
        "Vec<i32>",
        "[i32; 2]",
        "std::collections::HashMap<string, i32>",
        "std::collections::VecDeque<i32>",
    ];
    for ty in types {
        let shown = ty.replace("std::collections::", "");
        check_items(
            &format!(
                "impl Index<string> for {ty} {{ type Output = i32; fn index(&self, s: string) -> &i32 {{ panic!() }} }}"
            ),
            &[&format!("cannot change the meaning of `[ ]` of `{shown}`")],
        );
    }
}
