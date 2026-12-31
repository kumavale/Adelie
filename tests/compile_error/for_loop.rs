use super::check;

/// `s`は`S`、`v`は`Vec<string>`、`o`は`Vec<Option<i32>>`
#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) {
    let vars = "let s = S { x: 1 }; let mut v = Vec::<string>::new(); let mut o = Vec::<Option<i32>>::new();";
    check(
        &format!("struct S {{ x: i32 }} fn main() {{ {vars}\n{stmts} }}"),
        expects,
    );
}

#[test]
fn not_iterable() {
    check_main(
        "for i in 10 {}",
        &[
            "cannot iterate over a value of type `{integer}`",
            "use a range: `0..<10`",
            "test.ad:2:10\n",
        ],
    );
    check_main(
        "let n = 10; for i in n {}",
        &[
            "cannot iterate over a value of type `{integer}`",
            "use a range: `0..<n`",
        ],
    );
    check_main(
        "for i in v.len() {}",
        &[
            "cannot iterate over a value of type `i32`",
            "use a range: `0..<n`",
        ],
    );
    check_main(
        "for c in \"abc\" {}",
        &[
            "cannot iterate over a value of type `string`",
            "use `.chars()`",
        ],
    );
    check_main(
        "for x in s {}",
        &["cannot iterate over a value of type `S`"],
    );
    check_main(
        "for x in Some(1) {}",
        &[
            "cannot iterate over a value of type `Option<{integer}>`",
            "use `if let` to get the value",
        ],
    );
    check_main(
        "for x in main() {}",
        &["cannot iterate over a value of type `()`"],
    );
    check_main(
        "for x in ()..<() {}",
        &["cannot iterate over a range of `()`"],
    );
    check_main(
        "for x in undefined {}",
        &["error[E0201]", "due to 1 previous error"],
    );
    check_main(
        "let v = Vec::new(); for x in v {}",
        &["type annotations needed for `v`"],
    );
    check(
        "fn f<T>(x: T) { for y in x {} } fn main() {}",
        &["cannot iterate over a value of type `T`"],
    );
}

#[test]
fn enumerable() {
    check_main(
        "for x in System::Collections::ArrayList() {}",
        &[
            "cannot iterate over a value of type `ArrayList`",
            "`System::Linq::Enumerable::Cast::<T>(..)`",
        ],
    );
    check_main(
        "for x in System::Text::StringBuilder() {}",
        &[
            "cannot iterate over a value of type `StringBuilder`",
            "`System::Collections::Generic::IEnumerable`",
        ],
    );
    check_main(
        "for x in System::Linq::Enumerable::Range(0, 3) { let s: string = x; }",
        &["error[E0301]"],
    );
    check_main(
        "let d = System::Collections::Generic::Dictionary(); for x in d {}",
        &["type annotations needed for `d`"],
    );
}

#[test]
fn range() {
    check_main(
        "for x in 0.0..<1.0 {}",
        &[
            "cannot iterate over a range of `{float}`",
            "the ends of the range must be integers or `char`",
            "test.ad:2:10\n",
        ],
    );
    check(
        "fn f<T>(x: T, y: T) { for z in x..<y {} } fn main() {}",
        &[
            "cannot iterate over a range of `T`",
            "add a bound to the generic parameter: `T: std::iter::Step`",
        ],
    );
    check_main(
        "for x in \"a\"..<=\"b\" {}",
        &["cannot iterate over a range of `string`"],
    );
    check_main(
        "for x in 0..<'a' {}",
        &["the types of both ends of the range are different: `{integer}` and `char`"],
    );
    check_main(
        "let n: i64 = 1; let m: i32 = 2; for x in m..<n {}",
        &["the types of both ends of the range are different: `i32` and `i64`"],
    );
    check_main(
        "for i in 1.. {}",
        &[
            "the end of the range is missing",
            "test.ad:2:11\n",
            "due to 1 previous error",
        ],
    );
    check_main(
        "for i in ..<3 {}",
        &[
            "the start of the range is missing",
            "test.ad:2:10\n",
            "due to 1 previous error",
        ],
    );
    check_main(
        "for i in 0..<3..<5 {}",
        &["error[E0101]", "expected `{`, found `..<`"],
    );
    // 終わりを含むかを、必ず書く
    for (code, position) in [
        ("for i in 0..3 {}", "test.ad:2:11\n"),
        ("let r = 0..3;", "test.ad:2:10\n"),
        ("(0..3).count();", "test.ad:2:3\n"),
    ] {
        check_main(
            code,
            &[
                "`..` does not show whether the range includes its end",
                "help: write `..<` to exclude the end, or `..<=` to include it",
                position,
                "due to 1 previous error",
            ],
        );
    }
    check_main(
        "for i in 0..=3 {}",
        &[
            "`..=` cannot be used for a range",
            "help: write `..<=` to include the end",
            "test.ad:2:11\n",
            "due to 1 previous error",
        ],
    );
    // 範囲の値
    check_main("let r = 0..<'a';", &["error[E0301]", "test.ad:2:13\n"]);
    check_main(
        "let r = 0..<;",
        &["the end of the range is missing", "due to 1 previous error"],
    );
    check_main(
        "let r = 0..;",
        &["the end of the range is missing", "due to 1 previous error"],
    );
    check_main(
        "let r = ..<3;",
        &[
            "the start of the range is missing",
            "due to 1 previous error",
        ],
    );
    let ends = "the ends of the range must be integers or `char`";
    check_main(
        "let r = 0.0..<1.0; for x in r {}",
        &[
            "cannot iterate over a value of type `Range<{float}>`",
            ends,
            "test.ad:2:29\n",
            "due to 1 previous error",
        ],
    );
    check_main(
        "let r = \"a\"..<=\"b\"; for x in r {}",
        &[
            "cannot iterate over a value of type `RangeInclusive<string>`",
            ends,
        ],
    );
    check_main(
        "let r = 0..<3; for x in r {} for x in r {}",
        &["use of moved value: `r`", "`.clone()`", "test.ad:2:39\n"],
    );
    check_main(
        "let r = 0..<3; for x in &r {}",
        &[
            "cannot iterate over a value of type `&Range<{integer}>`",
            "iterate over the value instead of the reference",
            "test.ad:2:25\n",
        ],
    );
    check_main(
        "let r = std::ops::RangeInclusive { start: 0, end: 3, is_empty: false };",
        &["error[E0205]", "field `is_empty`"],
    );
    check(
        "fn f<T>(a: T, b: T) { let r = a..<b;\nfor x in r {} } fn main() {}",
        &[
            "cannot iterate over a value of type `Range<T>`",
            "`T: std::iter::Step`",
            "test.ad:2:10\n",
        ],
    );
    check(
        "fn f<T>(a: T) {\nlet r = a..<a; } fn main() {}",
        &["use of moved value: `a`", "test.ad:2:13\n"],
    );
    check(
        "fn f<I: Iterator>(items: I) {} fn main() {\nf(\"a\"..<\"b\"); }",
        &[
            "the trait `Step` is not implemented for `string`",
            ends,
            "test.ad:2:1\n",
        ],
    );
}

#[test]
fn iterator_methods() {
    let header = "struct S {} fn f<I: Iterator>(items: I) {}";
    let check_main =
        |main: &str, expect: &[&str]| check(&format!("{header} fn main() {{\n{main} }}"), expect);
    let one = "due to 1 previous error";
    // `Vec`
    check_main(
        "let mut v = Vec::new(); v.push(1); v.map(|x| x);",
        &[
            "error[E0202]",
            "`map` found for type `Vec<{integer}>`",
            "help:",
            "`.iter()` or `.into_iter()`",
            one,
        ],
    );
    check_main(
        "let mut v = Vec::new(); v.push(1); f(v);",
        &[
            "the trait `Iterator` is not implemented for `Vec<i32>`",
            "`.iter()` or `.into_iter()`",
            "test.ad:2:36\n",
            one,
        ],
    );
    // 要素が`Copy`ではない場合は、要素への参照になる
    check_main(
        "let mut v = Vec::new(); v.push(S {}); for x in v.iter() { let _s: S = x; }",
        &["expected `S`, found `&S`", one],
    );
    check(
        "fn f<T>(v: &Vec<T>) -> Option<T> { v.iter().next() } fn main() {}",
        &["expected `Option<T>`, found `Option<&T>`"],
    );
    // 要素の型は、`Vec`や配列の型で決まる。違う型を書くと、メモリの内容を別の型の値として扱うことになる
    for receiver in ["[1, 2]", "Vec::<i32>::new()"] {
        for method in ["iter", "into_iter"] {
            check_main(
                &format!("for x in {receiver}.{method}::<string>() {{ println!(x); }}"),
                &[
                    &format!("`{method}` takes no generic arguments"),
                    &format!("test.ad:2:{}\n", 11 + receiver.len()),
                    one,
                ],
            );
        }
    }
    check_main(
        "let v = Vec::<i32>::new(); v.into_iter(); v.len();",
        &["use of moved value: `v`", "test.ad:2:43\n", one],
    );
    check(
        "fn f(v: &Vec<i32>) { v.into_iter(); } fn main() {}",
        &[
            "cannot move a value of type `Vec<i32>` out of a reference",
            one,
        ],
    );
    // `iter`で繰り返している間の変更
    let resize = "cannot borrow `v` as mutable because it is already borrowed";
    check_main(
        "let mut v = Vec::new(); for x in v.iter() { v.push(x + 1); }",
        &[resize, "test.ad:2:47\n", one],
    );
    check_main(
        "let mut v = Vec::new(); for x in v.iter().map(|x| x + 1).rev() {}",
        &[
            "no method named `rev`",
            "call it before the other methods",
            one,
        ],
    );
    check_main(
        "let mut v = Vec::new(); v.push(1); for x in v.iter().rev().map(|x| x + 1) { v.push(x); }",
        &[resize, one],
    );
    // 条件と、クロージャの型
    check_main(
        "let mut v = Vec::new(); v.push(S {}); v.into_iter().max();",
        &[
            "the trait `Ord` is not implemented for `S`",
            "`#[derive(Eq, Ord)]`",
            one,
        ],
    );
    check_main(
        "let mut v = Vec::new(); v.push(S {}); v.into_iter().sum();",
        &["the trait `Add` is not implemented for `S`", one],
    );
    check_main(
        "(0..<3).chain('a'..<'c').count();",
        &[
            "expected the associated type `Item` of `Range<char>` to be `{integer}`, found `char`",
            "required by a bound of `chain`",
            one,
        ],
    );
    check_main(
        "(0..<3).filter(|x| x % 2 == 0).count();",
        &[
            "error[E0307]",
            "add `*` to use the value that the reference points to",
            one,
        ],
    );
    check_main(
        "(0..<3).collect::<i32>();",
        &["`collect` takes no generic arguments", one],
    );
    check_main(
        "let r = 0..<3; r.any(|x| x == 1);",
        &["error[E0603]", "`r` is not declared as mutable", one],
    );
    check_main(
        "let r = 0..<3; r.map(|x| x); r.count();",
        &["use of moved value: `r`", "test.ad:2:30\n", one],
    );
    check(
        "fn f<T>(x: T) { x.count(); } fn main() {}",
        &["error[E0202]", "`T: Iterator`", one],
    );
    check(
        "fn f<I: Iterator>(items: I) { items.max(); } fn main() {}",
        &[
            "the trait `Ord` is not implemented for `I::Item`",
            "`I::Item: Ord`",
            one,
        ],
    );
    // `next`以外は上書きできない
    check(
        "struct S {} impl Iterator for S { type Item = i32; fn next(&mut self) -> Option<i32> { None } fn count(self) -> i32 { 1 } } fn main() {}",
        &[
            "`count` of the trait `Iterator` cannot be overridden",
            "test.ad:1:98\n",
            one,
        ],
    );
}

#[test]
fn iterator() {
    check(
        "struct S {} fn main() {\nfor x in (S {}) {} }",
        &[
            "cannot iterate over a value of type `S`",
            "help:",
            "`impl Iterator for S { .. }`",
            "test.ad:2:11\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn f<T>(x: T) {\nfor y in x {} } fn main() {}",
        &[
            "cannot iterate over a value of type `T`",
            "help:",
            "`T: Iterator`",
            "test.ad:2:10\n",
        ],
    );
    let header = "struct C { n: i32 } impl Iterator for C { type Item = i32; fn next(&mut self) -> Option<i32> { None } }";
    let check_c =
        |main: &str, expect: &[&str]| check(&format!("{header} fn main() {{\n{main} }}"), expect);
    check_c(
        "let c = C { n: 1 }; for x in c {} c.n;",
        &["use of moved value: `c`", "test.ad:2:35\n"],
    );
    check_c(
        "for x in (C { n: 1 }) { let y: string = x; }",
        &["error[E0301]", "due to 1 previous error"],
    );
    check_c(
        "for 1 in (C { n: 1 }) {}",
        &[
            "the pattern of `for` must match all of the values",
            "test.ad:2:5\n",
        ],
    );
    check_c(
        "let c = C { n: 1 }; let f = || { for x in c {} };",
        &["cannot move `c` out of a closure", "test.ad:2:43\n"],
    );
    check_c(
        "let c = C { n: 1 }; for x in &c {}",
        &[
            "cannot iterate over a value of type `&C`",
            "`while let Some(x) = value.next()`",
        ],
    );
    check(
        "fn f<I: Iterator>(items: I) { for x in items {\nprintln!(x); } } fn main() {}",
        &[
            "cannot print a value of type `I::Item`",
            "`I::Item: Display`",
            "test.ad:2:10\n",
        ],
    );
    check(
        "struct S {} impl Iterator for S { fn next(&mut self) -> Option<i32> { None } } fn main() {}",
        &[
            "not all associated types of the trait `Iterator` are specified, missing: `Item`",
            "`type Item = i32;`",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn syntax() {
    check_main(
        "for i 0..<3 {}",
        &["error[E0101]", "expected `in`, found `0`"],
    );
    check_main(
        "for (i in 0..<3) {}",
        &[
            "error[E0105]",
            "the values after `for` are not written in parentheses",
        ],
    );
    check_main("for i in 0..<3 { 7 }", &["error[E0301]", "test.ad:2:18\n"]);
    check_main(
        "for i in { continue; 0..<3 } {}",
        &["cannot `continue` in the condition of a loop"],
    );
    check_main(
        "let x: i32 = for i in 0..<3 {};",
        &["error[E0301]", "due to 1 previous error"],
    );
    check(
        "fn f() -> i32 { for i in 0..<3 { return i; } } fn main() {}",
        &["error[E0301]"],
    );
}

#[test]
fn pattern() {
    check_main(
        "for Some(x) in &o {}",
        &[
            "the pattern of `for` must match all of the values, but `Option::None` is not covered",
            "`if let` in the body",
            "test.ad:2:5\n",
        ],
    );
    check_main(
        "for 1 in 0..<3 {}",
        &["the pattern of `for` must match all of the values"],
    );
    check_main("for i in 0..<3 { i = 2; }", &["error[E0603]", "`i`"]);
    check_main("for i in 0..<3 {} println!(i);", &["error[E0201]", "`i`"]);
    check_main("for S { y } in 0..<3 {}", &["due to"]);
}

#[test]
fn moved() {
    check_main(
        "for x in v {}\nv.len();",
        &[
            "use of moved value: `v`",
            "to use it after the loop, iterate over a reference: `for .. in &v`",
            "test.ad:3:1\n",
        ],
    );
    check_main("loop { for x in v {} }", &["use of moved value: `v`"]);
    check_main(
        "for i in 0..<2 { for x in v {} }",
        &["use of moved value: `v`"],
    );
    check(
        "fn f(v: &Vec<string>) { for x in *v {} } fn main() {}",
        &[
            "cannot move a value of type `Vec<string>` out of a reference",
            "`for .. in v`",
        ],
    );
    check(
        "struct S { v: Vec<string> } fn f(s: &S) { for x in s.v {} } fn main() {}",
        &[
            "cannot move a value of type `Vec<string>` out of a reference",
            "`for .. in &s.v`",
        ],
    );
    check_main(
        "let a = S { x: 1 }; for i in 0..<2 { let b = a; }",
        &["use of moved value: `a`"],
    );
}

#[test]
fn assignment() {
    // 1回も実行しない場合や、2回以上実行する場合がある
    check_main(
        "let x: i32; for i in 0..<3 { x = i; break; } println!(x);",
        &["error[E0604]", "`x`"],
    );
    check_main(
        "let x: i32; for i in 0..<3 { x = i; }",
        &["error[E0603]", "`x`"],
    );
    check_main(
        "let x: i32; for i in 0..<3 { x = i; continue; }",
        &["error[E0603]", "`x`"],
    );
}

#[test]
fn resized() {
    const MESSAGE: &str = "cannot borrow `v` as mutable because it is already borrowed";
    check_main(
        "for x in &v { v.push(\"a\"); }",
        &[
            MESSAGE,
            "the loop is iterating over `v`",
            "Change it after the loop, or `break` after changing it",
            "test.ad:2:17\n",
            "due to 1 previous error",
        ],
    );
    check_main(
        "for x in &v { if v.len() < 3 { v.pop(); continue; } break; }",
        &[MESSAGE],
    );
    check_main(
        "for x in &v { for y in &v { v.push(\"a\"); break; } }",
        &[MESSAGE, "due to 1 previous error"],
    );
    check_main(
        "let r = &mut v; for x in &*r { r.push(\"a\"); }",
        &["cannot borrow `*r` as mutable because it is already borrowed"],
    );
    check(
        "struct S { v: Vec<i32> } fn f(s: &mut S) { for x in &s.v { s.v.push(1); } } fn main() {}",
        &["cannot borrow `s.v` as mutable because it is already borrowed"],
    );
}

/// `D`の`iter`などを呼び出す
#[track_caller]
fn check_iter(methods: &str, iter: &str, expects: &[&str]) {
    check(
        &format!(
            "use std::ops::Range; struct D {{ v: Vec<i32> }} impl D {{ {methods} }} fn f(mut d: D) {{\nfor x in {iter} }} fn main() {{}}"
        ),
        expects,
    );
}

#[test]
fn iter_method() {
    const ITER: &str = "fn iter(&self) -> Range<i32> { 0..<3 }";
    check_iter(
        "",
        "&d {}",
        &[
            "cannot iterate over a value of type `&D`",
            "help: write the method `iter(&self)` of `D` that returns an iterator",
            "test.ad:2:10\n",
            "due to 1 previous error",
        ],
    );
    check_iter(
        ITER,
        "d {}",
        &[
            "cannot iterate over a value of type `D`",
            "help: write `&` before the value to call the method `iter`",
        ],
    );
    check_iter(
        ITER,
        "&mut d {}",
        &[
            "cannot iterate over a value of type `&mut D`",
            "help: use `&` instead of `&mut` to call the method `iter`",
        ],
    );
    check_iter(
        "fn iter(&self) -> i32 { 3 }",
        "&d {}",
        &[
            "cannot iterate over a value of type `&D`, because its method `iter` returns `i32`",
            "help: return a value that implements `Iterator` from `iter`",
            "test.ad:2:10\n",
            "due to 1 previous error",
        ],
    );
    // 同じ値を返しても、繰り返し呼び出さない
    check_iter(
        "fn iter(&self) -> &D { self }",
        "&d {}",
        &["because its method `iter` returns `&D`"],
    );
    // 引数のないメソッドだけを呼び出す
    for method in [
        "fn iter(&self, n: i32) -> Range<i32> { 0..<n }",
        "fn iter() -> Range<i32> { 0..<3 }",
    ] {
        check_iter(
            method,
            "&d {}",
            &["cannot iterate over a value of type `&D`"],
        );
    }
    check_iter(
        "fn iter(&mut self) -> Range<i32> { 0..<3 }",
        "&d {}",
        &["cannot call `iter` that takes `&mut self`"],
    );
    check(
        "mod m { pub struct D {} impl D { fn iter(&self) -> std::ops::Range<i32> { 0..<3 } } } fn main() { for x in &(m::D {}) {} }",
        &["method `iter` is private"],
    );
}

#[test]
fn iter_method_borrow() {
    const ITER: &str = "fn iter(&self) -> std::vec::IntoIter<i32> { self.v.iter() } fn into_iter(self) -> std::vec::IntoIter<i32> { self.v.into_iter() }";
    check_iter(
        ITER,
        "&d { d.v.push(x); }",
        &[
            "cannot borrow `d.v` as mutable because it is already borrowed",
            "the loop is iterating over `d`",
        ],
    );
    check_iter(
        ITER,
        "d {} println!(d.v.len());",
        &["use of moved value: `d`"],
    );
}
