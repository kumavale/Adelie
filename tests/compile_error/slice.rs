//! `Vec`や配列の一部を参照する`&[T]`

use super::check;

const HEADER: &str = concat!(
    "struct Part { name: string } struct Holder { s: &[i32] } struct Old { s: &Vec<i32> } ",
    "impl Drop for Part { fn drop(&mut self) {} } ",
    "impl Holder { fn rest(&self) -> &[i32] { &self.s[1..] } fn first(&self) -> &i32 { &self.s[0] } ",
    "fn found(&self) -> Option<&i32> { Some(&self.s[0]) } } ",
    "impl Old { fn rest(&self) -> &[i32] { &self.s[1..] } } ",
    "trait Get { fn all(&self) -> &[i32]; } impl Get for Vec<i32> { fn all(&self) -> &[i32] { self } } ",
    "fn len(s: &[i32]) -> i32 { s.len() } fn id(s: &[i32]) -> &[i32] { s } ",
    "fn pick<T>(s: &[T], x: &T) -> &T { if s.is_empty() { x } else { &s[0] } } ",
    "fn parts() -> Vec<Part> { Vec::from([Part { name: \"a\" }]) } fn same(s: &[Part]) -> &[Part] { s }",
);

/// `items`の2行目に、期待したエラーが1つだけあることを確認する
#[track_caller]
fn check_items(items: &str, expect: &[&str]) {
    check(
        &format!("{HEADER}\n{items}"),
        &[expect, &["test.ad:2:", "due to 1 previous error"]].concat(),
    );
}

#[track_caller]
fn check_main(stmts: &str, expect: &[&str]) {
    check_items(&format!("fn main() {{ {stmts} }}"), expect);
}

/// `&[T]`を使っている間は、元の値を変更できない
#[test]
fn borrowed() {
    let expect = ["cannot borrow `v` as mutable because it is already borrowed"];
    for (create, usage) in [
        ("let s = &v[..];", "s.len()"),
        ("let s: &[i32] = &v;", "s.len()"),
        ("let s: &[i32] = &v; let s = &s[1..];", "s.len()"),
        ("let s: &[i32] = &v; let s = &s;", "s.len()"),
        ("let s: &[i32] = &v; let x = &s[0];", "x"),
        ("let s = v.get_range(0..<1);", "s.is_some()"),
        ("let s = v.chunks(1).next().unwrap();", "s.len()"),
        ("let s = v.windows(1);", "s.count()"),
        ("let s = Holder { s: &v };", "s.s.len()"),
        ("let s = Holder { s: &v }; let s = s.rest();", "s.len()"),
        ("let s = Holder { s: &v }; let s = s.first();", "s"),
        (
            "let s = Holder { s: &v }; let s = s.found();",
            "s.is_some()",
        ),
        ("let s = Old { s: &v }; let s = s.rest();", "s.len()"),
        ("let s = { let h = Holder { s: &v }; h.s };", "s.len()"),
        ("let s = v.all();", "s.len()"),
        ("let s = id(id(&v));", "s.len()"),
        ("let s = pick(&v, &1);", "s"),
        (
            "let mut s = Vec::new(); { let t: &[i32] = &v; s.push(t); }",
            "s.len()",
        ),
        ("let mut s: &[i32] = &[]; s = &v;", "s.len()"),
        ("let s = if v.len() > 1 { &v } else { &[] };", "s.len()"),
        ("let s = &v[..]; let s = || s.len();", "s()"),
        ("let f = |s: &[i32]| &s[1..]; let s = f(&v);", "s.len()"),
        ("let [_, s @ ..] = &v else { return; };", "s.len()"),
        ("let s: &[i32] = &v; let [s, ..] = s else { return; };", "s"),
        (
            "let s: &[i32] = &v; let ([_, s @ ..], _) = (s, 1) else { return; };",
            "s.len()",
        ),
    ] {
        check_main(
            &format!("let mut v = Vec::from([1]); {create} v.push(1); println!({usage});"),
            &expect,
        );
    }
    for stmt in [
        "for x in &v[..] { v.push(*x); }",
        "for s in v.chunks(1) { v.push(s[0]); }",
        "let mut s: &[i32] = &v; while !s.is_empty() { s = &s[1..]; v.push(1); }",
        "match &v { [_, s @ ..] => { v.push(1); println!(s.len()); } [] => {} }",
    ] {
        check_main(&format!("let mut v = Vec::from([1]); {stmt}"), &expect);
    }
    check_main(
        "let v = parts(); let s: &[Part] = &v; drop(v); println!(s.len());",
        &["cannot move `v` because it is borrowed"],
    );
    // 元の変数ではなく、元の値を参照する
    check(
        &format!(
            "{HEADER} fn main() {{ let mut v = Vec::from([1, 2]); \
             let s = {{ let h = Holder {{ s: &v }}; h.rest() }}; println!(s.len()); \
             let x = {{ let s: &[i32] = &v; &s[0] }}; println!(x); v.push(1); \
             let e: i32 = \"\"; println!(e); }}"
        ),
        &["expected `i32`, found `string`", "due to 1 previous error"],
    );
}

/// 参照先の値よりも長く使えない
#[test]
fn returned() {
    let local = "cannot return a reference to the local variable `v`";
    for (function, message) in [
        ("fn f() -> &[i32] { let v = Vec::from([1]); &v }", local),
        ("fn f() -> &[i32] { let v = [1]; &v[1..] }", local),
        ("fn f() -> &[i32] { let v = [1]; id(&v) }", local),
        (
            "fn f() -> &[i32] { let v = Vec::from([1]); let [_, s @ ..] = &v else { return &[]; }; s }",
            local,
        ),
        (
            "fn f() -> &i32 { let v = [1]; let s: &[i32] = &v; &s[0] }",
            local,
        ),
        (
            "fn f(n: i32) -> &[i32] { &[n] }",
            "cannot return a reference to a temporary value",
        ),
        (
            "fn f() -> Holder { let v = [1]; Holder { s: &v } }",
            "cannot return a value that refers to the local variable `v`",
        ),
    ] {
        check_items(&format!("{function} fn main() {{}}"), &[message]);
    }
    check_main(
        "let s; { let v = [1]; s = &v[..]; } println!(s.len());",
        &["`v` does not live long enough"],
    );
    check_main(
        "let v = [1]; let s; { let t: &[i32] = &v; s = &t; } println!(s.len());",
        &["`t` does not live long enough"],
    );
    check_main(
        "let s = same(&parts()); println!(s.len());",
        &["the temporary value does not live long enough"],
    );
}

#[test]
fn types() {
    for (ty, message, help) in [
        (
            "[i32]",
            "a slice can be used only as a reference",
            "write `&[T]` to refer to elements, `[T; 3]` for an array, or `Vec<T>`",
        ),
        (
            "&mut [i32]",
            "a slice cannot be changed, so there is no `&mut [T]`",
            "use `&mut Vec<T>` to change the elements",
        ),
        (
            "&[&mut i32]",
            "cannot store a `&mut` reference in a slice",
            "help: ",
        ),
    ] {
        check_items(
            &format!("fn f(s: {ty}) {{}} fn main() {{}}"),
            &[message, help],
        );
    }
    let inside = "write `&v[..]` to convert it to a slice before it is stored in another value";
    for (stmts, expect) in [
        (
            "len(&Vec::from([\"a\"]));",
            &["error[E0012]: expected `&[i32]`, found `&Vec<string>`"][..],
        ),
        (
            "let v = [1]; let s: &Vec<i32> = &v[..]; println!(s.len());",
            &["error[E0012]: expected `&Vec<i32>`, found `&[i32]`"],
        ),
        (
            "let v = [1]; let s: Option<&[i32]> = Some(&v); println!(s.is_some());",
            &[
                "expected `Option<&[i32]>`, found `Option<&[i32; 1]>`",
                inside,
            ],
        ),
        (
            "let v = [1]; let s: Box<&[i32]> = Box::new(&v); println!(s.len());",
            &["expected `Box<&[i32]>`, found `Box<&[i32; 1]>`", inside],
        ),
        (
            "let v = Vec::from([1]); let mut s = &v; let t: &mut &[i32] = &mut s; println!(t.len());",
            &["expected `&mut &[i32]`, found `&mut &Vec<i32>`"],
        ),
        (
            "let v = [1]; let s: &[i32] = &v; println!(s == v);",
            &["no implementation for `&[i32]` == `[i32; 1]`"],
        ),
        (
            "let v = [1]; let s: &[i32] = &v; println!(s == &[\"a\"]);",
            &["no implementation for `&[i32]` == `[string; 1]`"],
        ),
        (
            "let v = [1]; let s = &v as &[i32]; println!(s.len());",
            &["cannot cast as `&[i32]`"],
        ),
    ] {
        check_main(stmts, expect);
    }
    check(
        "const A: &[i32] = &[1, 2]; fn main() { println!(A.len()); }",
        &["cannot use a reference in a constant"],
    );
}

#[test]
fn ranges() {
    let only = "a slice can be used only as a reference";
    let example = "write `&` before it, such as `&v[1..<3]`";
    let refers = "cannot assign to this value, because `[..]` only refers to it";
    for (stmts, expect) in [
        ("let s = v[..]; println!(s.len());", &[only, example][..]),
        ("println!(len(v[1..<2]));", &[only, example]),
        (
            "let s = &mut v[1..]; println!(s.len());",
            &["a slice cannot be changed, so there is no `&mut` reference to it"],
        ),
        ("v[..<1] = [3];", &["error[E0019]"]),
        ("v[..<1][0] = 3;", &[refers]),
        ("let s = &v[..]; s[0] = 3;", &[refers]),
        (
            "let r = 0..<1; println!(v[r]);",
            &[
                "expected `i32`, found `Range<{integer}>`",
                "write the range in `[ ]`, such as `&v[a..<b]`, or use `get_range`",
            ],
        ),
        (
            "println!(len(&v[\"a\"..]));",
            &["expected `i32`, found `string`"],
        ),
        (
            "println!(len(&v[0..<\"a\"]));",
            &["expected `i32`, found `string`"],
        ),
        (
            "println!(len(&v[0..<]));",
            &["the end of the range is missing"],
        ),
        (
            "println!(len(&v[0..2]));",
            &["`..` does not show whether the range includes its end"],
        ),
        (
            "println!(len(&v[0..=2]));",
            &["`..=` cannot be used for a range"],
        ),
        (
            "let n = 1; println!(n[1..<2]);",
            &["cannot use a range as the index of a value of type `{integer}`"],
        ),
        (
            "let s = \"abc\"; println!(&mut s[1..]);",
            &["a slice cannot be changed"],
        ),
        (
            "let p = parts(); let s = &p[..]; let x = s[0]; println!(x.name);",
            &["cannot move a value of type `Part` out of a reference"],
        ),
    ] {
        let declare = if stmts.contains("v[") {
            "let mut v = Vec::from([1]);"
        } else {
            ""
        };
        check_main(&format!("{declare} {stmts}"), expect);
    }
}

#[test]
fn dotnet() {
    let reason = "a reference cannot be stored in a .NET object";
    check_main(
        "let s = System::Collections::Generic::Stack::<&[i32]>(); println!(s.get_Count());",
        &[
            "cannot use `&[i32]` as the generic argument `T` of `Stack`",
            reason,
        ],
    );
    check_items(
        "fn f(s: &System::Collections::Generic::Stack<&[i32]>) {} fn main() {}",
        &["cannot use a reference as a generic argument of `Stack`"],
    );
    check_main(
        "let v = [1]; let s: &[i32] = &v; System::Console::WriteLine(s);",
        &["no overload of `WriteLine` takes `(&[i32])`"],
    );
    check_main(
        "let v = [1]; let s: &[i32] = &v; let t = std::thread::spawn(|| s.len()); println!(t.join().is_ok());",
        &["cannot use `s` on another thread, because `Send` is not implemented for `&[i32]`"],
    );
    check_main(
        "let v = [1]; let s: &[i32] = &v; println!(s.count);",
        &["error[E0031]: field `count` of struct `Slice` is private"],
    );
}
