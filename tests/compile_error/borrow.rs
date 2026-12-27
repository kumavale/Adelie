use super::check;

fn check_main(main: &str, expect: &[&str]) {
    let header = concat!(
        "struct S { v: Vec<i32>, n: i32 } enum E { A(string), B(i32) } ",
        "impl S { fn at(&mut self, i: i32) -> &mut i32 { &mut self.v[i] } ",
        "fn next(&mut self) -> i32 { self.n += 1; self.n } fn add(&mut self, n: i32) { self.n += n; } } ",
        "fn swap(a: &mut i32, b: &mut i32) { let old = *a; *a = *b; *b = old; } ",
        "fn put(place: &mut &i32, value: &i32) { *place = value; } ",
        "fn id(p: &i32) -> &i32 { p } fn eat(s: S) {} fn run(f: fn()) { f(); } ",
        "fn new() -> S { S { v: Vec::new(), n: 1 } }",
    );
    let main = format!("{header}\nfn main() {{ let mut v = Vec::new(); v.push(1);\n{main}\n}}");
    check(&main, &[expect, &["due to 1 previous error"]].concat());
}

/// `&T`の先にある値は変更できない
#[test]
fn shared() {
    let one = "due to 1 previous error";
    check(
        "fn set(p: &i32) { *p = 5; } fn main() {}",
        &[
            "error[E0030]: cannot assign to the dereferenced value, as `p` is a `&` reference",
            "test.ad:1:19\n",
            "receive `&mut i32` instead of `&i32`",
            one,
        ],
    );
    check(
        "fn add(v: &Vec<i32>) { v.push(1); v[0] = 2; } fn main() {}",
        &[
            "cannot call `push` that takes `&mut self`, as `v` is a `&` reference",
            "cannot assign to an element of `Vec`, as `v` is a `&` reference",
            "receive `&mut Vec<i32>` instead of `&Vec<i32>`",
        ],
    );
    check(
        "struct S { n: i32 } impl S { fn f(&self) { self.n = 1; } } fn main() {}",
        &[
            "cannot assign to field `n`, as `self` is a `&` reference",
            "receive `&mut self` instead of `&self`",
            one,
        ],
    );
    check(
        "struct S { n: i32 } impl S { fn f(&self) { let p = &mut self.n; *p = 1; } } fn main() {}",
        &[
            "cannot borrow `self.n` as mutable, as `self` is a `&` reference",
            one,
        ],
    );
    let help = "create the reference with `&mut` instead of `&`";
    check_main("let p = &v; p.push(2);", &["`p` is a `&` reference", help]);
    check_main(
        "for x in &v { *x += 1; }",
        &["`x` is a `&` reference", help],
    );
    check_main(
        "let e = E::B(1); match &e { E::B(n) => *n = 2, E::A(_) => {} }",
        &["`n` is a `&` reference", help],
    );
    // `&mut &T`や`&&mut T`の先も変更できない
    check_main(
        "let mut n = 1; let mut p = &n; let q = &mut p; **q = 2; n = 3; println!(n);",
        &["`*q` is a `&` reference"],
    );
    check_main(
        "let mut n = 1; let p = &mut n; let q = &p; **q = 2;",
        &["`q` is a `&` reference"],
    );
    check_main("*id(&v[0]) = 2;", &["as it is a `&` reference"]);
    check_main(
        "swap(&v[0], &mut 1);",
        &[
            "error[E0012]: expected `&mut i32`, found `&i32`",
            "write `&mut` instead of `&` to allow changing the value",
        ],
    );
    // `&T`を入れて、`&mut T`として取り出すことはできない
    check_main(
        "let mut a = 1; let b = 2; let mut p = &mut a; put(&mut p, &b); *p = 3;",
        &["expected `&mut &i32`, found `&mut &mut i32`"],
    );
    check_main(
        "let n = 1; let p = &mut n; *p = 2;",
        &[
            "cannot borrow `n` as mutable, as `n` is not declared as mutable",
            "test.ad:3:20\n",
        ],
    );
    // .NETの`ref`と`out`の引数
    check_main(
        "let mut n = 0; System::Int32::TryParse(\"1\", &n); n = 1; println!(n);",
        &["`(string, &mut i32)`"],
    );
}

/// 参照を使っている間は、参照先の値を変更できない
#[test]
fn conflict() {
    check_main(
        "let p = &mut v[0];\nv.push(2);\n*p = 100;",
        &[
            "cannot borrow `v` as mutable because it is already mutably borrowed",
            "test.ad:4:3\n",
            "the reference created at line 3 is used later through `p` at line 5",
        ],
    );
    check_main(
        "let p = &v[0]; v[0] = 2; println!(*p);",
        &["cannot assign to `v[..]` because it is borrowed"],
    );
    check_main(
        "let p = &v[0]; let w = v; println!(\"{} {}\", *p, w.len());",
        &["cannot move `v` because it is borrowed"],
    );
    check_main(
        "let p = &mut v[0]; println!(v.len()); *p = 2;",
        &["cannot borrow `v` because it is mutably borrowed"],
    );
    check_main(
        "let mut n = 1; let p = &mut n; println!(n); *p = 2;",
        &["cannot use `n` because it is mutably borrowed"],
    );
    check_main(
        "let s = new(); let p = &s; eat(s); println!(p.n);",
        &["cannot move `s` because it is borrowed"],
    );
    // 列挙型の値を調べている間に、別の値にする
    check_main(
        "let mut e = E::A(\"a\"); if let E::A(x) = &e { e = E::B(1); println!(*x); }",
        &["cannot assign to `e` because it is borrowed"],
    );
    check_main(
        "let mut e = E::B(1); match &mut e { E::B(x) => { e = E::A(\"a\"); *x = 2; } _ => {} }",
        &["cannot assign to `e` because it is mutably borrowed"],
    );
    // 参照から作った参照
    check_main(
        "let mut n = 1; let p = &mut n; let q = p; *p = 2; *q = 3;",
        &["cannot assign to `*p` because it is mutably borrowed"],
    );
    check_main(
        "let mut s = new(); s.v.push(1); let p = s.at(0); s.n = 2; *p = 3;",
        &["cannot assign to `s.n` because it is mutably borrowed"],
    );
    check_main(
        "let mut a = 1; let mut b = 2; let p = if v.len() > 1 { &mut a } else { &mut b }; b = 3; *p = b;",
        &["cannot assign to `b` because it is mutably borrowed"],
    );
    check_main(
        "let a = 1; let mut b = 2; let mut p = &a; put(&mut p, &b); b = 3; println!(\"{} {}\", *p, b);",
        &["cannot assign to `b` because it is borrowed"],
    );
}

/// 1つの式の中で、同じ値を2回使う
#[test]
fn expression() {
    let mutable = "cannot borrow `v[..]` as mutable because it is already mutably borrowed";
    check_main("swap(&mut v[0], &mut v[0]);", &[mutable, "test.ad:3:17\n"]);
    check_main(
        "let mut s = new(); swap(&mut s.n, s.at(0));",
        &["cannot borrow `s` as mutable because it is already mutably borrowed"],
    );
    check_main(
        "let mut s = new(); s.add(s.next());",
        &["cannot borrow `s` as mutable because it is already borrowed"],
    );
    check_main(
        "let mut s = new(); s.v[s.next()] = 1;",
        &["cannot borrow `s` as mutable because it is already borrowed"],
    );
    check_main(
        "let mut s = new(); s.v = { let p = &s.n; s.n = 2; let mut w = Vec::new(); w.push(*p); w };",
        &["cannot assign to `s.n` because it is borrowed"],
    );
    check(
        "#[derive(Eq)] struct P { x: i32 } fn main() { let mut p = P { x: 1 }; println!(p == { p = P { x: 2 }; P { x: 2 } }); }",
        &["cannot assign to `p` because it is borrowed"],
    );
}

/// 参照先の変数がなくなった後も、参照を使っている
#[test]
fn lifetime() {
    check_main(
        "let p: &i32;\n{ let n = 1; p = &n; }\nprintln!(*p);",
        &[
            "`n` does not live long enough",
            "test.ad:4:18\n",
            "the reference is used at line 5, after the block of `n` has ended",
        ],
    );
    check_main(
        "let p = { let n = 1; &n }; println!(*p);",
        &[
            "`n` does not live long enough",
            "the reference is used after the block of `n` has ended",
        ],
    );
    check_main(
        "let mut p = &v[0]; for i in 0..2 { println!(*p); let n = i; p = &n; }",
        &["`n` does not live long enough"],
    );
    check_main(
        "let p = { &new() }; println!(p.n);",
        &[
            "the temporary value does not live long enough",
            "store the value in a variable first",
        ],
    );
    let returned = |body: &str, expect: &str| {
        check(
            &format!("struct S {{ n: i32 }} fn id(p: &i32) -> &i32 {{ p }}\n{body} fn main() {{}}"),
            &[expect, "due to 1 previous error"],
        );
    };
    let local = "cannot return a reference to the local variable `n`";
    returned("fn f() -> &i32 { let n = 1; &n }", local);
    returned("fn f() -> &i32 { let n = 1; return id(&n); }", local);
    returned("fn f(n: i32) -> &i32 { &n }", local);
    returned("fn f(n: &i32) -> &&i32 { &n }", local);
    returned(
        "fn f(p: &i32) -> &i32 { let n = 1; if *p == 1 { p } else { &n } }",
        local,
    );
    returned(
        "fn f() -> &i32 { let n = 1; let p = &n; let q = &p; *q }",
        local,
    );
    returned(
        "fn f() -> &i32 { let mut n = Vec::new(); n.push(1); &n[0] }",
        local,
    );
    returned("fn f() -> &i32 { &1 }", "a reference to a temporary value");
    returned(
        "fn f() -> std::vec::IntoIter<i32> { let mut n = Vec::new(); n.push(1); n.iter() }",
        "cannot return a value that refers to the local variable `n`",
    );
}

/// 繰り返している間の変更
#[test]
fn iteration() {
    let help =
        "the loop is iterating over `v`. Change it after the loop, or `break` after changing it";
    check_main(
        "for x in &v { v[0] = *x + 1; }",
        &["cannot assign to `v[..]` because it is borrowed", help],
    );
    check_main(
        "for x in &mut v { *x = 1; v.pop(); }",
        &[
            "cannot borrow `v` as mutable because it is already mutably borrowed",
            help,
        ],
    );
    check_main(
        "for x in &mut v { *x = v.len(); }",
        &["cannot borrow `v` because it is mutably borrowed"],
    );
    check_main(
        "for x in v.iter() { v = Vec::new(); v.push(x); }",
        &["cannot assign to `v` because it is borrowed", help],
    );
    // 変数に入れたイテレータ
    check_main(
        "let mut it = v.iter(); v.push(2); println!(it.next().unwrap());",
        &[
            "cannot borrow `v` as mutable because it is already borrowed",
            "through `it`",
        ],
    );
    check_main(
        "for _ in v.iter().map(|x| { v.push(x); x }) {}",
        &["the closure cannot change `v` because it is borrowed"],
    );
}

/// クロージャは、外側の変数を共有しているので、呼び出す時に調べる
#[test]
fn closure() {
    let change = "the closure cannot change `v` because it is borrowed";
    check_main(
        "let add = || v.push(2); let p = &v[0]; add(); println!(*p);",
        &[change],
    );
    check_main("for _ in &v { run(|| v.push(2)); }", &[change]);
    check_main(
        "let mut fs: Vec<fn()> = Vec::new(); fs.push(|| v.push(2)); for _ in &v { fs[0](); }",
        &[change],
    );
    check_main(
        "let outer = || { let inner = || v.push(2); inner(); }; for _ in &v { outer(); }",
        &[change],
    );
    check_main(
        "let show = || println!(v.len()); let p = &mut v; show(); p.push(2);",
        &["the closure cannot use `v` because it is mutably borrowed"],
    );
    check_main(
        "let get = || &v[0]; let p = get(); v.push(2); println!(*p);",
        &["cannot borrow `v` as mutable because it is already borrowed"],
    );
    // クロージャの中
    check_main(
        "let f = || { let mut w = Vec::new(); w.push(1); let p = &w[0]; w.push(2); println!(*p); }; f();",
        &["cannot borrow `w` as mutable because it is already borrowed"],
    );
    check_main(
        "let f = |p: &Vec<i32>| p.push(1); f(&v);",
        &["`p` is a `&` reference"],
    );
}
