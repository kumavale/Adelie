use super::check;

fn check_main(main: &str, expect: &[&str]) {
    let header = concat!(
        "struct S { v: Vec<i32>, n: i32 } enum E { A(string), B(i32) } ",
        "impl S { fn at(&mut self, i: i32) -> &mut i32 { &mut self.v[i] } ",
        "fn next(&mut self) -> i32 { self.n += 1; self.n } fn add(&mut self, n: i32) { self.n += n; } } ",
        "fn swap(a: &mut i32, b: &mut i32) { let old = *a; *a = *b; *b = old; } ",
        "fn put(place: &mut &i32, value: &i32) { *place = value; } ",
        "fn id(p: &i32) -> &i32 { p } fn eat(s: S) {} fn run(f: fn()) { f(); } ",
        "fn inner(p: &mut &mut i32) -> &i32 { &**p } ",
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
            "error[E0603]: cannot assign to the dereferenced value, as `p` is a `&` reference",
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
            "error[E0301]: expected `&mut i32`, found `&i32`",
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
    // 後ろに進まない分岐は、式の型に影響しない
    check_main(
        "*(if v.len() > 5 { std::process::exit(1) } else { &v[0] }) = 2;",
        &["as it is a `&` reference"],
    );
    check_main(
        "let o = Some(new()); let s = *(match &o { None => std::process::exit(1), Some(s) => s });",
        &["cannot move a value of type `S` out of a reference"],
    );
    check_main(
        "let n = 1; *(if v.len() > 5 { &mut v[0] } else { &n }) = 2;",
        &["as it is a `&` reference"],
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
    // `&mut &mut T`を通して作った参照を使っている間は、内側の`&mut T`からも変更できない
    check_main(
        "let mut p = &mut v; let q = &mut p; let r = &(**q)[0]; p[0] = 50; println!(*r);",
        &["cannot assign to `p[..]` because it is mutably borrowed"],
    );
    check_main(
        "let mut a = 1; let mut p = &mut a; let q = &mut p; let r = &mut **q; *p = 5; *r += 1;",
        &["cannot assign to `*p` because it is mutably borrowed"],
    );
    check_main(
        "let mut p = &mut v; let q = &p; for x in &**q { p.push(*x); }",
        &["cannot borrow `*p` as mutable because it is already borrowed"],
    );
    check_main(
        "let mut a = 1; let mut p = &mut a; let r = inner(&mut p); *p = 5; println!(*r);",
        &["cannot assign to `*p` because it is mutably borrowed"],
    );
    check_main(
        "let mut a = 1; let mut p = &mut a; let q = &p; let r = id(id(&**q)); *p = 5; println!(*r);",
        &["cannot assign to `*p` because it is borrowed"],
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
    // 引数や添字を計算する前から、`v`の`&mut`を使っている
    check_main(
        "let r = &mut v; v.push({ *r = Vec::new(); 5 });",
        &[
            "cannot borrow `v` as mutable because it is already mutably borrowed",
            "test.ad:3:19\n",
        ],
    );
    check_main(
        "let r = &mut v; println!(v[{ r.clear(); 0 }]);",
        &[
            "cannot borrow `v` because it is mutably borrowed",
            "test.ad:3:27\n",
        ],
    );
}

/// 比べたり表示したりする値は、全ての値を計算するまで変更できない
#[test]
fn inspected() {
    let check_main = |main: &str, expect: &[&str]| {
        let items = concat!(
            "struct A { n: i32 } impl Drop for A { fn drop(&mut self) {} } ",
            "impl Eq for A { fn eq(&self, other: &A) -> bool { self.n == other.n } } ",
            "impl Display for A { fn to_string(&self) -> string { self.n.to_string() } } ",
            "fn a(n: i32) -> A { A { n } }",
        );
        let main = format!("{items}\nfn main() {{ {main} }}");
        check(&main, &[expect, &["due to 1 previous error"]].concat());
    };
    let expect = ["cannot assign to `x` because it is borrowed"];
    check_main(
        "let mut x = Box::new(a(1)); println!(x == { x = Box::new(a(2)); Box::new(a(1)) });",
        &expect,
    );
    check_main(
        "let mut x = a(1); println!(\"{} {}\", x, { x = a(2); 0 });",
        &[expect[0], "test.ad:2:54\n"],
    );
    check_main(
        "let mut x = a(1); assert_eq!(x, { x = a(2); a(3) });",
        &expect,
    );
    check(
        "fn f<T: Eq>(x: T, y: T, z: T) -> bool { let mut x = x; x == { x = y; z } } fn main() {}",
        &expect,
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
        "let mut p = &v[0]; for i in 0..<2 { println!(*p); let n = i; p = &n; }",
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
    returned(
        "fn f() -> &i32 { &(1 + 1) }",
        "a reference to a temporary value",
    );
    returned(
        "fn f() -> std::vec::IntoIter<i32> { let mut n = Vec::new(); n.push(1); n.iter() }",
        "cannot return a value that refers to the local variable `n`",
    );
    // クロージャが使う変数
    returned(
        "fn f() -> &i32 { let mut n = 1; let g = || n += 1; g(); &n }",
        local,
    );
    check_main(
        "let f: fn(); let p; { let mut n = 1; f = || n = 9; p = &n; } f(); println!(*p);",
        &["`n` does not live long enough"],
    );
    // 引数の参照の先に入れる
    let short = "`n` does not live long enough";
    returned("fn f(p: &mut &i32) { let n = 1; *p = &n; }", short);
    returned("fn f(p: &mut &i32, n: i32) { *p = &n; }", short);
    returned(
        "fn f(p: &mut &i32) { let n = 1; if n == 1 { *p = &n; return; } println!(n); }",
        short,
    );
    returned(
        "fn f(p: &mut std::vec::IntoIter<i32>) { let mut n = Vec::new(); n.push(1); *p = n.iter(); }",
        short,
    );
    check(
        "struct H { v: Vec<i32>, it: std::vec::IntoIter<i32> }\nimpl H { fn reset(&mut self) { self.it = self.v.iter(); } } fn main() {}",
        &[
            "cannot store a reference to `self.v` in `self` itself",
            "help: store a copy of the value instead, such as `.clone()`",
            "test.ad:2:49\n",
            "due to 1 previous error",
        ],
    );
}

/// 関数が終わった後も使えるクロージャが、引数の参照の先にある`Vec`のイテレータを使う
#[test]
fn captured_iterator() {
    let expect = [
        "a closure that uses a reference cannot be used after the function",
        "help: clone the value before the closure, and use it instead of the reference",
        "due to 1 previous error",
    ];
    check(
        "fn f(v: &Vec<i32>) -> fn() -> Option<i32> { let mut it = v.iter(); || it.next() } fn main() {}",
        &[&expect[..], &["test.ad:1:68\n"]].concat(),
    );
    check(
        "struct S { f: fn() -> Option<i32> } impl S { fn set(&mut self, v: &Vec<i32>) { let mut it = v.iter(); self.f = || it.next(); } } fn main() {}",
        &expect,
    );
    check_main(
        "let f = |v: &Vec<i32>| { let mut it = v.iter(); || it.next() }; println!(f(&v)());",
        &expect[..2],
    );
    // 参照ではなく、イテレータを受け取る場合は、呼び出す側で調べる
    let next = "fn next(it: std::vec::IntoIter<i32>) -> fn() -> Option<i32> { let mut it = it; || it.next() }";
    check(
        &format!(
            "{next} fn main() {{ let mut v = Vec::new(); v.push(1); let f = next(v.iter()); v[0] = 2; println!(f()); }}"
        ),
        &["cannot assign to `v[..]` because it is borrowed"],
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

/// 自作の型の値は、`Copy`を実装していなければ、参照の先や`Vec`の中からコピーせずに、移動しようとする
#[test]
fn move_out_of_a_place() {
    for (value, column, place) in [
        ("*r", 9, "a reference"),
        ("v[0]", 10, "`Vec`"),
        ("r.up()", 9, "a reference"),
    ] {
        check(
            &format!(
                "struct C {{ n: i32 }} impl C {{ fn up(self) -> C {{ self }} }}
fn main() {{ let r = &C {{ n: 1 }}; let mut v = Vec::new(); v.push(C {{ n: 1 }});
let c = {value};
println!(c.n + r.n + v[0].n); }}"
            ),
            &[
                &format!("cannot move a value of type `C` out of {place}"),
                &format!("test.ad:3:{column}\n"),
                "help: add `#[derive(Copy)]` to `C`",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "struct C { n: i32 } struct O { c: C } fn eat(c: C) {}
fn main() { let o = O { c: C { n: 1 } }; eat(o.c); eat(o.c); }",
        &["use of moved value: `o.c`", "test.ad:2:56\n"],
    );
}

/// 後からクロージャの中身や、クロージャが使う変数が変わる場合
#[test]
fn changed_closure() {
    let change = "the closure cannot change `v` because it is borrowed";
    // クロージャは変数を共有しているので、別の値を入れた後も、その変数を使う
    check_main(
        "let f = || v[0] = 9; v = Vec::new(); v.push(7); let p = &v[0]; f(); println!(*p);",
        &[change],
    );
    check_main(
        "let mut f: fn() = || {}; let g = || f(); f = || v[0] = 9; let p = &v[0]; g(); println!(*p);",
        &[change],
    );
    let fs = "let mut fs: Vec<fn()> = Vec::new();";
    check_main(
        &format!(
            "{fs} let add = |f: fn()| fs.push(f); add(|| v[0] = 9); let p = &v[0]; fs[0](); println!(*p);"
        ),
        &[change],
    );
    check_main(
        &format!(
            "{fs} let add = || fs.push(|| v[0] = 9); add(); let p = &v[0]; fs[0](); println!(*p);"
        ),
        &[change],
    );
}

/// クロージャが値を使っている間に、同じ値を変更する別のクロージャを呼び出す
#[test]
fn reentry() {
    let expect = [
        "the closure cannot change `v` because it is borrowed",
        "help: the closure created at line 3 uses `v` while it calls the other closure",
        "test.ad:4:1\n",
    ];
    check_main(
        "let each = |f: fn(i32)| { for x in &v { f(*x); } };\neach(|x| v.push(x));",
        &expect,
    );
    check_main(
        "let add = || v.push(1); let each = || for x in &v { add(); println!(*x); };\neach();",
        &expect,
    );
    check_main(
        "let mut f: fn(i32) = |_| {}; f = |n| { for _ in &v { if n > 0 { f(n - 1); } } v.push(n); };\nf(2);",
        &expect,
    );
    check_main(
        "let get = |f: fn(&i32)| f(&v[0]); get(|x| { v.clear(); println!(*x); });",
        &expect[..1],
    );
}

/// クロージャが返したり、変数に入れたりするイテレータ
#[test]
fn iterator_of_closure() {
    let expect = [
        "cannot assign to `v[..]` because it is borrowed",
        "through `it`",
    ];
    let end = "v[0] = 9; println!(it.next());";
    check_main(
        &format!("let items = || v.iter(); let mut it = items(); {end}"),
        &expect,
    );
    let it = "let mut it = Vec::new().into_iter();";
    check_main(
        &format!("{it} let set = || it = v.iter(); set(); {end}"),
        &expect,
    );
    check_main(
        &format!(
            "{it} let set = |p: &mut std::vec::IntoIter<i32>| *p = v.iter(); set(&mut it); {end}"
        ),
        &expect,
    );
    // 変更した後で作ったクロージャも、前に作ったイテレータを使う
    check_main(
        "let mut it = v.iter(); v[0] = 9; let next = || it.next(); println!(next());",
        &expect,
    );
    check_main(
        "let mut it = v.iter(); let f = || it.next(); v[0] = 9; let g = || f(); println!(g());",
        &[expect[0], "through `f`"],
    );
    check_main(
        "let make = || { let mut it = v.iter(); || it.next() }; let f = make(); v[0] = 9; println!(f());",
        &[expect[0], "through `f`"],
    );
}

/// 演算子や`Drop`などが呼び出すクロージャ
#[test]
fn implicit_call() {
    let check_main = |main: &str, expect: &[&str]| {
        let items = concat!(
            "struct A { f: fn() } impl Drop for A { fn drop(&mut self) { (self.f)(); } } ",
            "struct B { f: fn() -> i32 } impl Eq for B { fn eq(&self, other: &B) -> bool { (self.f)() == (other.f)() } } ",
            "impl Display for B { fn to_string(&self) -> string { (self.f)().to_string() } } ",
            "impl std::ops::Neg for B { fn neg(self) -> B { println!((self.f)()); self } }",
        );
        let main = format!(
            "{items}\nfn main() {{ let mut v = Vec::new(); v.push(1);\n{main}\nprintln!(*p); }}"
        );
        let change = "the closure cannot change `v` because it is borrowed";
        check(
            &main,
            &[expect, &[change, "due to 1 previous error"]].concat(),
        );
    };
    let dropped = "help: the closure is called when the value is dropped, but the reference created at line 3 is used later through `p` at line 4";
    check_main(
        "let p = &v[0]; { let _x = A { f: || v[0] = 9 }; }",
        &[dropped, "test.ad:3:22\n"],
    );
    check_main(
        "let mut x = A { f: || v[0] = 9 }; let p = &v[0]; x = A { f: || {} };",
        &[dropped, "test.ad:3:50\n"],
    );
    let after = |main: &str| {
        let help = "help: the reference created at line 3 is used later through `p` at line 4";
        check_main(
            &format!("let x = B {{ f: || {{ v[0] = 9; 1 }} }}; let p = &v[0]; {main}"),
            &[help],
        );
    };
    after("println!(x == B { f: || 1 });");
    after("println!(x);");
    after("let _y = -x;");
}

/// 値を使い終わった時の`drop`だけが、参照を使う場合
#[test]
fn used_by_drop() {
    let items = concat!(
        "struct Own { n: i32 } struct R { own: &Own } impl Drop for R { fn drop(&mut self) { println!(self.own.n); } } ",
        "struct F { f: fn() -> i32 } impl Drop for F { fn drop(&mut self) { println!((self.f)()); } }",
    );
    for (main, expect) in [
        (
            "let mut own = Own { n: 1 };\nlet r = R { own: &own };\nown.n = 2;",
            [
                "cannot assign to `own.n` because it is borrowed",
                "help: the reference created at line 3 may be used when `r` is dropped",
                "test.ad:4:1",
            ],
        ),
        (
            "let v = Vec::from([1]);\nlet x = F { f: || v.len() };\nlet _moved = v;",
            [
                "use of moved value: `v`",
                "help: `v` is used by the closure created at line 3, which may be called when the value is dropped",
                "test.ad:3:5",
            ],
        ),
    ] {
        check(&format!("{items} fn main() {{\n{main} }}"), &expect);
    }
}
