//! 構造体のフィールドや`Vec`などに入れた参照

use super::check;

const HEADER: &str = concat!(
    "struct Part { x: i32, name: string } struct View { part: &Part } ",
    "struct Key<U> { f: fn(&Part) -> U } struct Own { part: Part, view: Option<&Part> } ",
    "trait Make { type Item; fn make(&self) -> Self::Item; } trait Named { fn view(&self) -> View; } ",
    "fn part(x: i32) -> Part { Part { x, name: \"a\" } } fn view(p: &Part) -> View { View { part: p } } ",
    "fn id<T>(x: T) -> T { x } fn show(v: &Vec<&Part>) {} fn keep(v: &mut Vec<&Part>, p: &Part) { v.push(p); } ",
    "fn apply<T, U>(x: &T, f: fn(&T) -> U) -> U { f(x) } ",
    "fn empty<T>(x: &T) -> Vec<T> { Vec::new() }",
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
fn check_main(main: &str, expect: &[&str]) {
    check_items(&format!("fn main() {{ {main} }}"), expect);
}

/// 関数の中の値への参照は、何に入れても返せない
#[test]
fn returned() {
    let expect = ["cannot return a value that refers to the local variable `p`"];
    for (rettype, value) in [
        ("View", "View { part: &p }"),
        ("View", "view(&p)"),
        ("Vec<&Part>", "Vec::from([&p])"),
        ("Vec<&Part>", "{ let q = &p; empty(&q) }"),
        ("Option<&Part>", "Some(&p)"),
        ("Option<&string>", "Some(&p).map(|q| &q.name)"),
        ("(i32, &Part)", "(1, &p)"),
        ("Box<&Part>", "Box::new(&p)"),
        ("[&Part; 2]", "[&p; 2]"),
    ] {
        check_items(
            &format!("fn f() -> {rettype} {{ let p = part(1); {value} }} fn main() {{}}"),
            &expect,
        );
    }
    check_items(
        "fn f(p: Part) -> View { View { part: &p } } fn main() {}",
        &expect,
    );
    check_items(
        "fn f() -> &Part { let p = part(1); id(&p) } fn main() {}",
        &["cannot return a reference to the local variable `p`"],
    );
    check_items(
        "fn f() -> Option<&string> { let p = part(1); let o = Some(&p); let q = o?; Some(&q.name) } fn main() {}",
        &expect,
    );
    check_items(
        "fn f() -> Option<&i32> { Some(&(1 + 1)) } fn main() {}",
        &["cannot return a value that refers to a temporary value"],
    );
    check_items(
        "fn f(g: fn(&Part) -> View) -> View { let p = part(1); g(&p) } fn main() {}",
        &expect,
    );
}

/// 参照が入った値を使っている間は、参照先の値を変更したり、移動したりできない
#[test]
fn borrowed() {
    let expect = ["cannot assign to `p.x` because it is borrowed"];
    for (create, usage) in [
        ("let v = View { part: &p };", "println!(v.part.x);"),
        ("let v = view(&p); let q = v.part;", "println!(q.x);"),
        ("let v = Vec::from([&p]); let q = v[0];", "println!(q.x);"),
        ("let mut v = Vec::new(); v.push(&p);", "show(&v);"),
        ("let mut v = Vec::new(); keep(&mut v, &p);", "show(&v);"),
        ("let q = match (1, &p) { (_, q) => q };", "println!(q.x);"),
        ("let r = &p; let f = || r.x;", "println!(f());"),
        (
            "let v = view(&p); let View { part } = &v; let q = *part;",
            "println!(q.x);",
        ),
    ] {
        check_main(
            &format!("let mut p = part(1); {create} p.x = 2; {usage}"),
            &expect,
        );
    }
    check_main(
        "let p = part(1); let v = view(&p); let q = p; println!(v.part.x + q.x);",
        &["cannot move `p` because it is borrowed"],
    );
    check_main(
        "let p = part(1); let mut v = Vec::from([&p]); for q in &v { v.push(q); }",
        &["cannot borrow `v` as mutable because it is already borrowed"],
    );
    // 後始末でも使う
    check_items(
        "struct D { p: &Part } impl Drop for D { fn drop(&mut self) { println!(self.p.x); } } fn main() { let mut p = part(1); let _d = D { p: &p }; p.x = 1; }",
        &expect,
    );
}

/// 参照先の値がなくなった後は、参照が入った値を使えない
#[test]
fn lifetime() {
    let expect = ["`p` does not live long enough"];
    for (create, store, usage) in [
        ("let mut v = Vec::new();", "keep(&mut v, &p);", "show(&v);"),
        (
            "let q = part(2); let mut v = view(&q);",
            "v.part = &p;",
            "println!(v.part.x);",
        ),
        (
            "let q = part(2); let mut a = &q;",
            "let mut b = &p; std::mem::swap(&mut a, &mut b);",
            "println!(a.x);",
        ),
        (
            "let mut v = Vec::new();",
            "let w = Vec::from([&p]); v.extend(w);",
            "show(&v);",
        ),
        (
            "let mut v = Vec::new();",
            "apply(&p, |q| { v.push(q); });",
            "show(&v);",
        ),
        (
            "let f = |q: &Part| &q.name; let s;",
            "s = f(&p);",
            "println!(s);",
        ),
    ] {
        check_main(
            &format!("{create} {{ let p = part(1); {store} }} {usage}"),
            &expect,
        );
    }
    check_items(
        "fn f(v: &mut Vec<&Part>) { let p = part(1); v.push(&p); } fn main() {}",
        &expect,
    );
    check_items(
        "fn f(s: &mut Own) { s.view = Some(&s.part); } fn main() {}",
        &[
            "cannot store a reference to `s.part` in `s` itself",
            "help: store a copy of the value instead, such as `.clone()`",
        ],
    );
}

/// `&T`の先の値は、参照がどこに入っていても、変更したり移動したりできない
#[test]
fn readonly() {
    check_items(
        "fn f(v: &mut View) { v.part.x = 1; } fn main() {}",
        &["cannot assign to field `x`, as `v.part` is a `&` reference"],
    );
    check_items(
        "enum E { A(&Part) } fn f(e: &mut E) { match e { E::A(p) => { p.x = 1; } } } fn main() {}",
        &["cannot assign to field `x`, as `*p` is a `&` reference"],
    );
    check_items(
        "fn f(p: &&Part) -> Part { **p } fn main() {}",
        &["cannot move a value of type `Part` out of a reference"],
    );
    check_items(
        "fn f(p: &mut Part) {} fn main() { let mut p = part(1); let mut q = &mut p; f(&mut q); }",
        &["error[E0301]: expected `&mut Part`, found `&mut &mut Part`"],
    );
}

/// クロージャの引数の参照は、クロージャの外では使えない
#[test]
fn closure() {
    let expect = [
        "the result of the closure refers to its parameter",
        "help: the parameter can only be used in the closure",
    ];
    for f in [
        "|q| &q.name",
        "|q| View { part: q }",
        "|q| { if q.x > 0 { return &q.name; } &q.name }",
        "view",
    ] {
        check_main(&format!("let p = part(1); apply(&p, {f});"), &expect);
        check_main(
            &format!("let k = Key {{ f: {f} }}; (k.f)(&part(1));"),
            &expect,
        );
    }
    check_main(
        "let mut v = Vec::from([part(1)]); v.sort_by_key(|p| &p.name);",
        &expect,
    );
    // 参照を使うクロージャは、関数の外では使えない
    for body in ["|| p.x", "{ let v = view(p); || v.part.x }"] {
        check_items(
            &format!("fn f(p: &Part) -> fn() -> i32 {{ {body} }} fn main() {{}}"),
            &["a closure that uses a reference cannot be used after the function"],
        );
    }
    // 型引数が参照の場合は、呼び出す側で調べる
    for (item, main) in [
        (
            "fn make<T: Copy>(x: T) -> fn() -> T { || x }",
            "let f = make(&p); p.x = 2; f();",
        ),
        (
            "fn add<T: Copy>(all: &mut Vec<fn() -> T>, x: T) { all.push(|| x); }",
            "let mut all: Vec<fn() -> &Part> = Vec::new(); add(&mut all, &p); p.x = 2; all[0]();",
        ),
    ] {
        check_items(
            &format!("{item} fn main() {{ let mut p = part(1); {main} }}"),
            &["cannot assign to `p.x` because it is borrowed"],
        );
    }
}

/// トレイトの関数の戻り値が何を参照するかは、トレイトの宣言で決まる
#[test]
fn trait_result() {
    let expect = ["cannot return a value that refers to `self`", "help: "];
    check_items(
        "impl Make for Part { type Item = View; fn make(&self) -> View { View { part: self } } } fn main() {}",
        &expect,
    );
    check_items(
        "struct L { v: Vec<Part> } impl Iterator for L { type Item = &Part; fn next(&mut self) -> Option<&Part> { Some(&self.v[0]) } } fn main() {}",
        &expect,
    );
    check_items(
        "fn f<T: Named>(x: T) -> View { x.view() } fn main() {}",
        &["cannot return a value that refers to the local variable `x`"],
    );
}

/// 別のスレッドで使う型には、参照を入れられない
#[test]
fn shared() {
    check_main(
        "let p = part(1); let r = view(&p); std::thread::spawn(|| r.part.x).join().ignore();",
        &["cannot use `r` on another thread, because `Send` is not implemented for `View`"],
    );
    check_main(
        "let p = part(1); let m = std::sync::Mutex::new(Some(&p)); m.lock(|x| *x = None);",
        &["`Mutex<Option<&Part>>` cannot contain a reference"],
    );
    check_items(
        "fn f<T>(x: T) { let _m = std::sync::Mutex::new(Some(x)); } fn main() { let p = part(1); f(&p); }",
        &["`f` uses `Mutex<Option<&Part>>`, which cannot contain a reference"],
    );
}

/// .NETの型には、参照を入れられない
#[test]
fn dotnet() {
    check_items(
        "fn f(x: System::Nullable<&i32>) {} fn main() {}",
        &["cannot use a reference as a generic argument of `Nullable`, because it is a .NET type"],
    );
    check_main(
        "let p = part(1); let _a: System::Object = &p;",
        &["error[E0301]: expected `Object`, found `&Part`"],
    );
    // `Vec`は、.NETの`List<T>`のメソッドも使える
    for main in [
        "let mut v = Vec::new(); { let p = part(1); v.Add(&p); } show(&v);",
        "let v = { let p = part(1); let v = Vec::from([&p]); v.GetRange(0, 1) }; show(&v);",
    ] {
        check_main(main, &["`p` does not live long enough"]);
    }
}

/// 値を作れない型と、定数
#[test]
fn definition() {
    check_items(
        "struct N { p: &N } fn main() {}",
        &["a value of the struct `N` can never be created"],
    );
    check_items(
        "const A: Option<&i32> = Some(&1); fn main() { println!(A.is_some()); }",
        &["cannot use a reference in a constant"],
    );
}

/// `unfold`の状態に入れた参照
#[test]
fn unfold() {
    check_items(
        "fn f() -> std::iter::Unfold<&Part, i32> { let p = part(1); std::iter::unfold(&p, |p| Some((p.x, p))) } fn main() {}",
        &["cannot return a value that refers to the local variable `p`"],
    );
    check_items(
        "fn f(p: &Part) -> dyn Iterator<Item = i32> { std::iter::unfold(p, |p| Some((p.x, p))) } fn main() {}",
        &["a `dyn` value that contains a reference cannot be used after the function"],
    );
    check_main(
        "let mut v = Vec::from([1]); let mut it = std::iter::unfold(&v, |v| Some((v.len(), v))); v.push(2); it.next();",
        &["cannot borrow `v` as mutable because it is already borrowed"],
    );
}
