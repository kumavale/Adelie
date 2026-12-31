//! `dyn Trait`

use super::check;

const HEADER: &str = concat!(
    "trait Shape { fn area(&self) -> f64; fn set(&mut self) {} } ",
    "struct Circle { r: f64 } impl Shape for Circle { fn area(&self) -> f64 { self.r } } ",
    "struct View { of: &Circle } impl Shape for View { fn area(&self) -> f64 { self.of.r } } ",
    "struct Hold<T> { x: T } impl<T> Shape for Hold<T> { fn area(&self) -> f64 { 0.0 } } ",
    "struct Other {} trait Named { fn name(&self) -> string; } trait Both: Shape + Named {} ",
    "fn circle() -> Circle { Circle { r: 1.0 } } fn own(x: dyn Shape) {} fn read(x: &dyn Shape) {}",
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

#[test]
fn types() {
    for (ty, expect) in [
        (
            "Shape",
            &[
                "expected type, found trait `Shape`",
                "or write `dyn Shape` for values whose types are decided at runtime",
            ][..],
        ),
        ("dyn Circle", &["expected a trait, found struct `Circle`"]),
        ("dyn i32", &["expected a trait, found `i32`"]),
        ("dyn", &["expected a trait, found `)`"]),
        (
            "dyn Shap",
            &[
                "cannot find the trait `Shap` in this scope",
                "help: there is a similar name: `Shape`",
            ],
        ),
        (
            "Box<dyn Shape>",
            &[
                "a `Box` is not needed for `dyn Shape`",
                "help: write only `dyn Shape`",
            ],
        ),
        (
            "dyn Shape + Named",
            &[
                "only `Send` can be added to a `dyn` type",
                "help: define a trait that has both as supertraits",
            ],
        ),
        (
            "&dyn Shape + Send",
            &[
                "`+ Send` cannot be written after a reference",
                "help: enclose the `dyn` type in parentheses: `&(dyn Trait + Send)`",
            ],
        ),
        (
            "dyn Iterator",
            &[
                "the associated type `Item` of `dyn Iterator` is not specified",
                "help: write it after the name, such as `dyn Iterator<Item = i32>`",
            ],
        ),
        (
            "dyn Iterator<Item = i32, Item = i32>",
            &["error[E0204]: the name `Item` is defined multiple times"],
        ),
    ] {
        check_items(&format!("fn f(x: {ty}) {{}} fn main() {{}}"), expect);
    }
    check(
        "trait Named {} fn f(x: dyn dyn Named) {} fn g(x: dyn &Named) {} fn main() {}",
        &[
            "expected a trait, found `dyn`",
            "expected a trait, found `&`",
        ],
    );
    check(
        "type S = dyn Named; trait Named {} fn f(x: Box<S>) {} fn main() {}",
        &["a `Box` is not needed for `dyn Named`"],
    );
    check(
        "fn f(x: dyn Iterator<Itm = i32>) {} fn main() {}",
        &["`Itm` is not an associated type of the trait `Iterator`"],
    );
    check(
        "mod m { trait P {} } fn f(x: dyn m::P) {} fn main() {}",
        &["error[E0205]: trait `P` is private"],
    );
    check(
        "fn main() { let dyn = 1; }",
        &["error[E0101]: expected an identifier, found `dyn`"],
    );
}

/// 値の型が分からないと呼び出せない関数があるトレイト
#[test]
fn incompatible() {
    for (name, reason) in [
        ("Clone", "its function `clone` returns `Self`"),
        ("Eq", "its function `eq` takes another value of `Self`"),
        ("Default", "its function `default` does not take `self`"),
        ("From<i32>", "its function `from` does not take `self`"),
        ("Copy", "a value whose type is not known cannot be copied"),
        ("G1", "its function `f` has generic parameters"),
        (
            "G2",
            "it requires `Clone`: its function `clone` returns `Self`",
        ),
        ("G3", "its function `new` does not take `self`"),
        ("G4", "its function `f` has a bound for `Self`"),
        ("G5", "its function `f` returns `Self`"),
    ] {
        let short = name.split('<').next().unwrap_or(name);
        check(
            &format!(
                "trait G1 {{ fn f<T>(&self, x: T); }} trait G2: Clone {{}} trait G3 {{ fn new() -> i32; }} \
                 trait G4 {{ fn f(&self) where Self: Copy; }} trait G5 {{ fn f(&self) -> Option<Self>; }}\n\
                 fn f(x: &dyn {name}) {{}} fn main() {{}}"
            ),
            &[
                &format!("the trait `{short}` cannot be used with `dyn`, because {reason}"),
                "help: use a generic parameter with a bound instead, such as `fn f<T: ",
                "test.ad:2:",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "use std::ops::Add; fn f(x: dyn Add) {} fn main() {}",
        &["the generic parameter `Rhs` of `dyn Add` must be written"],
    );
    check(
        "trait C<T> { fn f(&self, x: T); } fn f(x: dyn C) {} fn main() {}",
        &["missing generics for `C`"],
    );
}

#[test]
fn conversion() {
    for (main, expect) in [
        (
            "own(Other {});",
            &[
                "the trait `Shape` is not implemented for `Other`",
                "help: implement the trait: `impl Shape for Other { .. }`",
            ][..],
        ),
        (
            "read(&1);",
            &[
                "the trait `Shape` is not implemented for `{integer}`",
                "help: it is required to convert the value into `dyn Shape`",
            ],
        ),
        (
            "let x: dyn Shape = if true { circle() } else { Other {} };",
            &["the trait `Shape` is not implemented for `Other`"],
        ),
        (
            "own(Box::new(circle()));",
            &["help: `dyn Shape` does not need a `Box`. Use the value itself"],
        ),
        (
            "own(&circle());",
            &[
                "error[E0301]: expected `dyn Shape`, found `&Circle`",
                "help: `dyn Shape` owns the value, so pass the value itself instead of the reference",
            ],
        ),
        (
            "read(circle());",
            &[
                "error[E0301]: expected `&dyn Shape`, found `Circle`",
                "help: add `&` to pass a reference to the value",
            ],
        ),
        (
            "let mut c = circle(); let x: &mut dyn Shape = &mut c;",
            &[
                "error[E0301]: expected `&mut dyn Shape`, found `&mut Circle`",
                "help: the value must be converted before it is borrowed. Store it in a variable first: `let mut x: dyn Shape = ..;`",
            ],
        ),
        (
            "let v = Vec::from([circle()]); let x: Vec<dyn Shape> = v;",
            &[
                "error[E0301]: expected `Vec<dyn Shape>`, found `Vec<Circle>`",
                "help: only the value itself is converted automatically. Convert each value when it is stored: `x as dyn Shape`",
            ],
        ),
        (
            "let x: (i32, dyn Shape) = (1, circle());",
            &["error[E0301]: expected `(i32, dyn Shape)`, found `(i32, Circle)`"],
        ),
        (
            "let x: dyn Shape = circle(); let y: Circle = x;",
            &["error[E0301]: expected `Circle`, found `dyn Shape`"],
        ),
        (
            "let x: dyn Shape = circle(); let y = x as Circle;",
            &["error[E0308]: cannot cast as `Circle`"],
        ),
        (
            "let x: dyn Shape = circle(); let y = x as dyn Named;",
            &["the trait `Named` is not implemented for `dyn Shape`"],
        ),
        (
            "let x: dyn Shape = ();",
            &["error[E0301]: expected `dyn Shape`, found `()`"],
        ),
        (
            "let x: dyn Shape = || 1.0;",
            &["the trait `Shape` is not implemented for `fn() -> {float}`"],
        ),
    ] {
        check_main(main, expect);
    }
    check_items(
        "fn f() -> dyn Shape { circle(); } fn main() {}",
        &["error[E0301]: expected `dyn Shape`, found `()`"],
    );
    check_items(
        "fn f() -> dyn Shape { if true { circle() } } fn main() {}",
        &["`if` may be missing an `else` clause"],
    );
    check_items(
        "fn f<T>(x: T) -> dyn Named { x } fn main() {}",
        &["the trait `Named` is not implemented for `T`", "`T: Named`"],
    );
    check(
        "fn f(x: dyn Iterator<Item = string>) {} fn main() { f(1..<3); }",
        &["expected the associated type `Item` of `Range<{integer}>` to be `string`"],
    );
}

#[test]
fn values() {
    for (main, expect) in [
        (
            "let x: dyn Shape = circle(); x.name();",
            &["error[E0202]: no method named `name` found for type `dyn Shape`"][..],
        ),
        (
            "let x: dyn Shape = circle(); x.r;",
            &["error[E0202]: no field `r` on type `dyn Shape`"],
        ),
        (
            "let x: dyn Shape = circle(); let y: dyn Shape = circle(); x == y;",
            &["error[E0307]: no implementation for `dyn Shape` == `dyn Shape`"],
        ),
        (
            "let c = circle(); let x: dyn Shape = c; read(&x); read(&c);",
            &["use of moved value: `c`"],
        ),
        (
            "let x: dyn Shape = circle(); own(x); read(&x);",
            &["use of moved value: `x`"],
        ),
        (
            "let x: dyn Shape = circle(); let a = [x; 3];",
            &["cannot repeat a value of type `dyn Shape`, because it does not implement `Copy`"],
        ),
        (
            "let x: dyn Shape = circle(); x.set();",
            &[
                "error[E0603]: cannot call `set` that takes `&mut self`, as `x` is not declared as mutable",
            ],
        ),
        (
            "let x: dyn Shape = circle(); let f = || x.area(); f();",
            &[
                "cannot use `x` in a closure, because the value in `dyn Shape` may need `Drop`",
                "help: use a reference in the closure instead, such as `let r = &x;`",
            ],
        ),
    ] {
        check_main(main, expect);
    }
}

#[test]
fn implementations() {
    for (item, expect) in [
        (
            "impl Shape for dyn Shape { fn area(&self) -> f64 { 1.0 } }",
            &[
                "conflicting implementations of the trait `Shape` for `dyn Shape`",
                "help: `dyn Shape` always implements the trait",
            ][..],
        ),
        (
            "impl Named for dyn Both { fn name(&self) -> string { \"a\" } }",
            &["conflicting implementations of the trait `Named` for `dyn Both`"],
        ),
        (
            "impl dyn Shape { fn f(&self) {} }",
            &[
                "cannot write `impl` for `dyn Shape`",
                "help: write the functions in the trait instead",
            ],
        ),
    ] {
        check_items(&format!("{item} fn main() {{}}"), expect);
    }
}

/// 値の中の参照の先が、`dyn`の値を使っている間に変わる場合
#[test]
fn borrowed() {
    let expect = ["cannot assign to `c.r` because it is borrowed"];
    for (init, used) in [
        ("let x: dyn Shape = View { of: &c };", "x"),
        ("let x: &dyn Shape = &c;", "x"),
        ("let x = View { of: &c } as dyn Shape;", "x"),
        ("let mut x: dyn Shape = circle(); x = View { of: &c };", "x"),
        ("let x: [dyn Shape; 1] = [View { of: &c }];", "x[0]"),
        (
            "let mut x: Vec<dyn Shape> = Vec::new(); x.push(View { of: &c });",
            "x[0]",
        ),
        (
            "let x: dyn Shape = if true { View { of: &c } } else { circle() };",
            "x",
        ),
        ("let x = wrap(&c);", "x"),
        ("let x = wrap(View { of: &c });", "x"),
        ("let x = again(&View { of: &c });", "x"),
        ("let mut x: dyn Shape = circle(); put(&mut x, &c);", "x"),
        (
            "let y: Option<dyn Shape> = Some(View { of: &c }); let x = y.unwrap();",
            "x",
        ),
    ] {
        check_items(
            &format!(
                "fn wrap<T>(x: T) -> dyn Shape {{ Hold {{ x }} }} fn put<T>(to: &mut dyn Shape, x: T) {{ *to = Hold {{ x }}; }} \
                 fn again(v: &View) -> dyn Shape {{ View {{ of: v.of }} }} \
                 fn main() {{ let mut c = circle(); {init} c.r = 2.0; {used}.area(); }}"
            ),
            &expect,
        );
    }
    check_main(
        "let mut x: dyn Shape = circle(); let r = &x; x.set(); r.area();",
        &["cannot borrow `x` as mutable because it is already borrowed"],
    );
    check(
        "struct S { x: i32 } fn f(v: &Vec<S>) -> dyn Iterator<Item = &S> { v.iter() } \
         fn main() { let mut v = Vec::from([S { x: 1 }]); let all = f(&v); v.push(S { x: 2 }); for s in all { s.x; } }",
        &["cannot borrow `v` as mutable because it is already borrowed"],
    );
}

/// 呼び出す側では、`dyn`の値が引数の参照を持つことが分からないので、関数の外では使えない
#[test]
fn returned() {
    let expect = [
        "a `dyn` value that contains a reference cannot be used after the function",
        "help: store a copy of the value instead of the reference",
    ];
    for function in [
        "fn f(c: &Circle) -> dyn Shape { View { of: c } }",
        "fn f(c: &Circle) -> dyn Shape { let x: dyn Shape = View { of: c }; return x; }",
        "fn f(c: &Circle) -> dyn Shape { if c.r > 0.0 { View { of: c } } else { circle() } }",
        "fn f(c: &Circle) -> Option<dyn Shape> { Some(View { of: c }) }",
        "fn f(c: &Circle, all: &mut Vec<dyn Shape>) { all.push(View { of: c }); }",
        "fn f(c: &Circle, to: &mut dyn Shape) { *to = View { of: c }; }",
        "fn f<T>(x: &T) -> dyn Shape { Hold { x } }",
        "struct S { x: dyn Shape } fn f(c: &Circle) -> S { S { x: View { of: c } } }",
        "fn f(v: &Vec<i32>) -> dyn Iterator<Item = i32> { v.iter() }",
        "trait Make { fn make(&self) -> dyn Shape; } impl Make for Circle { fn make(&self) -> dyn Shape { View { of: self } } }",
    ] {
        check_items(&format!("{function} fn main() {{}}"), &expect);
    }
    check_items(
        "fn f() -> dyn Shape { let c = circle(); View { of: &c } } fn main() {}",
        &["cannot return a value that refers to the local variable `c`"],
    );
}

#[test]
fn threads() {
    let help = "help: write the type as `dyn Shape + Send`";
    for (main, expect) in [
        (
            "let x: dyn Shape = circle(); std::thread::spawn_with(x, |x| x.area()).join().unwrap();",
            &["the trait `Send` is not implemented for `dyn Shape`", help][..],
        ),
        (
            "let x: dyn Shape = circle(); let y: dyn Shape + Send = x;",
            &[
                "`dyn Shape` cannot be converted into `dyn Shape + Send`, because it does not implement `Send`",
                help,
            ],
        ),
        (
            "let c = circle(); let x: dyn Shape + Send = View { of: &c };",
            &[
                "`View` cannot be converted into `dyn Shape + Send`, because it does not implement `Send`",
            ],
        ),
        (
            "let x: dyn Shape = circle(); let m = std::sync::Mutex::new(x);",
            &[
                "`Mutex<dyn Shape>` cannot contain a `dyn` value without `+ Send`",
                help,
            ],
        ),
    ] {
        check_main(main, expect);
    }
    check_items(
        "struct S { x: dyn Shape } impl Send for S {} fn main() {}",
        &[
            "cannot implement `Send` for `S`, because it contains `dyn Shape`",
            help,
        ],
    );
}
