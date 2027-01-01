use super::check;

#[test]
fn reference() {
    let check_main = |stmts: &str, expect: &[&str]| {
        let input = "struct A { x: i32 } impl A { fn f(&self) {} } struct B { v: Vec<i32> } fn take(b: B) {} fn void() {}";
        check(&format!("{input} fn main() {{ {stmts} }}"), expect);
    };
    check_main(
        "let mut a = 1; let p = &mut a; *p = \"a\";",
        &["error[E0301]"],
    );
    check_main("let mut a: i64 = 1; let p: &i32 = &a;", &["error[E0301]"]);
    check_main("let a = 1; *a = 2;", &["error[E0307]"]);
    check_main(
        "let a = 1; let p = &a; p.x;",
        &["no field `x` on type `{integer}`"],
    );
    check_main("let a = A { x: 1 }; let p = &a; p.y;", &["error[E0202]"]);
    check_main("let a = A { x: 1 }; let p = &a; p.g();", &["error[E0202]"]);
    check_main("let p: &i32 = &void();", &["error[E0301]"]);
    // 参照先の値は移動できない
    check_main(
        "let b = B { v: Vec::new() }; let p = &b; let c = *p;",
        &["cannot move a value of type `B` out of a reference"],
    );
    check_main(
        "let b = B { v: Vec::new() }; let p = &b; take(*p);",
        &["cannot move a value of type `B` out of a reference"],
    );
    check_main(
        "let b = B { v: Vec::new() }; let p = &b; let v = p.v;",
        &["cannot move a value of type `Vec<", "out of a reference"],
    );
    // `&mut T`を、変数や引数以外に入れることはできない
    check_main(
        "let mut a = 1; let b = Box::new(&mut a);",
        &["cannot store a `&mut` reference in `Box`"],
    );
    check_main(
        "let mut a = 1; let mut v = Vec::new(); v.push(&mut a);",
        &["cannot store a `&mut` reference in `Vec`"],
    );
    let nested = "cannot use a `&mut` reference as a generic argument of `Vec`";
    for ty in [
        "Vec<Vec<&mut i32>>",
        "Option<Vec<&mut i32>>",
        "Vec<fn(Vec<&mut i32>)>",
    ] {
        check_main(&format!("let _a: {ty} = panic!();"), &[nested]);
    }
    check_main(
        "let _a: Box<Box<&mut i32>> = panic!();",
        &["cannot use a `&mut` reference as a generic argument of `Box`"],
    );
    check("fn f(x: Vec<&mut i32>) {} fn main() {}", &[nested]);
    check(
        "struct A { x: &mut i32 } fn main() {}",
        &[
            "cannot store a `&mut` reference in the field `x`",
            "help: a `&mut` reference can only be used as a variable, a parameter or a result",
            "test.ad:1:15\n",
        ],
    );
    check_main(
        "let mut a = 1; let p = &mut a; let c = || { println!(*p); };",
        &["cannot capture the `&mut` reference `p` in a closure"],
    );
}

/// 関数が終わるとなくなる値の参照は返せない
#[test]
fn returned_reference() {
    let check_fn = |func: &str, target: &str| {
        let input = "struct A { x: i32 } impl A { fn me(&self) -> &A { self } } fn id(p: &i32) -> &i32 { p }";
        check(
            &format!("{input} {func} fn main() {{}}"),
            &[&format!("cannot return a reference to {target}")],
        );
    };
    check_fn("fn f() -> &i32 { let x = 1; &x }", "the local variable `x`");
    check_fn(
        "fn f(x: i32) -> &i32 { return &x; }",
        "the local variable `x`",
    );
    check_fn("fn f(a: A) -> &i32 { &a.x }", "the local variable `a`");
    check_fn("fn f(a: A) -> &A { a.me() }", "the local variable `a`");
    check_fn(
        "fn f() -> &i32 { let x = 1; let p = &x; let q = id(p); q }",
        "the local variable `x`",
    );
    check_fn(
        "fn f(p: &i32, c: bool) -> &i32 { let x = 1; if c { p } else { &x } }",
        "the local variable `x`",
    );
    check_fn(
        "fn f(p: &i32, c: bool) -> &i32 { let x = 1; let mut q = p; while c { q = &x; } q }",
        "the local variable `x`",
    );
    check_fn("fn f() -> &i32 { &id(&1).abs() }", "a temporary value");
    check_fn("fn f() -> &A { A { x: 1 }.me() }", "a temporary value");
}

/// `self`は`&A`型なので、`A`型の値としては使えない
#[test]
fn self_value() {
    let check_method = |body: &str, expect: &[&str]| {
        check(
            &format!(
                "struct A {{ x: i32 }} fn take(a: A) {{}} impl A {{ fn f(&self) {body} }} fn main() {{}}"
            ),
            expect,
        );
    };
    check_method("{ take(self); }", &["error[E0301]"]);
    check_method("{ let a: A = self; }", &["error[E0301]"]);
    check_method("-> A { self }", &["error[E0301]"]);
    check(
        "struct A { v: Vec<i32> } impl A { fn f(&self) -> Vec<i32> { self.v } } fn main() {}",
        &[
            "cannot move a value of type `Vec<",
            "out of a reference",
            "test.ad:1:66\n",
        ],
    );
    check_method("{ *self = A { x: 1 }; }", &["error[E0603]", "`self`"]);
}

/// `&`のない`self`を受け取るメソッドは、値を移動する
#[test]
fn moved_self() {
    let check_main = |body: &str, expect: &[&str]| {
        let header = "struct A { v: Vec<i32> } impl A { fn take(self) {} fn read(&self) {} } fn new() -> A { A { v: Vec::new() } }";
        check(
            &format!("{header}\nfn main() {{ let a = new(); {body} }}"),
            expect,
        );
    };
    check_main(
        "a.take(); a.read();",
        &["use of moved value: `a`", "test.ad:2:38\n"],
    );
    check_main(
        "a.take(); a.take();",
        &["use of moved value: `a`", "test.ad:2:38\n"],
    );
    check_main("A::take(a); a.read();", &["use of moved value: `a`"]);
    check_main(
        "let r = &a; r.take();",
        &[
            "cannot move a value of type `A` out of a reference",
            "test.ad:2:40\n",
        ],
    );
    check_main(
        "let mut v = Vec::new(); v.push(a); v[0].take();",
        &["cannot move a value of type `A` out of `Vec`"],
    );
    check_main(
        "let f = || a.take();",
        &["cannot move `a` out of a closure", "help:"],
    );
    check_main("while true { a.take(); }", &["use of moved value: `a`"]);
    check_main("A::take(&a);", &["error[E0301]", "test.ad:2:36\n"]);
    check(
        "struct A { x: i32 } impl A { fn f(self) { self.x = 1; } } fn main() {}",
        &["error[E0603]", "assign to field `x`", "`self`"],
    );
    check(
        "struct A { x: i32 } impl A { fn f(self) -> &i32 { &self.x } } fn main() {}",
        &["cannot return a reference to the local variable `self`"],
    );
    check(
        "struct A { v: Vec<i32> } impl A { fn f(self) -> Vec<i32> { let v = self.v; self.v } } fn main() {}",
        &["use of moved value: `self.v`"],
    );
    check(
        "trait A { fn f(self); fn g(self) { self.f(); self.f(); } } fn main() {}",
        &["use of moved value: `self`", "help:", "`Self: Copy`"],
    );
    check(
        "trait A { fn f(self); } fn g<T: A>(x: &T) { x.f(); } fn main() {}",
        &["cannot move a value of type `T` out of a reference"],
    );
}

#[test]
fn return_value() {
    // 入れる場所の型と違う
    check(
        "fn main() { let f: fn(i32) -> string = |x| x + 1; }",
        &["error[E0301]", "test.ad:1:44\n"],
    );
    check(
        "fn main() { let f: fn(i32) -> string = |x: i32| { x; x + 1 }; }",
        &["error[E0301]", "test.ad:1:54\n"],
    );
    check(
        "fn main() { let f = |x: i32| -> string { x }; }",
        &["error[E0301]", "test.ad:1:42\n"],
    );
    check(
        "fn run(f: fn() -> i32) {} fn main() { run(|| {}); }",
        &["error[E0301]", "test.ad:1:46\n"],
    );
    check(
        "fn main() { let f: fn() -> ! = || {}; }",
        &["error[E0301]", "test.ad:1:35\n"],
    );
    // `return`の型と違う
    check(
        "fn main() { let f = |x: i32| { if x > 0 { return \"a\"; } 1 }; }",
        &["error[E0301]", "test.ad:1:57\n"],
    );
    check(
        "fn main() { let f = || -> i32 { return \"a\"; }; }",
        &["error[E0301]", "test.ad:1:33\n"],
    );
    // 値を捨てるには、`;`を付ける
    let help = "help: add `;` to discard the value: `|x| { f(x); }`";
    check(
        "fn run(f: fn()) {} fn main() { run(|| 1); }",
        &["error[E0301]", "test.ad:1:39\n", help],
    );
    check(
        "fn main() { let f = || 1; let g: fn() = f; }",
        &["error[E0301]", "test.ad:1:24\n", help],
    );
    // 参照する値は、クロージャが終わるとなくなる
    check(
        "fn main() { let f = |x: i32| &x; }",
        &[
            "cannot return a reference to the local variable `x`",
            "test.ad:1:30\n",
        ],
    );
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); let f = || v; }",
        &["cannot move `v` out of a closure"],
    );
    check(
        "fn main() { let f = |x: i32| -> i32 x + 1; }",
        &[
            "error[E0101]",
            "test.ad:1:37\n",
            "help: a closure with a return type needs a block: `|x| -> i32 { x + 1 }`",
        ],
    );
}

/// `fn(i32) -> i32`のような型
#[test]
fn function_type() {
    let run = "fn run(f: fn(i32) -> i32) {}";
    check(
        &format!("{run} fn main() {{ run(|| 1); }}"),
        &[
            "a closure for `fn(i32) -> i32` must take `(i32)`",
            "test.ad:1:46\n",
        ],
    );
    check(
        &format!("{run} fn main() {{ run(|x: string| 1); }}"),
        &["a closure for `fn(i32) -> i32` must take `(i32)`"],
    );
    check(
        "fn main() { let f = if true { |x: i32| x } else { |x: i32| \"a\" }; }",
        &["error[E0301]", "test.ad:1:49\n"],
    );
    check(
        "struct A { f: fn(i32) -> i32 } fn main() { let a: A = A { f: |x| \"a\" }; }",
        &["error[E0301]", "test.ad:1:66\n"],
    );
    check(
        "fn f(g: fn(_) -> i32) {} fn main() {}",
        &["the placeholder `_` is not allowed", "test.ad:1:12\n"],
    );
    check(
        "fn f(g: fn(i32 i32)) {} fn main() {}",
        &["error[E0101]", "test.ad:1:16\n"],
    );
    check(
        "fn f(g: fn(&mut &mut i32)) {} fn main() {}",
        &[
            "function values with `&mut &mut` are not supported yet",
            "test.ad:1:12\n",
        ],
    );
    check(
        "fn main() { let f = |p: &mut &mut i32| **p; }",
        &[
            "function values with `&mut &mut` are not supported yet",
            "test.ad:1:21\n",
        ],
    );
    let params = vec!["i32"; 17].join(", ");
    let message = "a function value can take at most 16 parameters, but this takes 17";
    check(
        &format!("fn f(g: fn({params})) {{}} fn main() {{}}"),
        &[message, "test.ad:1:9\n"],
    );
    let params = (0..17)
        .map(|i| format!("a{i}: i32"))
        .collect::<Vec<_>>()
        .join(", ");
    check(
        &format!("fn main() {{ let f = |{params}| 1; }}"),
        &[message, "test.ad:1:21\n"],
    );
}

/// 関数を、呼び出さずに値として使う
#[test]
fn function_value() {
    // `impl`にはないメソッド
    for (expr, name, column) in [
        ("Vec::len(&v)", "len", 53),
        ("Vec::pop(&mut v)", "pop", 53),
        ("Some(v).map(Vec::iter)", "iter", 65),
        ("Vec::get(&v, 0)", "get", 53),
    ] {
        check(
            &format!("fn main() {{ let mut v = Vec::<i32>::new(); let _x = {expr}; }}"),
            &[
                &format!("cannot use `Vec::{name}` as a function"),
                &format!("call it as a method, such as `v.{name}(..)`"),
                &format!("test.ad:1:{column}\n"),
            ],
        );
    }
    let input = "struct A { x: i32 } impl A { fn m(&self) {} } fn f(x: string) -> i32 { 1 } fn die() -> ! { loop {} } fn run(g: fn(i32) -> i32) {}\n";
    let check_main =
        |stmts: &str, expect: &[&str]| check(&format!("{input}fn main() {{ {stmts} }}"), expect);
    check_main(
        "run(f);",
        &[
            "a function for `fn(i32) -> i32` must take `(i32)`",
            "test.ad:2:17\n",
        ],
    );
    check_main(
        "let g: fn(string) -> string = f;",
        &["error[E0301]", "test.ad:2:43\n"],
    );
    check_main(
        "let g: fn() -> i32 = die;",
        &["error[E0301]", "test.ad:2:34\n"],
    );
    check_main(
        "let g: i32 = f;",
        &[
            "error[E0301]: expected `i32`, found `fn(string) -> i32`",
            "test.ad:2:17\n",
        ],
    );
    check_main(
        "let g = A::m;",
        &[
            "cannot use the method `m` as a value",
            "help: call it in a closure, such as `|x| A::m(x)`",
            "test.ad:2:21\n",
        ],
    );
    check_main(
        "let g = System::Math::Max;",
        &["cannot use the overloaded function `Max` as a value"],
    );
    check_main(
        "let g = System::Random;",
        &[
            "cannot use the constructor `Random` as a value",
            "`|x| System::Random(x)`",
        ],
    );
    check_main(
        "let g = Vec::new;",
        &["cannot use the generic function `new` as a value"],
    );
    check_main("let g = A;", &["error[E0201]"]);
    check(
        "mod a { fn f() {} } fn main() { let g = a::f; }",
        &["error[E0205]", "test.ad:1:41\n"],
    );
}

/// `f(..)`の形の呼び出し
#[test]
fn call() {
    check(
        "fn main() { let x = 1; x(2); }",
        &["expected a function, found `{integer}`", "test.ad:1:24\n"],
    );
    check(
        "struct A { x: i32 } fn main() { let a = A { x: 1 }; a(); }",
        &["expected a function, found `A`"],
    );
    check(
        "fn main() { let f = || {}; f(1); }",
        &["error[E0303]", "test.ad:1:28\n"],
    );
    check(
        "fn main() { let f: System::Action; f(); }",
        &["error[E0604]", "test.ad:1:36\n"],
    );
    check(
        "fn main() { let f = || {}; let x: i32 = f(); }",
        &["error[E0301]"],
    );
    let help = "help: to call the function in the field `f`, write `(value.f)(..)`";
    check(
        "struct A { f: System::Action } fn main() { let a = A { f: || {} }; a.f(); }",
        &["error[E0202]", help],
    );
    // 仮引数の型は、最初に呼び出した時に決まる
    check(
        "fn main() { let f = |x| x; f(1); f(\"a\"); }",
        &["error[E0301]", "test.ad:1:36\n"],
    );
    check(
        "fn main() { let f = |v: Vec<i32>| {}; let v = Vec::new(); f(v); f(v); }",
        &["use of moved value: `v`", "test.ad:1:67\n"],
    );
    check(
        "fn main() { let f = |x: i32| x; f == f; }",
        &["error[E0307]"],
    );
}

/// クロージャが参照する変数の移動
#[test]
fn moved_variable() {
    let check_main = |stmts: &str, expect: &[&str]| {
        let input = "struct A { v: Vec<i32>, x: i32 } fn take(a: A) {} fn run(f: System::Action) {} fn t() -> bool { true }";
        check(
            &format!("{input}\nfn main() {{ let a = A {{ v: Vec::new(), x: 1 }}; {stmts} }}"),
            expect,
        );
    };
    // 移動した後で、クロージャを作る場合
    check_main(
        "take(a); let f = || { println!(a.x); }; f.Invoke();",
        &[
            "use of moved value: `a`",
            "test.ad:2:79\n",
            "due to 1 previous",
        ],
    );
    check_main(
        "take(a); run(|| { run(|| println!(a.x)); });",
        &["use of moved value: `a`", "due to 1 previous"],
    );
    check_main(
        "let v = a.v; let f = || { println!(a.v.len()); };",
        &["use of moved value: `a.v`", "test.ad:2:83\n"],
    );
    // クロージャを作った後で、移動する場合
    let expect = [
        "use of moved value: `a`",
        "help: `a` is used by the closure in `f`",
    ];
    check_main(
        "let f = || { println!(a.x); }; take(a); f.Invoke();",
        &expect,
    );
    check_main(
        "let f = || { println!(a.x); }; if t() { take(a); } f.Invoke();",
        &expect,
    );
    check_main(
        "let f = || { run(|| println!(a.x)); }; take(a); f.Invoke();",
        &expect,
    );
    check_main(
        "let g = || { println!(a.x); }; let f = || { g.Invoke(); }; take(a); f.Invoke();",
        &expect,
    );
    check_main(
        "let mut f: System::Action = || {}; f = || { f.Invoke(); println!(a.x); }; take(a); f.Invoke();",
        &expect,
    );
    // クロージャが、変数に直接入っていない場合
    let expect = |name: &str| format!("help: `a` is used by the closure in `{name}`");
    check_main(
        "let mut fs: Vec<fn()> = Vec::new(); fs.push(|| println!(a.x)); take(a); fs[0]();",
        &["use of moved value: `a`", &expect("fs[..]")],
    );
    check_main(
        "let s = (|| println!(a.x), 1); take(a); (s.0)();",
        &["use of moved value: `a`", &expect("s.0")],
    );
    check_main(
        "let it = (0..<2).map(|i| i + a.x); take(a); println!(it.sum());",
        &["use of moved value: `a`", &expect("it")],
    );
    check(
        "fn take(v: Vec<i32>) {} fn f() -> fn() -> i32 {\nlet v = Vec::<i32>::new(); let g = || v.len(); take(v); g } fn main() {}",
        &[
            "use of moved value: `v`",
            "help: `v` is used by the closure created at line 2",
            "test.ad:2:57\n",
        ],
    );
    // クロージャの中で代入する場合も、元の値の後始末をするので、値が必要
    check(
        "use System::IO::MemoryStream; fn main() {\nlet mut a = MemoryStream(); let b = a; let f = || { a = MemoryStream(); }; f(); b.Flush(); }",
        &[
            "use of moved value: `a`",
            "test.ad:2:53\n",
            "due to 1 previous",
        ],
    );
    check(
        "use System::IO::MemoryStream; fn main() {\nlet mut a = MemoryStream(); let f = || { a = MemoryStream(); }; let b = a; f(); b.Flush(); }",
        &[
            "use of moved value: `a`",
            "help: `a` is used by the closure in `f`",
            "due to 1 previous",
        ],
    );
    // クロージャの中で移動すると、2回目に呼び出した時には値がない
    let expect = [
        "cannot move `a` out of a closure",
        "help: the closure may be called more than once",
    ];
    check_main("let f = || { take(a); };", &expect);
    check_main("run(|| { run(|| take(a)); });", &expect);
    check_main(
        "let f = || { let v = a.v; };",
        &["cannot move `a.v` out of a closure"],
    );
    check_main(
        "let f = || { let b = A { v: Vec::new(), x: 2 }; take(b); take(b); };",
        &["use of moved value: `b`"],
    );
}

/// `&mut T`は、クロージャのクラスのフィールドに入れられない
#[test]
fn captured_reference() {
    let check_method = |body: &str, expect: &[&str]| {
        check(
            &format!(
                "struct A {{ x: i32 }} impl A {{ fn f(&mut self, p: &mut i32) {{ {body} }} }} fn main() {{}}"
            ),
            expect,
        );
    };
    let expect = [
        "cannot capture the `&mut` reference `self` in a closure",
        "help: copy the field into a variable",
        "test.ad:1:83\n",
    ];
    check_method("let f = || { println!(self.x); };", &expect);
    check_method(
        "let f = || { let g = || { println!(self.x); }; };",
        &["cannot capture the `&mut` reference `self`"],
    );
    check_method(
        "let f = || { println!(*p); };",
        &["cannot capture the `&mut` reference `p`"],
    );
}

#[test]
fn captured_variable() {
    check(
        "fn main() {\n    let a: i32 = 1;\n    let f = || { a = 2; };\n}\n",
        &["error[E0603]", "test.ad:3:18\n"],
    );
    check(
        "fn main() {\n    let a: i32;\n    let f = || { println!(a); };\n    println!(a);\n}\n",
        &[
            "error[E0604]",
            "test.ad:3:27\n",
            "help: assign a value to `a` before creating the closure",
        ],
    );
    // 後から値を入れても、クロージャを作る時には入っていない
    let check_main = |stmts: &str, column: usize| {
        check(
            &format!("fn main() {{ {stmts} }}"),
            &["error[E0604]", &format!("test.ad:1:{}\n", column + 12)],
        );
    };
    check_main("let a: i32; let f = || { println!(a); }; a = 1;", 35);
    check_main(
        "let mut a: i32; if 1 == 1 { a = 1; } let f = || { println!(a); };",
        60,
    );
    check_main(
        "let mut a: i32; while 1 == 1 { let f = || { println!(a); }; a = 1; }",
        54,
    );
    check_main("let mut a: i32; let f = || { a = 1; }; a = 2;", 30);
    check_main(
        "let a = 1; let g = || { println!(a); }; let a: i32; let f = || { println!(a); }; a = 2;",
        75,
    );
    check_main("let f = || { let a: i32; println!(a); };", 35);
    check(
        "struct A { x: i32 } fn t(f: System::Action) {} fn main() { let a: A; t(|| { println!(a.x); }); a = A { x: 1 }; }",
        &["error[E0604]", "test.ad:1:86\n"],
    );
    check(
        "fn main() { { let a: i32 = 1; let f = || { println!(a); }; } println!(a); }",
        &["error[E0201]"],
    );
}

#[test]
fn wrong_place() {
    // 宣言した場所ではなく、使った場所を報告する
    check(
        "fn f(n: i32) {}\nfn main() {\nlet x = || 1;\nf(x);\n}",
        &[
            "error[E0301]: expected `i32`, found `fn() -> {integer}`",
            "test.ad:4:3\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { let x = || 1;\nassert_eq!(x + 1, 2);\nassert_eq!(x(), 1); }",
        &["error[E0307]", "test.ad:2:12\n", "due to 1 previous error"],
    );
    // 間違えたクロージャを、別のクロージャの中で使う
    for body in [
        "x + 1",
        "f(x)",
        "if x { 1 } else { 2 }",
        "v[x]",
        "{ n = x; }",
    ] {
        check(
            &format!(
                "fn f(n: i32) {{}} fn main() {{ let mut n = 0; let v = [1]; let x = || 1; let y = || {body}; }}"
            ),
            &["error"],
        );
    }
    check(
        "fn main() { let x = |z| 1; let y = || x + 1; }",
        &["found a closure", "test.ad:1:21\n"],
    );
}

#[test]
fn recursive_result() {
    // 結果の型が、`x`の型に含まれる
    check(
        "fn main() { let f = |x| { x?; Ok(1) }; f(Err(f(panic!(\"a\")))); }",
        &["type annotations needed for the error of this value"],
    );
    check(
        "fn main() { let f = |x| { x?; None }; f(Some(f(None))); }",
        &["error"],
    );
}

#[test]
fn generic_function() {
    check(
        "fn main() { let v = Vec::new; }",
        &["help: call it in a closure, such as `|| Vec::new()`"],
    );
    check(
        "fn main() { let b = Box::new; }",
        &["help: call it in a closure, such as `|x| Box::new(x)`"],
    );
}

/// 結果の型を書いた場合は、ブロックの後ろで終わる
#[test]
fn after_block() {
    for (rest, message) in [
        ("+ 2", "expected `;`, found `+`"),
        ("(1)", "expected `;`, found `(`"),
        (".abs()", "expected `;`, found `.`"),
        ("== 1", "expected `;`, found `==`"),
    ] {
        check(
            &format!("fn main() {{ let f = |x: i32| -> i32 {{ x }} {rest}; }}"),
            &["error[E0101]", message, "test.ad:1:43\n"],
        );
    }
}
