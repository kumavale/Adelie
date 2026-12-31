use super::check;

#[test]
fn argument_count() {
    check(
        "fn main() {\n    let a: Box<i32> = Box::new();\n}\n",
        &["error[E0303]", "test.ad:2:23\n"],
    );
    check(
        "fn main() {\n    let mut v: Vec<i32> = Vec::new();\n    v.push();\n}\n",
        &["error[E0303]", "test.ad:3:7\n"],
    );
    check(
        "fn main() { let a: i32 = 1; a.to_string(2); }",
        &["error[E0303]"],
    );
}

#[test]
fn path() {
    check(
        "fn f() {} struct A {} fn main() { A::f(); }",
        &["error[E0202]", "`f`", "`A`"],
    );
    check(
        "mod a { struct A {} impl A { fn f() {} } } fn main() { A::f(); }",
        &["failed to resolve", "`A`"],
    );
}

#[test]
fn value_of_closure() {
    check(
        "fn main() { let f = || 1; let x: string = f(); }",
        &["error[E0301]", "test.ad:1:31\n"],
    );
}

#[test]
fn method_of_self() {
    check(
        "struct A {} impl A { fn a(&self) { self.b(); } } fn main() {}",
        &["error[E0202]", "`b`", "`A`", "test.ad:1:41\n"],
    );
    check(
        "struct A {} impl A { fn a(&self) { self.b(); } fn b() {} } fn main() {}",
        &["error[E0202]"],
    );
    check(
        "struct A {} impl A { fn a(&self) { self.b(1); } fn b(&self) {} } fn main() {}",
        &["error[E0303]"],
    );
    check(
        "struct A {} impl A { fn a(&self) { self.b(1); } fn b(&self, s: string) {} } fn main() {}",
        &["error[E0301]", "test.ad:1:43\n"],
    );
}

#[test]
fn assign_in_branch() {
    // `c`によっては、代入されない
    let check_uninitialized = |stmts: &str| {
        check(
            &format!("fn f(c: bool) {{ let x: i32; {stmts} println!(\nx); }} fn main() {{}}"),
            &["error[E0604]", "test.ad:2:1\n"],
        );
    };
    check_uninitialized("if c { x = 1; }");
    check_uninitialized("if c { } else { x = 1; }");
    check_uninitialized("if c { if c { x = 1; } } else { x = 2; }");
    check_uninitialized("while c { x = 1; break; }");
    check_uninitialized("loop { if c { break; } x = 1; break; }");
    check_uninitialized("c && { x = 1; true };");
    // 2回代入されることがある
    let check_twice = |stmts: &str| {
        check(
            &format!("fn f(c: bool) {{ let x: i32; {stmts} }} fn main() {{}}"),
            &["error[E0603]", "test.ad:2:1\n"],
        );
    };
    check_twice("if c { x = 1; }\nx = 2;");
    check_twice("if c { x = 1; } else { x = 2; }\nx = 3;");
    check_twice("if c { x = 1;\nx = 2; } else { x = 3; }");
    // ループの2周目
    check_twice("while c {\nx = 1; }");
    check_twice("loop { if c { break; }\nx = 1; }");
    check_twice("while c { while c {\nx = 1; } }");
}

#[test]
fn move_in_branch() {
    let check_moved = |stmts: &str| {
        let input = "struct A { x: i32 } fn take(a: A) -> bool { true }";
        check(
            &format!("{input} fn f(c: bool, mut a: A) {{ {stmts}\na.x; }} fn main() {{}}"),
            &["use of moved value: `a`", "test.ad:2:1\n"],
        );
    };
    check_moved("if c { take(a); }");
    check_moved("if c { } else { take(a); }");
    check_moved("take(a); if c { a = A { x: 1 }; }");
    check_moved("c || take(a);");
    check_moved("loop { if c { take(a); break; } }");
    // ブロックの値にする時に移動する
    check_moved("let _ = {a};");
    check_moved("{a}.x;");
    // ループの2周目
    let check_moved_in_loop = |stmts: &str| {
        let input = "struct A { x: i32 } fn take(a: A) -> bool { true }";
        check(
            &format!("{input} fn f(c: bool, a: A) {{ {stmts} }} fn main() {{}}"),
            &["use of moved value: `a`", "test.ad:2:1\n"],
        );
    };
    check_moved_in_loop("while c { take(\na); }");
    check_moved_in_loop("loop { if c { break; } take(\na); }");
    check_moved_in_loop("loop { println!(\na.x); take(a); }");
    check_moved_in_loop("while take(\na) {}");
}

#[test]
fn unit() {
    let check_main = |stmts: &str, expects: &[&str]| {
        check(
            &format!(
                "fn f() {{}} fn one() -> i32 {{ 1 }} fn take(a: ()) {{}} fn main() {{\n{stmts} }}"
            ),
            expects,
        );
    };
    check_main("let x: () = 1;", &["error[E0301]", "test.ad:2:5\n"]);
    // `(T, U)`は、2つの値を持つタプル
    check_main("let x: (i32, i32) = 1;", &["error[E0301]", "test.ad:2:5\n"]);
    check_main("let x: i32 = ();", &["error[E0301]", "test.ad:2:5\n"]);
    check_main(
        "let x: Option<()> = Some(1);",
        &["error[E0301]", "test.ad:2:5\n"],
    );
    check_main("take(1);", &["error[E0301]", "test.ad:2:6\n"]);
    check_main("take();", &["error[E0303]", "test.ad:2:1\n"]);
    check_main("return 1;", &["error[E0301]", "test.ad:2:1\n"]);
    check_main(
        "let mut v = Vec::new(); v.push(1); v.push(f());",
        &["error[E0301]", "test.ad:2:43\n"],
    );
    check_main("assert_eq!(f(), 1);", &["error[E0301]"]);
    check_main("let x: (); take(x);", &["error[E0604]", "`x`"]);
    check_main("let x = (); x = f();", &["`x`", "test.ad:2:13\n"]);
    check_main(
        "f() + ();",
        &["error[E0307]: no implementation for `()` + `()`"],
    );
    check_main("!f();", &["cannot apply unary operator `!` to type `()`"]);
    check_main("-();", &["cannot apply unary operator `-` to type `()`"]);
    check_main("().x;", &["error[E0202]: no field `x` on type `()`"]);
    check_main(
        "f().g();",
        &["error[E0202]: no method named `g` found for type `()`"],
    );
    check_main("()();", &["expected a function, found `()`"]);
    check_main("()[0];", &["cannot index into a value of type `()`"]);
    check_main("() as i32;", &["error[E0308]"]);
    check_main("1 as ();", &["error[E0308]: cannot cast as `()`"]);
    // `()`は型の名前ではない
    check_main("let x: void = f();", &["error[E0201]", "`void`"]);
    check(
        "trait A { fn a() -> Self; } impl A for () { fn a() -> i32 { 1 } } fn main() {}",
        &["`a`"],
    );
    check(
        "impl Default for () { fn default() -> () {} } fn main() {}",
        &["Default"],
    );

    // 値を返さない関数の型
    check_main(
        "let g: fn(()) = f;",
        &["a function for `fn(())` must take `(())`", "test.ad:2:17\n"],
    );
    check_main(
        "let g: fn() -> i32 = f;",
        &["error[E0301]", "test.ad:2:22\n"],
    );
    let help = "help: add `;` to discard the value";
    check_main(
        "let g: fn() = one;",
        &["error[E0301]", "test.ad:2:15\n", help],
    );
    check_main(
        "let g: fn() = || 1;",
        &["error[E0301]", "test.ad:2:18\n", help],
    );
    check_main(
        "let g = |x: ()| x; g(1);",
        &["error[E0301]", "test.ad:2:22\n"],
    );

    check(
        "fn f() {} fn main() { let x: i32 = f(); }",
        &["error[E0301]"],
    );
    check(
        "fn f() {} fn main() { let x = if true { 1 } else { f() }; }",
        &["error[E0301]"],
    );
    check(
        "fn f(c: bool) -> i32 { if c { return \"a\"; } 1 } fn main() {}",
        &["error[E0301]"],
    );
    check(
        "fn f(c: bool) -> i32 { loop { if c { break; } } } fn main() {}",
        &["error[E0301]"],
    );
    check(
        "fn f() {} fn main() { let mut x = 1; x = f(); }",
        &["error[E0301]"],
    );
    check(
        "fn f() {} fn g(mut v: Vec<i32>) { v.push(f()); } fn main() {}",
        &["error[E0301]"],
    );
}

/// `fn`型の値に変換できない`System.Action`
#[test]
fn dotnet_action() {
    // 要素は変換できない
    check(
        "use System::Threading::Tasks::Parallel; fn main() { let mut v: Vec<fn()> = Vec::new(); Parallel::Invoke(v); }",
        &[
            "no overload of `Invoke` takes `(Vec<fn()>)`",
            "test.ad:1:88\n",
        ],
    );
    let library = "#[link(name=\"a.dll\")] extern { struct A {} impl A { fn f(g: fn()) {} fn h() -> fn(i32) {} } }";
    check(
        &format!("{library} fn main() {{ let f = A::f; }}"),
        &["cannot use the function with `System.Action` `f` as a value"],
    );
    check(
        &format!("{library} fn main() {{ let h = A::h; }}"),
        &["cannot use the function with `System.Action` `h` as a value"],
    );
}

/// 変数の一部の移動
#[test]
fn partially_moved_value() {
    let check_main = |stmts: &str, expect: &[&str]| {
        let input = "struct A { x: i32, v: Vec<i32> } struct B { a: A } fn take(v: Vec<i32>) {} fn new() -> A { A { x: 1, v: Vec::new() } }";
        check(&format!("{input} fn main() {{ {stmts} }}"), expect);
    };
    check_main(
        "let a = new(); let v = a.v; let w = a.v;",
        &["use of moved value: `a.v`"],
    );
    check_main(
        "let a = new(); let v = a.v; let b = a;",
        &["use of moved value: `a.v`"],
    );
    check_main(
        "let a = new(); let b = a; let v = a.v;",
        &["use of moved value: `a`"],
    );
    check_main(
        "let b = B { a: new() }; let v = b.a.v; let a = b.a;",
        &["use of moved value: `b.a.v`"],
    );
    check_main(
        "let mut a = new(); if true { take(a.v); } a.v.push(1);",
        &["use of moved value: `a.v`"],
    );
    check_main(
        "let a = new(); while true { take(a.v); }",
        &["use of moved value: `a.v`"],
    );
    check_main(
        "let mut a = new(); let b = a; a.v = Vec::new();",
        &["use of moved value: `a`"],
    );
    check_main(
        "let b = Box::new(new()); let a = *b; let c = *b;",
        &["use of moved value: `*b`"],
    );
    check_main(
        "let mut v = Vec::new(); v.push(new()); let a = v[0];",
        &["cannot move a value of type `A` out of `Vec`"],
    );
    check_main(
        "let mut v = Vec::new(); v.push(new()); take(v[0].v);",
        &["cannot move a value of type `Vec<", "out of `Vec`"],
    );
}

#[test]
fn moved_value() {
    let check_moved = |expr: &str| {
        let input =
            "struct A { x: i32 } struct B { a: A } impl A { fn get(&self) -> i32 { self.x } }
                fn id(a: A) -> A { a } fn boxed(a: A) -> Box<A> { Box::new(a) }";
        check(
            &format!("{input}\nfn main() {{ let a = A {{ x: 1 }}; println!({expr}); a.x; }}"),
            &["use of moved value: `a`", "test.ad:3:"],
        );
    };
    check_moved("id(a).x");
    check_moved("id(a).get()");
    check_moved("id(id(a)).x");
    check_moved("(*boxed(a)).x");
    check_moved("(*Box::new(a)).get()");
    check_moved("B { a }.a.x");
    check_moved("({ a }).x");
}

/// `as`は、コピーできない値を移動する
#[test]
fn moved_by_cast() {
    let check_main = |stmts: &str, expect: &[&str]| {
        let input = "use System::Collections::Generic::IEnumerable; struct A { v: Vec<i32> } enum E { X, Y }";
        let source = format!("{input}\nfn main() {{ {stmts} }}");
        check(&source, &[expect, &["due to 1 previous error"]].concat());
    };
    check_main(
        "let a = A { v: Vec::new() }; let _b = a as System::Object; println!(a.v.len());",
        &["use of moved value: `a`", "test.ad:2:81\n"],
    );
    check_main(
        "let mut v = Vec::new(); let items = v as IEnumerable<i32>; v.push(1); for x in items { println!(x); }",
        &["use of moved value: `v`"],
    );
    check_main(
        "let mut v = Vec::new(); v.push(A { v: Vec::new() }); let _a = v[0] as System::Object;",
        &["cannot move a value of type `A` out of `Vec`"],
    );
    // クロージャを変換しても、使う変数は変わらない
    check_main(
        "let mut v = Vec::new(); v.push(1); let f = || v[0] = 9; let g = f as System::Action; let p = &v[0]; g(); println!(*p);",
        &["the closure cannot change `v` because it is borrowed"],
    );
}

#[test]
fn immutable() {
    let check_with_struct = |main: &str, expect: &[&str]| {
        let input = "struct A { x: i32 } struct B { a: A }
                impl A { fn new() -> A { A { x: 1 } } fn set(&mut self) { self.x = 5; } fn f(&self) {} }";
        check(&format!("{input}\n{main}"), expect);
    };
    // メソッド
    check_with_struct(
        "fn main() { let a = A { x: 1 }; a.set(); }",
        &[
            "error[E0603]",
            "`set`",
            "`a` is not declared as mutable",
            "test.ad:3:35\n",
        ],
    );
    check_with_struct(
        "fn main() { let b = B { a: A { x: 1 } }; b.a.set(); }",
        &["error[E0603]", "`b` is not declared as mutable"],
    );
    check_with_struct(
        "fn main() { let b = Box::new(A { x: 1 }); (*b).set(); }",
        &["error[E0603]", "`b` is not declared as mutable"],
    );
    check_with_struct(
        "fn f(a: A) { a.set(); } fn main() {}",
        &["error[E0603]", "`a` is not declared as mutable"],
    );
    check(
        "struct A {} impl A { fn a(&mut self) {} fn b(&self) { self.a(); } } fn main() {}",
        &["error[E0603]", "`self` is a `&` reference"],
    );
    // フィールド
    check_with_struct(
        "fn main() { let a = A { x: 1 }; a.x = 2; }",
        &["error[E0603]", "`x`", "`a` is not declared as mutable"],
    );
    check_with_struct(
        "fn main() { let mut b = A { x: 1 }; let a = b; a.x = 2; }",
        &["error[E0603]", "`a` is not declared as mutable"],
    );
    check(
        "struct A { x: i32 } impl A { fn a(&self) { self.x = 1; } } fn main() {}",
        &["error[E0603]", "`self` is a `&` reference"],
    );
    for statement in [
        "A::new().x = 2;",
        "A::new().x += 2;",
        "(A::new(), 1).0.x = 2;",
    ] {
        let source = format!("fn main() {{ {statement} }}");
        check_with_struct(
            &source,
            &["cannot assign to field `x` of a temporary value"],
        );
    }
    // `push`
    check(
        "fn main() { let v = Vec::new(); v.push(1); }",
        &[
            "error[E0603]",
            "`push`",
            "`v` is not declared as mutable",
            "test.ad:1:35\n",
        ],
    );
    check(
        "fn f(v: Vec<i32>) { v.push(1); } fn main() {}",
        &["error[E0603]", "`v` is not declared as mutable"],
    );
    check(
        "fn main() { let v = \"a\".chars(); let f = || { v.push('b'); }; }",
        &["error[E0603]", "`v` is not declared as mutable"],
    );
    check(
        "struct A { v: Vec<i32> } impl A { fn a(&self) { self.v.push(1); } } fn main() {}",
        &["error[E0603]", "`self` is a `&` reference"],
    );
    // `Vec`の要素
    check(
        "fn f(v: Vec<i32>) { v[0] = 1; } fn main() {}",
        &[
            "error[E0603]",
            "element of `Vec`",
            "`v` is not declared as mutable",
            "test.ad:1:21\n",
        ],
    );
    check(
        "fn f(v: Vec<i32>) { v[0] += 1; } fn main() {}",
        &["error[E0603]", "`v` is not declared as mutable"],
    );
    check(
        "struct A { v: Vec<i32> } impl A { fn a(&self) { self.v[0] = 1; } } fn main() {}",
        &["error[E0603]", "`self` is a `&` reference"],
    );
    check_with_struct(
        "struct C { v: Vec<A> } fn f(c: C) { c.v[0].x = 2; } fn main() {}",
        &["error[E0603]", "`c` is not declared as mutable"],
    );
    check_with_struct(
        "struct C { v: Vec<A> } fn f(c: C) { c.v[0].set(); } fn main() {}",
        &["error[E0603]", "`c` is not declared as mutable"],
    );
    check_with_struct(
        "fn f(v: Vec<B>) { v[0].a.x = 2; } fn main() {}",
        &["error[E0603]", "`v` is not declared as mutable"],
    );
}

#[test]
fn method_as_function() {
    let check_call = |call: &str, expect: &[&str]| {
        let input =
            "struct A {} struct B {} impl A { fn a(&self, n: i32) {} fn b(&self) { A::c(self); } }";
        check(
            &format!("{input} fn main() {{ let a = A {{}}; {call}; }}"),
            expect,
        );
    };
    check_call("A::a(a, 1)", &["error[E0301]"]);
    check_call("A::a(&B {}, 1)", &["error[E0301]"]);
    check_call("A::a()", &["takes 2 arguments but 0"]);
    check_call("A::a(&a)", &["takes 2 arguments but 1"]);
    check_call("A::a(&a, true)", &["error[E0301]"]);
    check(
        "struct A { x: i32 } impl A { fn set(&mut self) {} fn f(&self) { A::set(self); } } fn main() {}",
        &["error[E0301]", "expected `&mut A`, found `&A`"],
    );
}

/// 別のモジュールにある同じ名前の型は、違う型として扱う
#[test]
fn same_name() {
    let check_types = |source: &str, expect: &str, found: &str| {
        let message = format!("expected `{expect}`, found `{found}`\n");
        check(source, &["error[E0301]", &message]);
    };
    check_types(
        "struct S {} mod m { pub struct S {} } fn f(s: S) {} fn main() { f(m::S {}); }",
        "crate::S",
        "crate::m::S",
    );
    check_types(
        "enum E { A } mod m { pub enum E { A } } fn f(e: Vec<E>) {} fn g(e: Vec<m::E>) { f(e); } fn main() {}",
        "Vec<crate::E>",
        "Vec<crate::m::E>",
    );
    let foreign =
        "#[link(name=\"System.Runtime.dll\")] extern { mod N { struct S {} enum E { A } } }";
    let input = format!("mod a {{ {foreign} }} mod N {{ pub struct S {{}} pub enum E {{ A }} }}");
    check_types(
        &format!("{input} fn f(s: &a::N::S) {{}} fn g(s: &N::S) {{ f(s); }} fn main() {{}}"),
        "&N.S",
        "&crate::N::S",
    );
    check_types(
        &format!("{input} fn f(e: N::E) {{}} fn main() {{ f(a::N::E::A); }}"),
        "crate::N::E",
        "N.E",
    );
}

#[test]
fn unresolved_path() {
    check(
        "impl A { fn f(&self) {} } fn main() {}",
        &["error[E0201]", "`A`", "test.ad:1:6\n"],
    );
    check(
        "mod m { fn f() { g(); } } fn main() {}",
        &["error[E0201]", "`g`"],
    );
    check(
        "mod m { fn f() { n::g(); } } fn main() {}",
        &["undeclared crate or module `n`"],
    );
    check(
        "mod m { fn f() { self::n::g(); } } fn main() {}",
        &["could not find `n` in `self`"],
    );
    check(
        "mod m {} fn main() { m::n::g(); }",
        &["could not find `n` in `m`"],
    );
    check("mod m {} fn main() { m::g(); }", &["error[E0201]", "`g`"]);
    // 外側のモジュールにあるものは、`super`か`crate`を付けないと使えない
    check(
        "fn g() {} mod m { fn f() { g(); } } fn main() {}",
        &["error[E0201]", "`g`"],
    );
    check(
        "struct A {} mod m { fn f(a: A) {} } fn main() {}",
        &["error[E0201]", "`A`", "test.ad:1:29\n"],
    );
    check(
        "mod n { fn g() {} } mod m { fn f() { n::g(); } } fn main() {}",
        &["undeclared crate or module `n`"],
    );
    check(
        "fn main() { super::f(); }",
        &["too many leading `super` keywords"],
    );
    check(
        "mod m { fn f(a: super::super::A) {} } fn main() {}",
        &["too many leading `super` keywords", "test.ad:1:17\n"],
    );
    check(
        "mod m { fn f() { m::super::g(); } } fn main() {}",
        &["error[E0101]", "`super`"],
    );
    // モジュールは、型や値としては使えない
    check(
        "mod m {} fn f(a: m) {} fn main() {}",
        &["expected type, found module `m`", "test.ad:1:18\n"],
    );
    check(
        "mod m {} fn main() { let a = m {}; }",
        &["expected type, found module `m`"],
    );
    check(
        "mod m {} fn main() { let a = m; }",
        &["error[E0201]", "`m`"],
    );
    check("fn main() { let a = crate; }", &["error[E0201]", "`crate`"]);
    check(
        "fn main() { let x = 1; m::x; }",
        &["undeclared crate or module `m`"],
    );
    check(
        "mod m {} fn main() { let x = 1; m::x; }",
        &["error[E0201]", "`x`"],
    );
    check("struct A {} fn main() { A::B; }", &["error[E0201]", "`B`"]);
    check(
        "enum A { B } fn main() { A::B(); }",
        &[
            "the enum value `B` has no fields",
            "help: remove the fields: `A::B`",
        ],
    );
    check(
        "enum A { B } fn main() { A::C(); }",
        &["error[E0201]", "`C`"],
    );
    check("enum A { B } fn main() { A::C; }", &["error[E0201]", "`C`"]);
    check(
        "mod m { struct A {} } fn f(a: A) {} fn main() {}",
        &["error[E0201]", "`A`", "test.ad:1:31\n"],
    );
    check(
        "mod m { struct A {} } fn main() { let a = A {}; }",
        &["error[E0201]", "`A`"],
    );
    check(
        "mod m {} fn main() { let a = m::A {}; }",
        &["error[E0201]", "`A`", "test.ad:1:30\n"],
    );
    check(
        "fn main() { let a = m::A {}; }",
        &["undeclared crate or module `m`", "test.ad:1:21\n"],
    );
    check(
        "impl m::A {} fn main() {}",
        &[
            "undeclared crate or module `m`",
            "test.ad:1:6\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { let a = Self {}; }",
        &["`Self` is only available in impls"],
    );
}

#[test]
fn value_of_loop_body() {
    check(
        "fn main() {\n    while false {\n        7\n    }\n}\n",
        &["error[E0301]", "test.ad:3:9\n"],
    );
    check(
        "fn main() { loop { break; 7 } }",
        &["error[E0301]", "test.ad:1:27\n"],
    );
}

#[test]
fn not_all_paths_return() {
    check(
        "fn f(a: i32) -> i32 { if a == 1 { return 1; } } fn main() {}",
        &["error[E0301]"],
    );
    check(
        "fn f() -> i32 { while true { return 1; } } fn main() {}",
        &["error[E0301]"],
    );
    check(
        "fn f(a: i32) -> i32 { loop { if a == 1 { break; } return 1; } } fn main() {}",
        &["error[E0301]"],
    );
    check("fn main() { if true { 1 } }", &["error[E0301]"]);
}

#[test]
fn mismatched_types() {
    check(
        "fn f(s: string) {} fn main() { f(1); }",
        &["error[E0301]", "test.ad:1:34\n"],
    );
    check(
        "fn main() { let a: i32 = 1; let b = a as &i32; }",
        &["error[E0308]"],
    );
    check(
        "fn f() -> i32 { return \"a\"; } fn main() {}",
        &["error[E0301]", "due to 1 previous error"],
    );
}

#[test]
fn index() {
    check(
        "fn main() {\n    let v: Vec<i32> = Vec::new();\n    println!(v[\"x\"]);\n}\n",
        &["error[E0301]", "test.ad:3:16\n"],
    );
    check(
        "fn main() { let a: i32 = 1; println!(a[0]); }",
        &["cannot index into a value of type `i32`"],
    );
    check(
        "fn main() { println!(a[0]); }",
        &["error[E0201]", "test.ad:1:22\n"],
    );
    check(
        "fn main() { let v: Vec<i32>; println!(v[0]); }",
        &["error[E0604]"],
    );
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); let w = v; println!(v[0]); }",
        &["use of moved value: `v`"],
    );
    check(
        "fn main() { let mut v = 1; v[0] = 1; }",
        &["cannot index into a value of type"],
    );
    check(
        "fn main() { \"a\"[0]; }",
        &["cannot index into a value of type `string`"],
    );
    check("fn main() { v[0] = 1; }", &["error[E0201]", "`v`"]);
    check(
        "fn f(mut v: Vec<i32>) { v[\"a\"] = 1; } fn main() {}",
        &["error[E0301]", "test.ad:1:27\n"],
    );
    check(
        "fn f(mut v: Vec<i32>) { v[0] = \"a\"; } fn main() {}",
        &["error[E0301]", "test.ad:1:25\n"],
    );
    check(
        "fn f(mut v: Vec<i32>) { let w = v; v[0] = 1; } fn main() {}",
        &["use of moved value: `v`"],
    );
    check(
        "fn f(v: Vec<i32>) -> Vec<i32> { v } fn g(v: Vec<i32>) { f(v)[0]; v[0]; } fn main() {}",
        &["use of moved value: `v`"],
    );
    check(
        "fn f() -> i32 { 1 } fn main() { f() += 1; }",
        &["error[E0317]"],
    );
    // 自分自身を含む型は作れない
    check(
        "fn main() { let mut v = Vec::new(); v.push(v); }",
        &["type annotations needed"],
    );
    check(
        "fn main() { let mut v = Vec::new(); v[0] = v; }",
        &["type annotations needed"],
    );
}

#[test]
fn type_annotations_needed() {
    check(
        "fn main() {\n    let a;\n}\n",
        &["type annotations needed for `a`", "test.ad:2:9\n"],
    );
    check(
        "fn main() { let v = Vec::new(); }",
        &["type annotations needed for `v`"],
    );
    check(
        "fn main() { let v = Vec::new(); let f = || { println!(1); }; }",
        &["type annotations needed for `v`"],
    );
    // クロージャの外側と内側の両方のエラーを報告する
    check(
        "fn main() { let a: string = 1; let f = || { a.f(); }; }",
        &["error[E0301]", "test.ad:1:17\n", "error[E0202]", "`f`"],
    );
    // 同じ型だと分かった変数が、別々の型になる
    check(
        "fn main() { let a = 1; let b = a; let c: i64 = a; let d: i32 = b; }",
        &["error[E0301]", "test.ad:1:55\n"],
    );
    check(
        "fn main() { let a = 1; let b: i32 = a; let f = || { let c: i64 = a; }; }",
        &["error[E0301]", "test.ad:1:57\n"],
    );
    check(
        "fn main() { Vec::new(); }",
        &["type annotations needed for `Vec`", "test.ad:1:13\n"],
    );
    check(
        "fn main() { assert_eq!(Vec::new(), 1); }",
        &["error[E0301]: expected `{integer}`, found `Vec<_>`"],
    );
}

#[test]
fn unknown_mismatch() {
    // 型が決まらないことではなく、型が合わないことを報告する
    check(
        "fn f() -> i32 { None } fn main() {}",
        &[
            "error[E0301]: expected `i32`, found `Option<_>`",
            "test.ad:1:17\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { let mut v = [1, 2]; let i = 0; v[i] = Err(5); }",
        &["error[E0301]", "found `Result<_, ", "test.ad:1:51\n"],
    );
    check(
        "fn f(x: i32) {} fn main() { f(Vec::new()); }",
        &["error[E0301]: expected `i32`, found `Vec<_>`"],
    );
    check(
        "fn f(x: string) {} fn main() { f([]); }",
        &["error[E0301]: expected `string`, found `[_; 0]`"],
    );
    let output = check(
        "fn f() -> Option<i32> { Some(1) } fn main() { f()?; let mut v = [1]; let i = 0; v[i] = Default::default; }",
        &["error"],
    );
    assert!(!output.contains("operand:"), "{output}");
}

#[test]
fn after_return() {
    check(
        "fn main() { return; undefined_fn(); }",
        &["cannot find function `undefined_fn`", "test.ad:1:21\n"],
    );
    check(
        "fn f() -> i32 { return 1; let x: i32 = \"a\"; x } fn main() {}",
        &["error[E0301]", "test.ad:1:31\n"],
    );
}

#[test]
fn invalid_assign() {
    check("fn main() { 1 = 2; }", &["error[E0317]"]);
}
