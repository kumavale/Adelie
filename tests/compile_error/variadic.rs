use super::check;

#[test]
fn arguments() {
    check(
        "fn main() { f(); }\nfn f(a: i32, b: ...i32) {}",
        &[
            "this function takes at least 1 argument but 0 arguments were supplied",
            "test.ad:1:13\n",
            "due to 1 previous error",
        ],
    );
    check(
        "struct S {}\nimpl S { fn f(&self, a: i32, b: ...i32) {} }\nfn main() { S {}.f(); S::f(&S {}); }",
        &[
            "this function takes at least 1 argument but 0 arguments were supplied",
            "test.ad:3:18\n",
            "this function takes at least 2 arguments but 1 argument was supplied",
            "test.ad:3:23\n",
            "due to 2 previous errors",
        ],
    );
    for (argument, ty) in [("\"a\"", "string"), ("[1, 2]", "[{integer}; 2]")] {
        check(
            &format!("fn f(a: ...i32) {{}}\nfn main() {{ f({argument}); }}"),
            &[
                &format!("expected `i32`, found `{ty}`"),
                "test.ad:2:15\n",
                "due to 1 previous error",
            ],
        );
    }
    check(
        "fn f<T>(a: ...T) {}\nfn main() { f(); }",
        &[
            "type annotations needed for the generic arguments of `f`",
            "test.ad:2:13\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn f(a: ...i32) {}\nfn main() { let v: Vec<i32> = Vec::new(); f(v); f(v); }",
        &[
            "use of moved value: `v`",
            "test.ad:2:51\n",
            "due to 1 previous error",
        ],
    );
}

#[test]
fn declaration() {
    check(
        "fn f(a: ...i32, b: i32) {}\nfn main() {}",
        &[
            "a variadic parameter must be the last parameter",
            "test.ad:1:6\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn f(a: ...&mut i32) {}\nfn main() { let mut n = 1; f(&mut n); }",
        &[
            "a variadic parameter cannot receive `&mut` references",
            "test.ad:1:9\n",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { let f = |a: ...i32| 1; }",
        &[
            "a closure cannot have a variadic parameter",
            "test.ad:1:25\n",
            "due to 1 previous error",
        ],
    );
    check(
        "trait A { fn a(x: ...i32); }\nimpl A for i32 { fn a(x: Vec<i32>) {} }\nfn main() {}",
        &[
            "the type of `a` is different from the declaration in the trait `A`",
            "expected `fn a(...i32)`, found `fn a(Vec<i32>)`",
            "due to 1 previous error",
        ],
    );
    check(
        "#[link(name=\"System.Console.dll\")]\nextern { mod System { struct Console; impl Console { fn Write(a: ...i32); } } }\nfn main() {}",
        &["test.ad:2:"],
    );
}

#[test]
fn other_places() {
    for source in [
        "fn f(a: Vec<...i32>) {}\nfn main() {}",
        "fn f() -> ...i32 {}\nfn main() {}",
        "struct S { a: ...i32 }\nfn main() {}",
        "fn f((a, b): ...(i32, i32)) {}\nfn main() {}",
        "fn main() { let a: ...i32 = 1; }",
    ] {
        check(source, &["expected a type, found `...`", "test.ad:1:"]);
    }
    check(
        "fn main() { let a = ...1; }",
        &["expected an expression, found `...`", "test.ad:1:21\n"],
    );
}
