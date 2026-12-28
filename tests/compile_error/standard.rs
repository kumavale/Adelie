use super::check;

#[test]
fn not_found() {
    check(
        "use std::foo; fn main() {}",
        &["error[E0032]", "`std::foo`"],
    );
    check(
        "use std::vec::Vec::new; fn main() {}",
        &["error[E0032]", "`Vec` is not a module or an enum"],
    );
    check(
        "use std::time::Duration::from_secs; fn main() {}",
        &["error[E0032]", "`Duration` is not a module or an enum"],
    );
    check(
        "fn main() { std::process::foo(); }",
        &["error[E0013]", "`foo`"],
    );
    check(
        "fn main() { crate::std::process::exit(1); }",
        &["could not find `std` in `crate`"],
    );
    check(
        "fn main() { let a: std = 1; }",
        &["expected type, found module `std`"],
    );
    // 自分で書いたモジュールを優先する
    check(
        "mod std {} fn main() { std::process::exit(1); }",
        &["could not find `process` in `std`"],
    );
}

#[test]
fn suggestion() {
    check(
        "fn main() { exit(1); }",
        &[
            "error[E0013]",
            "help: consider importing it: `use std::process::exit;`",
        ],
    );
    check(
        "fn main() { process::exit(1); }",
        &["help: consider importing it: `use std::process;`"],
    );
    check(
        "fn f(d: Duration) {} fn main() {}",
        &[
            "error[E0016]",
            "help: consider importing it: `use std::time::Duration;`",
        ],
    );
}

#[test]
fn generics() {
    check(
        "fn main() { let a: Vec = Vec::new(); }",
        &["missing generics for `Vec`", "test.ad:1:20\n"],
    );
    check(
        "fn main() { let a: Vec<i32, i32> = Vec::new(); }",
        &["`Vec` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check(
        "struct A {} fn f(a: A<i32>) {} fn main() {}",
        &["`A` takes no generic arguments", "test.ad:1:21\n"],
    );
    check(
        "fn f(a: Vec<A>) {} fn main() {}",
        &["error[E0016]", "`A`", "test.ad:1:13\n"],
    );
    check(
        "fn main() { let v = Vec::<i32, i32>::new(); }",
        &["`Vec` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check(
        "fn main() { let v = Vec::new::<i32>(); }",
        &["`new` takes no generic arguments"],
    );
    check(
        "fn main() { let mut v = Vec::<i32>::new(); v.push(\"a\"); }",
        &["error[E0012]", "test.ad:1:51\n"],
    );
    check(
        "struct A {} fn main() { A::<i32> {}; }",
        &["`A` takes no generic arguments", "test.ad:1:25\n"],
    );
    check(
        "fn f() {} fn main() { f::<i32>(); }",
        &["`f` takes no generic arguments", "test.ad:1:23\n"],
    );
    check(
        "fn f() {} fn main() { let g = f::<i32>; }",
        &["`f` takes no generic arguments", "test.ad:1:31\n"],
    );
    check(
        "fn main() { let f = || 1; f.Invoke::<i32>(); }",
        &["`Invoke` takes no generic arguments"],
    );
    check(
        "fn main() { 1.max::<i32>(2); }",
        &["`max` takes no generic arguments"],
    );
    // `#[lang]`は、標準ライブラリだけで使える
    check(
        "#[lang(name=\"Vec\")] struct A {} fn main() { A::new(); }",
        &["cannot find attribute `lang` in this scope"],
    );
}

#[test]
fn implementation() {
    check(
        "impl Vec<i32> { fn f() {} } fn main() {}",
        &["cannot write `impl` for `Vec`", "test.ad:1:6\n"],
    );
    check("fn main() { Vec::f(); }", &["error[E0014]", "`f`", "`Vec`"]);
    check(
        "impl std::time::Duration { fn f() {} } fn main() {}",
        &["cannot write `impl` for `Duration`"],
    );
}

#[test]
fn private() {
    check(
        "fn main() { let d = std::time::Duration { nanos: 1 }; }",
        &["error[E0031]", "field `nanos` of struct `Duration`"],
    );
    check(
        "fn main() { std::time::Duration::from_units(1, 1); }",
        &["error[E0031]", "`from_units` is private"],
    );
}

#[test]
fn builtin_methods() {
    check(
        "impl string { fn f(&self) {} } fn main() {}",
        &[
            "cannot write `impl` for `string`, which is a primitive type",
            "test.ad:1:6\n",
        ],
    );
    check(
        "fn main() { \"a\".f(); }",
        &["error[E0014]", "`f`", "`string`"],
    );
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); v.f(); }",
        &["error[E0014]", "`f`", "`Vec<"],
    );
    check(
        "fn main() { \"a\".contains(1); }",
        &["error[E0012]", "test.ad:1:26\n"],
    );
    check("fn main() { \"a\".contains(); }", &["error[E0029]"]);
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); v.len(1); }",
        &["error[E0029]"],
    );
    // メソッドを呼び出す時に、型が決まる
    check(
        "fn main() { let a = 5; let b: i64 = 1; a.max(b); let c: i32 = a; }",
        &["error[E0012]", "test.ad:1:54\n"],
    );
    check(
        "fn main() { let a = 5; let b = a.max(1); let c: i64 = a; let d: i32 = b; }",
        &["error[E0012]", "test.ad:1:62\n"],
    );
    check(
        "fn main() { let a: i32 = 5; let b: i64 = 1; a.max(b); }",
        &["error[E0012]", "test.ad:1:51\n"],
    );
    check(
        "fn main() { 3.max(\"a\"); }",
        &["error[E0012]", "test.ad:1:19\n"],
    );
    check(
        "fn main() { let a: i32 = 3.max(3000000000); }",
        &["literal out of range for `i32`", "test.ad:1:32\n"],
    );
    check(
        "fn main() { let a = 5; a.CompareTo(1); let b: i64 = a; }",
        &["error[E0012]"],
    );
}

/// 標準ライブラリの内部で使っているもの
#[test]
fn internal() {
    check(
        "fn main() { std::rt::begin_panic(\"a\", \"b\"); }",
        &["error[E0031]", "module `rt` is private"],
    );
    check(
        "use std::rt; fn main() {}",
        &["error[E0031]", "module `rt` is private"],
    );
}

#[test]
fn never() {
    check(
        "fn f() -> ! {} fn main() { f(); }",
        &["error[E0012]", "test.ad:1:13\n"],
    );
    check(
        "fn f() -> ! { return 1; } fn main() { f(); }",
        &["error[E0012]", "test.ad:1:15\n"],
    );
    check(
        "fn f(a: !) {} fn main() {}",
        &["error[E0002]", "test.ad:1:9\n"],
    );
}

#[test]
fn macros() {
    check(
        "fn main() { let a = f!(1); }",
        &["cannot find macro `f` in this scope", "test.ad:1:21\n"],
    );
    for args in ["[1, 2]", "[0; 3]", "[]"] {
        check(
            &format!("fn main() {{ let v = vec!{args}; }}"),
            &[
                "cannot find macro `vec` in this scope",
                "help: use `Vec::from([..])` or `Vec::new()`",
                "test.ad:1:21\n",
                "due to 1 previous error\n",
            ],
        );
    }
    check(
        "fn main() { println(1); }",
        &[
            "error[E0013]",
            "help: use `!` to call the macro: `println!(..)`",
        ],
    );
}

#[test]
fn arguments() {
    check(
        "fn main() { std::process::exit(\"a\"); }",
        &["error[E0012]", "test.ad:1:32\n"],
    );
}

/// 入力が終わっている場合があるので、`read_line!`の結果は`Option`になる
#[test]
fn read_line() {
    check(
        "fn main() { let line: string = read_line!(); }",
        &["expected `string`, found `Option<string>`"],
    );
    check(
        "fn main() { read_line!().len(); }",
        &[
            "no method named `len` found for type `Option<string>`",
            "`string` has the method, so take the value out of the `Option` first, for example with `if let` or `unwrap()`",
        ],
    );
    check(
        "fn main() { read_line!(1); }",
        &["`read_line!` takes no arguments", "test.ad:1:13\n"],
    );
}
