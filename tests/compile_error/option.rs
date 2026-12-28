use super::check;

/// `a`は`Option<i32>`、`v`は`Option<Vec<i32>>`、`r`は`Result<i32, string>`
#[track_caller]
fn check_main(stmts: &str, expects: &[&str]) -> String {
    let input = "struct P { x: i32 } fn a() -> Option<i32> { None } fn v() -> Option<Vec<i32>> { None } fn r() -> Result<i32, string> { Ok(1) }";
    check(&format!("fn main() {{ {stmts} }}\n{input}"), expects)
}

#[test]
fn values() {
    check_main("let a = None;", &["type annotations needed for `a`"]);
    check_main(
        "let a = 1; let b = Some(&a);",
        &["a reference cannot be stored in a .NET object"],
    );
    check_main(
        "println!(Some(P { x: 1 }));",
        &[
            "cannot print a value of type `Option<P>`",
            "help: implement the trait: `impl Display for P { .. }`",
        ],
    );
    check_main("Some(P { x: 1 }) == None;", &["`P`"]);
    check_main(
        "match a() { Some(x) => {} }",
        &["`Option::None` is not covered"],
    );
    check_main(
        "match r() { Ok(1) => {}, Err(\"\") => {} }",
        &["not covered"],
    );
    check(
        "struct S { next: Option<S> } fn main() {}",
        &[
            "the struct `S` contains itself",
            "help: put the value in `Box` or `Vec`",
        ],
    );
}

#[test]
fn methods() {
    check_main("a().take(1);", &["error[E0029]"]);
    check_main(
        "let a = a(); a.take();",
        &["error[E0030]", "cannot call `take` that takes `&mut self`"],
    );
    check_main(
        "let v = v(); v.unwrap(); v.unwrap();",
        &["use of moved value: `v`"],
    );
    check_main(
        "let v = v(); let r = &v; r.unwrap();",
        &["cannot move a value of type `Option<Vec<i32>>` out of a reference"],
    );
    // エラーを表示できない場合は、`unwrap`できない
    check_main(
        "let r: Result<i32, P> = Ok(1); r.unwrap();",
        &[
            "the trait `Debug` is not implemented for `P`",
            "test.ad:1:46\n",
            "help: add `#[derive(Debug)]` to `P`",
        ],
    );
    check_main(
        "Some(P { x: 1 }).unwrap_or_default();",
        &["the trait `Default` is not implemented for `P`"],
    );
    check_main(
        "let v = Vec::<i32>::new(); v.pop();",
        &["error[E0030]", "cannot call `pop` that takes `&mut self`"],
    );
    check_main(
        "let mut v = Vec::<i32>::new(); v.pop(1);",
        &["error[E0029]"],
    );
    check_main(
        "let mut v = Vec::<i32>::new(); let s: string = v.pop();",
        &["error[E0012]"],
    );
}

/// `Vec`と配列の`get`
#[test]
fn get() {
    // 要素をコピーするので、コピーできない型では使えない
    for (stmts, ty, item, column) in [
        ("let v = Vec::<P>::new(); v.get(0);", "Vec<P>", "P", 40),
        ("[P { x: 1 }].get(0);", "[P; 1]", "P", 26),
        (
            "let a: [[i32; 2]; 1] = [[1, 2]]; a.get(0);",
            "[[i32; 2]; 1]",
            "[i32; 2]",
            48,
        ),
    ] {
        check_main(
            stmts,
            &[
                &format!(
                    "cannot use `get` for `{ty}`, because it copies the item, but `{item}` does not implement `Copy`"
                ),
                "help: check the index with `i < v.len()`, and use `&v[i]`",
                "`v[i].clone()`",
                &format!("test.ad:1:{column}\n"),
                "due to 1 previous error",
            ],
        );
    }
    check(
        "fn f<T>(v: &Vec<T>) -> Option<T> { v.get(0) } fn main() {}",
        &["`T` does not implement `Copy`", "test.ad:1:38\n"],
    );
    check_main("[1, 2].get();", &["error[E0029]", "test.ad:1:20\n"]);
    check_main("[1, 2].get(0, 1);", &["error[E0029]", "test.ad:1:20\n"]);
    check_main(
        "[1, 2].get(\"0\");",
        &["expected `i32`, found `string`", "test.ad:1:24\n"],
    );
    check_main(
        "[1, 2].get(0i64);",
        &["expected `i32`, found `i64`", "test.ad:1:24\n"],
    );
    check_main(
        "let x: i32 = [1, 2].get(0);",
        &["expected `i32`, found `Option<{integer}>`"],
    );
    check_main(
        "[1, 2].get::<string>(0);",
        &["`get` takes no generic arguments", "test.ad:1:20\n"],
    );
    check_main("[1, 2].get(0) = Some(1);", &["error[E0019]"]);
    check_main(
        "let mut v = Vec::<i32>::new(); let r = &mut v; v.get(0); r.push(1);",
        &[
            "cannot borrow `v` because it is mutably borrowed",
            "test.ad:1:62\n",
        ],
    );
    check_main(
        "let v = Vec::<i32>::new(); let w = v; v.get(0); w.len();",
        &["use of moved value: `v`"],
    );
}

/// 標準ライブラリの型なので、`impl`を追加できない
#[test]
fn std_items() {
    check(
        "impl<T> Option<T> { fn f(&self) {} } fn main() {}",
        &["cannot write `impl` for `Option`, which is defined in the standard library"],
    );
    check(
        "impl<T> Display for Option<T> { fn to_string(&self) -> string { \"\" } } fn main() {}",
        &["Display"],
    );
    check(
        "fn f(#[caller_location] s: string) {} fn main() {}",
        &["test.ad:1:6\n"],
    );
    check_main(
        "std::rt::vec::pop(Vec::<i32>::new());",
        &["error[E0031]", "module `rt` is private"],
    );
    // 自分で定義した`enum`の値は、`enum`の名前も書く
    check(
        "enum Slot { None, Item } fn f(s: Slot) { match s { None => {}, Slot::Item => {} } } fn main() {}",
        &[
            "error[E0012]",
            "test.ad:1:52\n",
            "help: write the name of the enum: `Slot::None`",
        ],
    );
    check(
        "enum O<T> { None, S(T) } fn f(o: O<i32>) { if let None = o {} } fn main() {}",
        &[
            "error[E0012]",
            "help: write the name of the enum: `O::None`",
        ],
    );
}

#[test]
fn if_let() {
    let stderr = check_main(
        "if let x = 1 {}",
        &[
            "the condition of `if let` is always true: this pattern matches all of the values",
            "test.ad:1:20\n",
            "help: declare the variable with `let`",
        ],
    );
    assert!(!stderr.contains("unreachable pattern"));
    check_main(
        "if let Some(_) | None = a() {}",
        &[
            "the condition of `if let` is always true",
            "help: use `match`",
        ],
    );
    check_main(
        "while let _ = 1 {}",
        &[
            "the condition of `while let` is always true",
            "help: use `loop { .. }`",
        ],
    );
    check_main(
        "if let Some(1) | Some(1) = a() {}",
        &["unreachable pattern"],
    );
    check_main("if let Some(x) = 1 {}", &["error[E0012]", "test.ad:1:20\n"]);
    check_main(
        "if let Some(x) = a() { x }",
        &[
            "error[E0018]: `if` may be missing an `else` clause: expected `()`, found `",
            "help: without `else`, the value is `()`",
        ],
    );
    check_main(
        "let n = if let Some(x) = a() { x };",
        &["error[E0018]", "test.ad:1:21\n"],
    );
    check_main(
        "let n = if let Some(x) = a() { x } else { \"a\" };",
        &["error[E0012]", "test.ad:1:53\n"],
    );
    check_main(
        "while let Some(x) = a() { println!(1); x }",
        &["error[E0012]", "test.ad:1:52\n"],
    );
    // 変数は、`{ }`の中だけで使える
    check_main(
        "if let Some(x) = a() {} else { x; }",
        &["error[E0007]", "`x`", "test.ad:1:44\n"],
    );
    check_main(
        "if let Some(x) = x {}",
        &["error[E0007]", "`x`", "test.ad:1:30\n"],
    );
    check_main("while let Some(x) = a() {} x;", &["error[E0007]", "`x`"]);
    // 値の移動と、変数の初期化
    check_main(
        "let v = v(); if let Some(x) = v {} v;",
        &["use of moved value: `v`"],
    );
    check_main(
        "let v = v(); while let Some(x) = v {}",
        &["use of moved value: `v`"],
    );
    check_main(
        "let v = v(); let r = &v; if let Some(x) = *r {}",
        &["cannot move a value of type `Vec<i32>` out of a reference"],
    );
    check_main(
        "let n: i32; if let Some(x) = a() { n = x; } n;",
        &["error[E0027]", "`n`"],
    );
    check_main(
        "let n: i32; while let Some(x) = a() { n = x; break; } n;",
        &["error[E0027]", "`n`"],
    );
}

#[test]
fn if_let_syntax() {
    check_main(
        "if let Some(x) { x; } else {}",
        &["error[E0001]: expected `=`, found `{`"],
    );
    check_main(
        "if let &x = 1 { x; } else {}",
        &["a reference cannot be written in a pattern"],
    );
    let help = "help: write the other condition in another `if`";
    check_main(
        "if let Some(x) = a() && x > 0 { x; }",
        &[
            "joining `let` with another condition by `&&` or `||` is not supported yet",
            help,
            "test.ad:1:34\n",
            "1 previous error\n",
        ],
    );
    check_main(
        "if 1 > 0 && let Some(x) = a() { }",
        &[
            "joining `let` with another condition by `&&` or `||` is not supported yet",
            help,
            "test.ad:1:25\n",
        ],
    );
    check_main(
        "while let Some(x) = a() || true {}",
        &["joining `let` with another condition by `&&` or `||` is not supported yet"],
    );
    check_main(
        "loop { while let Some(x) = { break; a() } {} }",
        &["cannot `break` in the condition of a loop"],
    );
    check_main(
        "loop { while { break; true } {} }",
        &[
            "cannot `break` in the condition of a loop",
            "test.ad:1:28\n",
        ],
    );
}

#[test]
fn try_operator() {
    let check_fn =
        |func: &str, expects: &[&str]| check_main(&format!("}} {func} fn end() {{"), expects);
    check_main(
        "a()?;",
        &[
            "the `?` operator on `Option` cannot be used in a function that returns nothing",
            "test.ad:1:16\n",
            "help: `?` returns `None` from the function, so the function must return `Option`",
        ],
    );
    check_fn(
        "fn f() -> i32 { r()? }",
        &[
            "the `?` operator on `Result` cannot be used in a function that returns `i32`",
            "so the function must return `Result`",
        ],
    );
    check_fn(
        "fn f() -> Result<i32, string> { Ok(a()?) }",
        &[
            "the `?` operator on `Option` cannot be used in a function that returns `Result<i32, string>`",
            "help: convert the value with `.ok_or(error)?`",
        ],
    );
    check_fn(
        "fn f() -> Option<i32> { Some(r()?) }",
        &[
            "the `?` operator on `Result` cannot be used in a function that returns `Option<i32>`",
            "help: convert the value with `.ok()?`",
        ],
    );
    check_fn(
        "fn f() -> Result<i32, i32> { Ok(r()?) }",
        &[
            "`?` returns the error `string`, but the error of the function is `i32`",
            "help: convert the error with `.map_err(|error| ..)?`",
        ],
    );
    check_fn(
        "fn f() -> Option<i32> { Some(P { x: 1 }?) }",
        &["can be used only for `Option` and `Result` of the standard library, but this is `P`"],
    );
    check_fn(
        "fn f(o: &Option<i32>) -> Option<i32> { Some(o?) }",
        &[
            "but this is `&Option<i32>`",
            "help: use the value instead of the reference to it: `(*x)?`",
        ],
    );
    check_fn(
        "fn f(o: &Option<Vec<i32>>) -> Option<i32> { Some((*o)?.len()) }",
        &["cannot move a value of type `Option<Vec<i32>>` out of a reference"],
    );
    check_fn(
        "fn f(o: Option<Vec<i32>>) -> Option<i32> { o?; o?; None }",
        &["use of moved value: `o`"],
    );
    check_fn(
        "fn n() {} fn f() -> Option<i32> { n()?; None }",
        &["can be used only for `Option` and `Result` of the standard library, but this is `()`"],
    );
    check_fn("fn f() -> Result<(), string> { r()? }", &["error[E0012]"]);
    check_fn("fn f() -> Result<(), string> { r()?; }", &["error[E0012]"]);
    check_fn(
        "fn f() -> Option<i32> { let s: string = a()?; None }",
        &["error[E0012]"],
    );
    // クロージャの中の`?`は、クロージャから戻る
    check_fn(
        "fn f() -> Option<i32> { let g = |x: i32| -> i32 { a()? }; None }",
        &["cannot be used in a function that returns `i32`"],
    );
    // 自分で定義した`Option`には使えない
    check(
        "mod m { pub enum Option { None } pub fn f() -> Option { Option::None?; Option::None } } fn main() {}",
        &["of the standard library, but this is `Option`"],
    );
    check_main("let a = 1 ? 2 : 3;", &["error[E0001]"]);
}
