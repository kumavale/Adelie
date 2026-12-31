//! 他の言語の構文を書いた場合の、Adelieでの書き方の案内

use super::check;

/// `source`が、`error`というエラー1つと、`help`という案内になることを確認する
#[track_caller]
fn check_one(source: &str, error: &str, help: &str) {
    let help = format!("= help: {help}\n");
    check(source, &[error, &help, "due to 1 previous error"]);
}

/// `stmts`を`main`の中に書く
#[track_caller]
fn check_stmts(stmts: &str, error: &str, help: &str) {
    check_one(&format!("fn main() {{ {stmts} }}"), error, help);
}

#[test]
fn operators() {
    for (stmts, name, help) in [
        ("let mut x = 1; x++;", "++", "write `x += 1`"),
        ("let mut x = 1; ++x;", "++", "write `x += 1`"),
        ("let mut p = (1, 2); p.0--;", "--", "write `x -= 1`"),
        ("let mut x = 1; --x;", "--", "write `x -= 1`"),
        ("let mut x = 1; while x-- > 0 { }", "--", "write `x -= 1`"),
        ("let x = +1;", "+x", "remove `+`"),
        (
            "let x = 1; let y = x > 0 ? 1 : 2;",
            "? :",
            "write `if x { a } else { b }`",
        ),
        (
            "println!(1 == 1 ? -1 : (2));",
            "? :",
            "write `if x { a } else { b }`",
        ),
        ("if true and false { }", "and", "use `&&`"),
        ("let x = true or false;", "or", "use `||`"),
        ("if not true { }", "not", "use `!`"),
        ("let x = 1 === 1;", "===", "use `==`"),
        ("let x = 1 !== 1;", "!==", "use `!=`"),
        ("let x = 1 <> 1;", "<>", "use `!=`"),
        (
            "let x = Some(1); let y = x ?? 2;",
            "??",
            "write `x.unwrap_or(y)`",
        ),
        ("let v = [1]; if 1 in v { }", "in", "write `v.contains(x)`"),
        (
            "let v = [1]; if 1 not in v { }",
            "not in",
            "write `!v.contains(x)`",
        ),
        (
            "let x = Some(1); if x is None { }",
            "is",
            "use `matches!(x, pattern)`, or `==`",
        ),
        ("let v = [1]; println!(v->len());", "->", "use `.`"),
        (
            "let x = Some(1); println!(x!);",
            "x!",
            "write `x.unwrap()`, or handle `None` with `match` or `?`",
        ),
    ] {
        let message = format!("error[E0105]: there is no `{name}` operator");
        check_stmts(stmts, &message, help);
    }
    // `x--1`は、`x - -1`と同じ
    check(
        "fn main() { let mut x = 1; let y = x--1 - - 1; x++; }",
        &["test.ad:1:49\n", "error[E0105]", "due to 1 previous error"],
    );
}

#[test]
fn statements() {
    for (stmts, word, help) in [
        (
            "foreach (var x in [1]) { println!(x); }",
            "foreach",
            "use `for`: `for x in items { .. }`",
        ),
        (
            "let x = 1; switch (x) { case 1: println!(1); break; default: println!(2); }",
            "switch",
            "use `match`: `match x { 1 => { .. } _ => { .. } }`",
        ),
        (
            "try { println!(1); } catch (Exception e) { println!(e); } finally { }",
            "try",
            "a function that can fail returns a `Result`, so handle it with `match` or `?`",
        ),
        (
            "throw new Exception(\"a\");",
            "throw",
            "return `Err(..)` from the function to report a failure",
        ),
        (
            "let mut i = 0; do { i += 1; } while (i < 3);",
            "do",
            "use `loop`, and write `if !condition { break; }` at the end of it",
        ),
        (
            "until true { }",
            "until",
            "use `while` with the opposite condition",
        ),
        (
            "if true { } elif false { } else { }",
            "elif",
            "write `else if`",
        ),
        (
            "if true { } elseif (false) { }",
            "elseif",
            "write `else if`",
        ),
    ] {
        check_stmts(stmts, &format!("error[E0105]: there is no `{word}`"), help);
    }
    let help = "write `for x in items { .. }`";
    check_stmts(
        "for (int i = 0; i < 3; i++) { println!(i); }",
        "error[E0105]: there is no `for` with a condition",
        "write `for i in 0..<n { .. }`, or use `while`",
    );
    check_stmts(
        "for (x in [1]) { println!(x); }",
        "error[E0105]: the values after `for` are not written in parentheses",
        help,
    );
    check_stmts("for x of [1] { }", "expected `in`, found `of`", help);
    check_stmts("for x : [1] { }", "expected `in`, found `:`", help);
    check_stmts(
        "if true: println!(1);",
        "expected `{`, found `:`",
        "write the block in `{ }`",
    );
    check_stmts(
        "outer: loop { break; }",
        "error[E0105]: the name of a loop starts with `'`",
        "write `'outer: ..`",
    );
    check_stmts(
        "# comment\n",
        "error[E0105]: `#` is not used to write a comment",
        "write `//` before a comment",
    );
}

#[test]
fn declarations() {
    for (stmts, word, name) in [
        ("int x = 3;", "int", "x: i32"),
        ("string s = \"a\";", "string", "s: string"),
        ("Point p;", "Point", "p: Point"),
        ("auto x = 3;", "auto", "x"),
        ("x := 3;", ":=", "x"),
    ] {
        check_stmts(
            stmts,
            &format!("error[E0105]: `{word}` is not used to declare a variable"),
            &format!("write `let {name} = ..`, or `let mut {name} = ..` if the value changes"),
        );
    }
    check_stmts(
        "x: i32 = 3;",
        "error[E0105]: `let` is missing before the name of the variable",
        "write `let x = ..`, or `let mut x = ..` if the value changes",
    );
    check_stmts(
        "let int x = 3;",
        "error[E0105]: the type of a variable is written after its name",
        "write `x: i32`",
    );
    check_stmts(
        "static X: i32 = 3;",
        "error[E0105]: there is no `static` variable",
        "use `const` for a constant, or pass the value to the functions that need it",
    );
    check_stmts(
        "x = 3;",
        "error[E0201]: cannot find value `x` in this scope",
        "to declare a variable, write `let x = ..`",
    );
    check_stmts(
        "let x, y = 1, 2;",
        "error[E0101]: expected `;`, found `,`",
        "to declare multiple variables, write `let (x, y) = (1, 2);`",
    );
    check_stmts(
        "let mut a = 1; let mut b = 2; a, b = b, a;",
        "error[E0101]: expected `;`, found `,`",
        "to assign to multiple variables, write `(a, b) = (b, a);`",
    );
}

#[test]
fn expressions() {
    for (stmts, arrow, params) in [
        ("let f = x => x + 1;", "=>", "x"),
        ("let f = (x, y) => { x + y };", "=>", "x, y"),
        ("let f = () => 1;", "=>", ""),
        ("let f = (x) -> x + 1;", "->", "x"),
        ("[1].iter().map(x -> x + 1);", "->", "x"),
    ] {
        check_stmts(
            stmts,
            &format!("error[E0105]: a closure is not written with `{arrow}`"),
            &format!("write `|{params}| ..`"),
        );
    }
    check_stmts(
        "let f = |x| -> x + 1;",
        "error[E0101]: expected `{`, found `+`",
        "a closure with a return type needs a block: `|x| -> i32 { x + 1 }`",
    );
    for (stmts, ty) in [
        ("let x = (int) 3.5;", "i32"),
        ("let x = 1; let y = (f64) x / 2.0;", "f64"),
    ] {
        check_stmts(
            stmts,
            "error[E0105]: the type to convert a value to is written after the value",
            &format!("write `x as {ty}`"),
        );
    }
    for (stmts, prefix) in [
        ("let x = 1; println!($\"{x}\");", "$"),
        ("let x = 1; let s = f\"{x}\";", "f"),
    ] {
        check_stmts(
            stmts,
            &format!("error[E0105]: a string cannot be written with `{prefix}`"),
            "write `format!(\"{x}\")` to put values into a string",
        );
    }
    for (stmts, error) in [
        (
            "println!('hello');",
            "error[E0103]: character literal must contain exactly one character",
        ),
        // `'hello`は、ループの名前と区別できない
        (
            "println!('hello world');",
            "error[E0102]: unterminated character literal",
        ),
    ] {
        check_stmts(stmts, error, "write a string with `\"`: `\"abc\"`");
    }
}

#[test]
fn functions() {
    for (call, name, help) in [
        ("len([1])", "len", "call the method of the value: `x.len()`"),
        ("abs(1)", "abs", "call the method of the value: `x.abs()`"),
        (
            "max(1, 2)",
            "max",
            "call the method of the value: `x.max(y)`",
        ),
        (
            "int(\"1\")",
            "int",
            "write `x as i32` for a number, or `x.parse::<i32>()` for a string",
        ),
        (
            "printf(\"a\")",
            "printf",
            "use `println!(..)` to print a line",
        ),
    ] {
        check_stmts(
            &format!("{call};"),
            &format!("error[E0201]: cannot find function `{name}`"),
            help,
        );
    }
    check_stmts(
        "console.log(\"a\");",
        "error[E0201]: cannot find value `console`",
        "use `println!(..)` to print a line",
    );
}

#[test]
fn items() {
    for (item, word, purpose, help) in [
        ("def f() { }", "def", "declare a function", "write `fn`"),
        (
            "interface A { }",
            "interface",
            "declare a trait",
            "write `trait`",
        ),
        ("import std;", "import", "import a name", "write `use`"),
        (
            "namespace A { }",
            "namespace",
            "declare a module",
            "write `mod name { .. }`",
        ),
    ] {
        let message = format!("error[E0105]: `{word}` is not used to {purpose}");
        check_one(&format!("{item}\nfn main() {{ }}"), &message, help);
        // 関数の中にも項目を書ける
        check_stmts(item, &message, help);
    }
    for (item, help) in [
        ("int f(int x) { x }", "write `fn f(..) -> i32 { .. }`"),
        ("void f() { }", "write `fn f(..) { .. }`"),
    ] {
        check_one(
            &format!("{item}\nfn main() {{ }}"),
            "error[E0105]: a function is declared with `fn`, and its return type is written after the parameters",
            help,
        );
    }
    check_one(
        "static X: i32 = 1;\nfn main() { }",
        "error[E0105]: there is no `static` variable",
        "use `const` for a constant, or pass the value to the functions that need it",
    );
    check_one(
        "public fn f() { }\nfn main() { }",
        "error[E0105]: there is no `public` modifier",
        "write `pub`",
    );
    check_one(
        "let x = 3;\nfn main() { }",
        "expected an item, found `let`",
        "use `const` for a constant, or pass the value to the functions that need it",
    );
    check_one(
        "println!(1);",
        "expected an item, found `println`",
        "write the statements in a function: `fn main() { .. }`",
    );
    check_one(
        "# comment\nfn main() { }",
        "error[E0105]: `#` is not used to write a comment",
        "write `//` before a comment",
    );
}

#[test]
fn parameters_and_results() {
    let type_first = "error[E0105]: the type of a parameter is written after its name";
    let arrow = "error[E0105]: the return type of a function is written after `->`";
    let needs_type = "write the type after the name of the parameter: `x: i32`";
    let needs_block = "write the body in `{ }`";
    for (item, error, help) in [
        ("fn f(int x) { }", type_first, "write `x: i32`"),
        ("fn f(a: i32, Point p) { }", type_first, "write `p: Point`"),
        ("fn f(x) { }", "expected `:`, found `)`", needs_type),
        ("fn f(x i32) { }", "expected `:`, found `i32`", needs_type),
        (
            "fn f(): i32 { 1 }",
            arrow,
            "write `->` before the return type",
        ),
        (
            "fn f() i32 { 1 }",
            arrow,
            "write `->` before the return type",
        ),
        (
            "fn f() -> i32 = 1;",
            "error[E0105]: the body of a function is not written after `=`",
            needs_block,
        ),
        (
            "fn f(x: i32) -> i32 => x + 1;",
            "error[E0105]: the body of a function is not written after `=>`",
            needs_block,
        ),
    ] {
        check_one(&format!("{item}\nfn main() {{ }}"), error, help);
    }
}

#[test]
fn fields_and_members() {
    let separator = "separate them with `,`";
    for (item, error, help) in [
        (
            "struct P { int x; }",
            "error[E0105]: the type of a field is written after its name",
            "write `x: i32`",
        ),
        (
            "struct P { x: i32; y: i32; }",
            "expected `,` or `}`, found `;`",
            separator,
        ),
        (
            "enum E { A; B; }",
            "expected `,` or `}`, found `;`",
            separator,
        ),
        (
            "struct P { x: i32 = 3, y: i32 }",
            "error[E0105]: a field cannot have a default value",
            "write a function that creates the value: `fn new() -> Self { .. }`",
        ),
        (
            "struct P { private x: i32 }",
            "error[E0105]: there is no `private` modifier",
            "remove it, because an item without `pub` is private",
        ),
        (
            "struct P { x: i32, fn f(self) { } }",
            "error[E0105]: a function cannot be written in a struct",
            "write it in `impl P { .. }`",
        ),
        (
            "struct P { x: i32 }\nimpl P { public fn f(self) { } fn g(self) { } }",
            "error[E0105]: there is no `public` modifier",
            "write `pub`",
        ),
        (
            "struct P { x: i32 }\nimpl P { static fn f() { } }",
            "error[E0105]: there is no `static` modifier",
            "remove it, because a function without `self` does not need a value",
        ),
        (
            "struct P { x: i32 }\nimpl P { def f(self) { } }",
            "error[E0105]: `def` is not used to declare a function",
            "write `fn`",
        ),
        (
            "struct P { x: i32 }\nimpl P { fn f(this) { } }",
            "expected `:`, found `)`",
            "write `self`, `&self` or `&mut self`",
        ),
        (
            "trait T { }\nstruct P { x: i32 }\nimpl P : T { }",
            "error[E0105]: a trait is not implemented with `:`",
            "write `impl Trait for Type { .. }`",
        ),
        (
            "trait T { }\nstruct P { x: i32 }\nimpl T for P;",
            "expected `{`, found `;`",
            "write `{ }` even if there are no functions",
        ),
    ] {
        check_one(&format!("{item}\nfn main() {{ }}"), error, help);
    }
}
