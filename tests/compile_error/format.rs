use super::check;

#[test]
fn argument_count() {
    check(
        "fn main() {\n    println!(\"{} {}\", 1);\n}\n",
        &[
            "2 placeholders but 1 argument was supplied",
            "test.ad:2:5\n",
        ],
    );
    check(
        "fn main() {\n    print!(\"{}\", 1, 2);\n}\n",
        &[
            "1 placeholder but 2 arguments were supplied",
            "test.ad:2:5\n",
        ],
    );
    check(
        "fn main() { panic!(\"{}\"); }",
        &["1 placeholder but 0 arguments were supplied"],
    );
    for name in ["print", "eprint"] {
        check(
            &format!("fn main() {{ {name}!(); }}"),
            &["requires at least a format string argument"],
        );
    }
}

#[test]
fn invalid_format_string() {
    check(
        "fn main() { println!(\"}\"); }",
        &["unmatched `}` found", "test.ad:1:22\n"],
    );
    check(
        "fn main() { println!(\"a{\"); }",
        &[
            "unmatched `{` found",
            "test.ad:1:22\n",
            "help: write `{{` to show `{`",
        ],
    );
    check(
        "fn main() { print!(\"{:?}\", 1); }",
        &["the format specifier `{:?}` is not supported yet"],
    );
    check(
        "fn main() { panic!(\"{0}\", 1); }",
        &["the position of an argument `{0}` is not supported yet"],
    );
    check(
        "fn main() { println!(\"{a.b}\"); }",
        &[
            "expected the name of a variable in `{}`, found `a.b`",
            "due to 1 previous error",
        ],
    );
    check(
        "fn main() { println!(1, 2); }",
        &["format argument must be a string literal"],
    );
}

/// `{..}`に書いた変数
#[test]
fn variables() {
    check(
        "fn main() { println!(\"{} {a}\", 1); }",
        &["cannot find value `a` in this scope", "test.ad:1:22\n"],
    );
    check(
        "fn main() { let a = 1; println!(\"{a}\", a); }",
        &["0 placeholders but 1 argument was supplied"],
    );
    check(
        "fn main() { let a: i32; println!(\"{a}\"); }",
        &["use of possibly-uninitialized variable: `a`"],
    );
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); println!(\"{v}\"); }",
        &["cannot print a value of type `Vec<i32>`", "test.ad:1:52\n"],
    );
    check(
        "struct A {} fn main() { let a = A {}; let b = a; panic!(\"{a}\"); }",
        &["use of moved value: `a`", "test.ad:1:57\n"],
    );
    check(
        "fn f(a: &i32) { || println!(\"{a}\"); } fn main() {}",
        &[
            "cannot capture a reference `a` in a closure",
            "test.ad:1:29\n",
        ],
    );
}

#[test]
fn unprintable() {
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); println!(v); }",
        &["cannot print a value of type `Vec<i32>`", "test.ad:1:52\n"],
    );
}
