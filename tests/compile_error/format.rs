use super::check;

#[test]
fn argument_count() {
    check(
        "fn main() {\n    println!(\"{} {}\", 1);\n}\n",
        &[
            "2 placeholder[s] but 1 argument[s] were supplied",
            "test.ad:2:5\n",
        ],
    );
    check(
        "fn main() {\n    print!(\"{}\", 1, 2);\n}\n",
        &[
            "1 placeholder[s] but 2 argument[s] were supplied",
            "test.ad:2:5\n",
        ],
    );
    check(
        "fn main() { panic!(\"{}\"); }",
        &["1 placeholder[s] but 0 argument[s] were supplied"],
    );
    check(
        "fn main() { print!(); }",
        &["requires at least a format string argument"],
    );
}

#[test]
fn invalid_format_string() {
    check(
        "fn main() { println!(\"}\"); }",
        &["unmatched `}` found", "test.ad:1:22\n"],
    );
    check(
        "fn main() { println!(\"{\"); }",
        &["unimplemented formatting parameters"],
    );
    check(
        "fn main() { println!(1, 2); }",
        &["format argument must be a string literal"],
    );
}

#[test]
fn unprintable() {
    check(
        "fn main() { let v: Vec<i32> = Vec::new(); println!(v); }",
        &["cannot print a value of type `Vec<i32>`", "test.ad:1:52\n"],
    );
}
