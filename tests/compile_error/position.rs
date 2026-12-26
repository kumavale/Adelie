use super::check;

#[test]
fn first_line() {
    check(
        "fn main() { let a: i32 = \"x\"; }",
        &[
            "error[E0012]",
            "test.ad:1:17\n",
            "1 | fn main() { let a: i32 = \"x\"; }\n  |                 ^^^^^^",
        ],
    );
}

#[test]
fn after_comments() {
    check(
        r#"// line comment
fn main() { // trailing comment
    /* block
       comment */
    /* one line */ let a: i32 = "x";
}
"#,
        &[
            "error[E0012]",
            "test.ad:5:24\n",
            "5 |     /* one line */ let a: i32 = \"x\";\n",
        ],
    );
}

#[test]
fn unclosed_brace() {
    check(
        "fn main() {\n    println!(1);\n",
        &[
            "unclosed delimiter",
            "test.ad:1:11\n",
            "1 | fn main() {\n  |           ^",
        ],
    );
}
