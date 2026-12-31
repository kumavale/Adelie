use super::check;

#[test]
fn suffix() {
    check(
        "fn main() { println!(3000000000i32); }",
        &["literal out of range for `i32`", "test.ad:1:22\n"],
    );
    check(
        "fn main() { let a: i32 = 5i64; }",
        &["error[E0301]", "test.ad:1:17\n"],
    );
    check(
        "fn main() { let a: f64 = 5f32; }",
        &["error[E0301]", "test.ad:1:17\n"],
    );
    check(
        "fn main() { println!(3000000000 as i32); }",
        &["literal out of range for `i32`", "test.ad:1:22\n"],
    );
    check(
        "fn main() { let a = 3000000000; println!(a as i64); }",
        &["literal out of range for `i32`", "test.ad:1:21\n"],
    );
}

/// 数字と型の間には、空白を書けない
#[test]
fn separated_suffix() {
    for (number, ty) in [("1", "u8"), ("0xff", "i64"), ("1.5", "f32"), ("2", "f64")] {
        for source in [
            format!("fn main() {{ let x = {number} {ty}; println!(x); }}"),
            format!("fn main() {{ let x = -{number}\n{ty}; println!(x); }}"),
            format!("fn main() {{ println!(\"{{{number} {ty}}}\"); }}"),
        ] {
            check(
                &source,
                &[
                    &format!("a space is not allowed between a number and its type `{ty}`"),
                    "help: write the type right after the number, such as `1u8`",
                    "due to 1 previous error",
                ],
            );
        }
    }
    check(
        "fn main() { match 1u8 { 1 u8 => (), _ => () } }",
        &["a space is not allowed", "test.ad:1:27\n"],
    );
}

#[test]
fn shift() {
    check(
        "fn main() { 1 << 1.0; }",
        &["error[E0307]", "test.ad:1:13\n"],
    );
    check(
        "fn main() { 1.0 << 1; }",
        &["error[E0307]", "test.ad:1:13\n"],
    );
    check("fn main() { true >> true; }", &["error[E0307]"]);
    check(
        "fn main() { let a: i64 = 1; let b: i32 = 1 << a; let c: i32 = a << b; }",
        &["error[E0301]", "test.ad:1:54\n", "due to 1 previous"],
    );
    check(
        "fn main() { let v = Vec::new(); v[1.0]; }",
        &["error[E0301]", "test.ad:1:35\n"],
    );
}

#[test]
fn integer_out_of_range() {
    check(
        "fn main() {\n    let a: i32 = 2147483648;\n    let b: i32 = -2147483649;\n    println!(99999999999);\n}\n",
        &[
            "literal out of range for `i32`",
            "test.ad:2:18\n",
            "test.ad:3:18\n",
            "test.ad:4:14\n",
        ],
    );
    check(
        "fn main() { let a: i64 = 9223372036854775808; }",
        &["literal out of range for `i64`", "test.ad:1:26\n"],
    );
    check(
        "fn main() { let a: i64 = 999999999999999999999999999999999999999999; }",
        &["integer literal is too large", "test.ad:1:26\n"],
    );
}

#[test]
fn enum_out_of_range() {
    check(
        "enum A { X = 2147483648 } fn main() {}",
        &["literal out of range for `i32`", "test.ad:1:14\n"],
    );
    check(
        "enum A { X = 2147483647, Y } fn main() {}",
        &["the value of `Y` does not fit in `i32`", "test.ad:1:26\n"],
    );
}

#[test]
fn unterminated_string() {
    check(
        "fn main() {\n    println!(\"a);\n}\n",
        &["unterminated double quote string", "test.ad:2:14\n"],
    );
}

#[test]
fn unterminated_char() {
    check(
        "fn main() {\n    let c = 'a;\n}\n",
        &["unterminated character literal", "test.ad:2:13\n"],
    );
    // 文字列とは違い、行末の`\`で次の行へ続けることはできない
    for line_end in ["\n", "\r\n"] {
        check(
            &format!("fn main() {{ let c = '\\{line_end}a'; }}"),
            &["unterminated character literal", "test.ad:1:21\n"],
        );
    }
}

#[test]
fn unterminated_block_comment() {
    check(
        "fn main() {\n    /* a\n}\n",
        &["unterminated block comment", "test.ad:2:5\n"],
    );
    check(
        "fn main() { /* a /* b */ }",
        &["unterminated block comment", "test.ad:1:13\n"],
    );
}

#[test]
fn char_length() {
    check(
        "fn main() { let a = ''; let b = 'ab'; let c = '😀'; }",
        &[
            "must contain exactly one character",
            "test.ad:1:21\n",
            "test.ad:1:33\n",
            "`😀` does not fit in `char`",
        ],
    );
}

#[test]
fn unknown_escape() {
    check(
        r#"fn main() { println!("\q"); }"#,
        &[r"unknown character escape: `q`", "test.ad:1:23\n"],
    );
}

#[test]
fn invalid_unicode_escape() {
    for escape in [
        r"\u",
        r"\u3042",
        r"\u{}",
        r"\u{3042",
        r"\u{g}",
        r"\u{d800}",
        r"\u{110000}",
        r"\u{100000041}",
    ] {
        check(
            &format!("fn main() {{ println!(\"{escape}\"); }}"),
            &["invalid unicode escape", "test.ad:1:23\n"],
        );
    }
    check(
        r"fn main() { println!('\u{1f427}'); }",
        &["does not fit in `char`", "test.ad:1:22\n"],
    );
}

/// 文字を並べる向きを変えて、ソースを違う内容に見せかけることを防ぐ
#[test]
fn bidirectional_text() {
    for c in ['\u{202a}', '\u{202e}', '\u{2066}', '\u{2069}'] {
        let code = c as u32;
        let expects = [
            &format!("the character U+{code:04X} changes the direction of the text"),
            &format!("write it as `\\u{{{code:x}}}`"),
            "test.ad:1:16\n",
        ];
        check(&format!("fn main() {{ // {c} }}\n}}"), &expects);
        check(&format!("fn main() {{ /* {c} */ }}"), &expects);
        check(&format!("fn main() {{   \"{c}\"; }}"), &expects);
        check(&format!("fn main() {{    {c} }}"), &expects);
    }
}

#[test]
fn error_after_multiline_string() {
    check(
        "fn main() {\n    println!(\"a\nb\"); let a: i32 = 'x';\n}\n",
        &["error[E0301]", "test.ad:3:10\n"],
    );
}

#[test]
fn multiline_string_in_error() {
    check(
        "fn main() {\n    let a: i32 = \"a\nb\";\n}\n",
        &["error[E0301]", "test.ad:2:9\n"],
    );
}

/// 数の書き方
#[test]
fn numbers() {
    let one = "due to 1 previous error\n";
    for (number, message) in [
        ("0x", "expected digits after the prefix of the number"),
        ("0b", "expected digits after the prefix of the number"),
        ("0xg", "expected digits after the prefix of the number"),
        ("0x_", "expected digits after the prefix of the number"),
        ("0b102", "the digits of this number must be from `0` to `1`"),
        ("0b2", "the digits of this number must be from `0` to `1`"),
        ("0o8", "the digits of this number must be from `0` to `7`"),
        (
            "0XFF",
            "the prefix of a number must be written in lowercase",
        ),
        ("0xffffffff", "literal out of range for `i32`"),
        ("0x1ffu8", "literal out of range for `u8`"),
        (
            "0x1ffffffffffffffffffffffffffffffff",
            "integer literal is too large",
        ),
        ("1e400", "literal out of range for `f64`"),
        (
            "b'あ'",
            "a character after `b` must be ASCII, but `あ` is not",
        ),
        ("b'\\u{ff}'", "must be ASCII"),
        (
            "b''",
            "character literal must contain exactly one character",
        ),
        ("b\"ab\"", "a string of bytes cannot be written with `b`"),
    ] {
        check(
            &format!("fn main() {{ let x = \n{number}; println!(x); }}"),
            &[message, "test.ad:2:", one],
        );
    }
    check(
        "fn main() { let x = 1e; println!(x); }",
        &["error[E0101]: expected `;`, found `e`"],
    );
}

#[test]
fn raw_strings() {
    check(
        "fn main() { println!(r\"abc); }",
        &[
            "unterminated raw string",
            "help: write `\"` at the end",
            "test.ad:1:22\n",
        ],
    );
    check(
        "fn main() { println!(r##\"abc\"#); }",
        &["unterminated raw string", "help: write `\"##` at the end"],
    );
    check(
        r#"fn main() { println!("C:\dir"); }"#,
        &[
            r"unknown character escape: `d`",
            r#"help: write `\\` for a backslash, or add `r` before the string to use it without escapes: `r"C:\dir"`"#,
        ],
    );
    for escape in ["\\x1", "\\xff", "\\x", "\\xg0"] {
        check(
            &format!("fn main() {{ println!(\"{escape}\"); }}"),
            &[
                "invalid escape: write two hexadecimal digits up to `\\x7f`",
                "test.ad:1:23\n",
            ],
        );
    }
}
