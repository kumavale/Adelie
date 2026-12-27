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
fn multiple_lines() {
    // 行の始めから
    check(
        "fn main() {\n    f(\n        1\n    );\n}\nfn f() {}\n",
        &[" --> test.ad:2:5\n\
             2 | /     f(\n\
             3 | |         1\n\
             4 | |     );\n\
             \x20 | |_____^\n"],
    );
    // 行の途中から
    check(
        "fn main() {\n    let a = f(\n        \"x\",\n    );\n}\nfn f() {}\n",
        &["2 |       let a = f(\n\
             \x20 |  _____________^\n\
             3 | |         \"x\",\n\
             4 | |     );\n\
             \x20 | |_____^\n"],
    );
}

/// 範囲が長い場合は、途中を省略する
#[test]
fn many_lines() {
    let source = |lines: usize| {
        let args = (0..lines).map(|i| format!("{i},\n")).collect::<String>();
        format!("fn main() {{\nf(\n{args});\n}}\nfn f() {{}}\n")
    };
    check(
        &source(6),
        &[
            "2 | / f(\n3 | | 0,\n4 | | 1,\n5 | | 2,\n6 | | 3,\n7 | | 4,\n8 | | 5,\n9 | | );\n  | |_^\n",
        ],
    );
    check(
        &source(7),
        &[
            " 2 | / f(\n 3 | | 0,\n 4 | | 1,\n 5 | | 2,\n 6 | | 3,\n...  |\n 9 | | 6,\n10 | | );\n   | |_^\n",
        ],
    );
}

/// 全角文字とタブの後ろでも、位置がずれない
#[test]
fn wide_chars() {
    check(
        "fn main() { \"日本語\"; let a: i32 = \"x\"; }",
        &[
            "test.ad:1:24\n",
            "1 | fn main() { \"日本語\"; let a: i32 = \"x\"; }\n  |                           ^^^^^^",
        ],
    );
    check(
        "fn main() {\n\tprintln!(name);\n}",
        &[
            "error[E0007]",
            "test.ad:2:11\n",
            "2 |     println!(name);\n  |              ^^^^\n",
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

/// とても長い行は、エラーの場所の周りだけを表示する
#[test]
fn long_line() {
    let repeat = |text: &str, count| text.repeat(count);
    check(
        &format!(
            "fn main() {{ {}let a: i32 = \"x\"; {}}}",
            repeat("1; ", 100),
            repeat("2; ", 100)
        ),
        &[
            "test.ad:1:317\n",
            &format!(
                "\n1 | ...{}let a: i32 = \"x\"; {}2;...\n  | {}^^^^^^\n",
                repeat("1; ", 32),
                repeat("2; ", 28),
                repeat(" ", 103)
            ),
        ],
    );
}
