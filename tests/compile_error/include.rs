use super::{check, check_files};

#[test]
fn arguments() {
    let message = "the argument must be a string literal, which is the path of the file";
    check("fn main() { include_str!(); }", &[message, "test.ad:1:13"]);
    check(
        "fn main() { include_bytes!(\"a.txt\", \"b.txt\"); }",
        &[message, "test.ad:1:13"],
    );
    check(
        "fn main() { let path = \"a.txt\"; include_dir!(path); }",
        &[message, "test.ad:1:33"],
    );
    check(
        "fn main() { include_str(\"a.txt\"); }",
        &["help:", "use `!` to call the macro: `include_str!(..)`"],
    );
}

#[test]
fn types() {
    check_files(
        &[
            (
                "test.ad",
                "fn main() {
let _a: string = include_bytes!(\"a.txt\");
let _b: i32 = include_str!(\"a.txt\");
let _c: Vec<string> = include_dir!(\"dir\");
}",
            ),
            ("a.txt", "a"),
            ("dir/b.txt", "b"),
        ],
        &[
            "expected `string`, found `Vec<u8>`",
            "test.ad:2:5\n",
            "expected `i32`, found `string`",
            "test.ad:3:5\n",
            "expected `Vec<string>`, found `Dir`",
            "test.ad:4:5\n",
        ],
    );
}

#[test]
fn kinds() {
    check_files(
        &[
            (
                "test.ad",
                "mod sub;
fn main() {
include_str!(\"missing.txt\");
include_bytes!(\"dir\");
include_dir!(\"dir/b.txt\");
}",
            ),
            (
                "sub/mod.ad",
                "pub fn f() -> string { include_str!(\"dir/b.txt\") }",
            ),
            ("dir/b.txt", "b"),
        ],
        &[
            "`missing.txt` does not exist",
            "help:",
            "write the path relative to the directory of this source file",
            "test.ad:3:14\n",
            "`dir` is a directory",
            "use `include_dir!` to embed the files in a directory",
            "test.ad:4:16\n",
            "`dir/b.txt` is not a directory",
            "use `include_str!` or `include_bytes!` to embed a file",
            "test.ad:5:14\n",
            "`sub/dir` does not exist",
            "sub/mod.ad:1:37\n",
        ],
    );
}

/// 他の人が書いたプログラムをコンパイルしただけで、関係のないファイルが埋め込まれるのを防ぐ
#[test]
fn outside() {
    let outside = [
        "../compile_error/a.txt",
        "a/../../b",
        "..",
        "a/../../include__outside/test.ad",
    ];
    for path in outside {
        check(
            &format!("fn main() {{ include_str!(\"{path}\"); }}"),
            &[
                &format!("`{path}` is outside the directory of the program"),
                "test.ad:1:26\n",
            ],
        );
    }
    let invalid = [
        "",
        "/etc/passwd",
        "//server/share/a.txt",
        r"\\\\server\\share\\a.txt",
        r"\\\\?\\C:\\a.txt",
        "C:/a.txt",
        "C:a.txt",
        "test.ad:stream",
        r"a\\b.txt",
    ];
    for path in invalid {
        check(
            &format!("fn main() {{ include_bytes!(\"{path}\"); }}"),
            &[
                "cannot be used as the path of a file to embed",
                "write a relative path separated by `/`",
                "test.ad:1:28\n",
            ],
        );
    }
    // 特別な意味を持つ名前
    for path in ["CON", "NUL", "test.ad.", "test.ad ", "..."] {
        check(
            &format!("fn main() {{ include_str!(\"{path}\"); }}"),
            &[&format!("`{path}` does not exist")],
        );
    }
    check_files(
        &[
            (
                "test.ad",
                "mod sub; fn main() { include_dir!(\".\"); include_dir!(\"sub/..\"); }",
            ),
            (
                "sub/mod.ad",
                "pub fn f() { include_dir!(\"..\"); include_str!(\"../../a.txt\"); }",
            ),
        ],
        &[
            "the whole directory of the program cannot be embedded",
            "test.ad:1:35\n",
            "test.ad:1:54\n",
            "sub/mod.ad:1:27\n",
            "`../../a.txt` is outside the directory of the program",
            "sub/mod.ad:1:47\n",
        ],
    );
}
