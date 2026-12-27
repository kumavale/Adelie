//! 別のファイルにあるモジュール

use super::{check, check_files};

#[test]
fn not_found() {
    check(
        "mod foo;\nfn main() {}\n",
        &[
            "error[E0033]: file not found for module `foo`",
            "test.ad:1:5\n",
            "help:",
            "`foo.ad`",
            "`foo/mod.ad`",
        ],
    );
    check(
        "mod a { mod b { mod c; } }\nfn main() {}\n",
        &["test.ad:1:21\n", "`a/b/c.ad`", "`a/b/c/mod.ad`"],
    );
    // `foo.ad`の中では、`foo`ディレクトリから探す
    check_files(
        &[
            ("test.ad", "mod foo; fn main() {}"),
            ("foo.ad", "mod bar;"),
            ("bar.ad", ""),
        ],
        &["foo.ad:1:5\n", "`foo/bar.ad`"],
    );
    check_files(
        &[
            ("test.ad", "mod foo; fn main() {}"),
            ("foo/mod.ad", "mod bar;"),
            ("bar.ad", ""),
        ],
        &["foo/mod.ad:1:5\n", "`foo/bar.ad`"],
    );
}

#[test]
fn found_at_both() {
    check_files(
        &[
            ("test.ad", "mod foo; fn main() {}"),
            ("foo.ad", ""),
            ("foo/mod.ad", ""),
        ],
        &[
            "file for module `foo` found at both `foo.ad` and `foo/mod.ad`",
            "test.ad:1:5\n",
        ],
    );
}

#[test]
fn circular() {
    check(
        "mod test; fn main() {}",
        &["circular modules: `test.ad` -> `test.ad`", "test.ad:1:5\n"],
    );
}

/// 同じ宣言の数だけファイルを読み込むと、ディレクトリの深さに対して指数的に時間がかかる
#[test]
fn duplicated() {
    let files = (0..40)
        .map(|depth| (format!("{}a.ad", "a/".repeat(depth)), "mod a; mod a;"))
        .collect::<Vec<_>>();
    let mut files = files
        .iter()
        .map(|(path, source)| (path.as_str(), *source))
        .collect::<Vec<_>>();
    files.last_mut().unwrap().1 = "";
    files.push(("test.ad", "mod a; mod a; fn main() {}"));
    let message = "the name `a` is defined multiple times";
    check_files(&files, &[message, " --> test.ad:1:8\n"]);
}

/// エラーの位置は、そのファイルの中での位置になる
#[test]
fn position() {
    let main = "mod foo;\n\n\nfn main() {}\n";
    let check_module = |source: &str, expects: &[&str]| {
        check_files(&[("test.ad", main), ("foo.ad", source)], expects)
    };
    check_module(
        "// comment\nfn f() { let a = '; }\n",
        &["unterminated character literal", "foo.ad:2:18\n"],
    );
    check_module("\nfn f() {\n", &["unclosed delimiter", "foo.ad:2:8\n"]);
    check_module("\nfn f() { 1 + ; }\n", &["error[E0006]", "foo.ad:2:14\n"]);
    check_module(
        "\nfn f(a: A) {}\n",
        &["error[E0016]", "foo.ad:2:9\n", "2 | fn f(a: A) {}\n"],
    );
    check_module(
        "\nfn f() -> i32 { \"a\" }\n",
        &[
            "error[E0012]",
            "foo.ad:2:17\n",
            "2 | fn f() -> i32 { \"a\" }\n",
        ],
    );
    check_module(
        "\nfn f() {} fn f() {}\n",
        &["error[E0005]", "foo.ad:2:11\n"],
    );
    // 複数のファイルのエラーを、まとめて表示する
    check_files(
        &[
            ("test.ad", "mod a; mod b; fn main() {}"),
            ("a.ad", "fn a() { \"x }"),
            ("b.ad", "fn b() {"),
        ],
        &["a.ad:1:10\n", "b.ad:1:8\n", "due to 2 previous errors"],
    );
}

#[test]
fn truncated_item() {
    check("fn main() {} struct {} struct", &["error[E0003]"]);
    check("fn main() {} impl", &["error[E0003]"]);
    check("fn main() {} mod", &["error[E0003]"]);
    check("fn main() {} mod;", &["error[E0003]"]);
}
