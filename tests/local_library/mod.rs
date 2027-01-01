//! `adelie.toml`の`path`で、このディレクトリの中のライブラリを使うプログラム

use super::{copy_dir, expected_stdout, ilasm, output_dir, run, tests_dir};
use std::env::consts::EXE_SUFFIX;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};

/// 他のテストと分けたディレクトリに、`files`のファイルを作る
fn write_files(test: &str, files: &[(&str, &str)]) -> PathBuf {
    let dir = output_dir("local_library").join(test);
    let _ = fs::remove_dir_all(&dir);
    for (path, text) in files {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    dir
}

fn adelie(dir: &Path, args: &[&str]) -> Output {
    let mut command = Command::new(env!("CARGO_BIN_EXE_adelie"));
    let command = command.args(args).current_dir(dir).stdin(Stdio::null());
    command.env("NO_COLOR", "1").output().unwrap()
}

/// 成功することを確認して、標準出力を返す
#[track_caller]
fn succeed(dir: &Path, args: &[&str]) -> String {
    let Output {
        status,
        stdout,
        stderr,
    } = adelie(dir, args);
    let stdout = String::from_utf8_lossy(&stdout).replace("\r\n", "\n");
    let stderr = String::from_utf8_lossy(&stderr);
    assert!(status.success(), "{args:?}\n{stdout}\n{stderr}");
    stdout
}

/// 失敗して、`expect`を表示することを確認する。エラー出力を返す
#[track_caller]
fn fail(dir: &Path, args: &[&str], expect: &str) -> String {
    let output = adelie(dir, args);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "{args:?}\n{stderr}");
    assert!(stderr.contains(expect), "{args:?}\n{stderr}");
    stderr.into_owned()
}

#[test]
fn local_library() {
    let dir = output_dir("local_library").join("local_library");
    copy_dir(&tests_dir().join("local_library"), &dir);
    let app = dir.join("app");
    let source = fs::read_to_string(app.join("src/main.ad")).unwrap();
    succeed(&app, &["build"]);
    let built = app.join(format!(".target/release/main{EXE_SUFFIX}"));
    let stdout = run(&mut Command::new(built)).replace("\r\n", "\n");
    assert_eq!(stdout, expected_stdout(&source));
}

/// `lib.ad`には`main`がないので、調べることと、テストを実行することだけができる
#[test]
fn commands_for_library() {
    let dir = write_files(
        "commands_for_library",
        &[
            ("adelie.toml", ""),
            (
                "src/lib.ad",
                "pub fn double(x: i32) -> i32 { x * 2 }

#[test]
fn doubles() { assert_eq!(double(2), 4); }
",
            ),
            ("unused/lib.ad", "pub fn f() { let x = 1; }"),
            ("other.ad", "fn f() { }"),
            ("both/src/lib.ad", ""),
            ("both/src/main.ad", "fn main() { println!(\"main\"); }"),
            ("both/adelie.toml", ""),
        ],
    );
    succeed(&dir, &["check"]);
    succeed(&dir, &["check", "src/lib.ad"]);
    succeed(&dir, &["fmt", "--check"]);
    let stdout = succeed(&dir, &["test"]);
    assert!(stdout.contains("test doubles ... ok"), "{stdout}");
    let message = "error[E0111]: `main` function not found in `src/lib.ad`
  = help: it is the first file of a library: use `adelie check` or `adelie test` to check it
";
    fail(&dir, &["run"], message);
    fail(&dir, &["build", "src/lib.ad"], message);
    let message = "error[E0210]: the value of the variable `x` is never used";
    fail(&dir, &["check", "unused/lib.ad"], message);
    let message = "error[E0111]: `main` function not found in `other.ad`\n";
    let stderr = fail(&dir, &["check", "other.ad"], message);
    assert!(!stderr.contains("library"), "{stderr}");
    // `main.ad`があれば、それが最初のファイルになる
    assert_eq!(succeed(&dir.join("both"), &["run"]), "main\n");

    succeed(&dir, &["doc"]);
    let index = fs::read_to_string(dir.join(".target/doc/index.md")).unwrap();
    assert!(index.contains("\n# commands_for_library\n"), "{index}");
}

/// 使っているライブラリのテストは、実行しない
#[test]
fn tests_of_libraries() {
    let dir = write_files(
        "tests_of_libraries",
        &[
            ("adelie.toml", "[dependencies]\nA = { path = \"a\" }\n"),
            (
                "src/main.ad",
                "#[test]\nfn own() { assert_eq!(A::one(), 1); }\nfn main() { }",
            ),
            (
                "a/lib.ad",
                "pub fn one() -> i32 { 1 }\n#[test]\nfn theirs() { panic!(); }",
            ),
        ],
    );
    let stdout = succeed(&dir, &["test"]);
    assert_eq!(stdout, "test own ... ok\n\n1 passed; 0 failed\n");
    let output = adelie(&dir, &["test", "a/lib.ad"]);
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("test theirs ... FAILED"), "{stdout}");
}

/// `#[link]`の`.dll`は、それを書いたライブラリの、`adelie.toml`があるディレクトリから探す。
/// `adelie.toml`がない場合は、`lib.ad`があるディレクトリになる
#[test]
fn links_of_libraries() {
    let library = "#[link(name = \"Helper.dll\")]\nextern {}\npub fn name() -> string { Helper::Tool::Name() }";
    let dir = write_files(
        "links_of_libraries",
        &[
            (
                "app/adelie.toml",
                "[dependencies]\nA = { path = \"../a\" }\nB = { path = \"../b\" }\n",
            ),
            (
                "app/src/main.ad",
                "fn main() { println!(\"{A::name()} {B::name()}\"); }",
            ),
            ("a/adelie.toml", ""),
            ("a/src/lib.ad", library),
            (
                "b/lib.ad",
                "#[link(name = \"../a/Helper.dll\")]\nextern {}\npub fn name() -> string { Helper::Tool::Name() }",
            ),
            (
                "a/Helper.il",
                ".assembly extern System.Runtime {}
.assembly Helper {}
.class public Helper.Tool extends [System.Runtime]System.Object {
    .method public static string Name() { ldstr \"tool\" ret }
}",
            ),
        ],
    );
    let app = dir.join("app");
    let message = "error[E0706]: file not found: `Helper.dll`
 --> ../a/src/lib.ad:2:1
2 | extern {}
  | ^^^^^^^^
  = help: the path is relative to the directory of `../a/adelie.toml`
";
    fail(&app, &["check"], message);
    run(Command::new(ilasm())
        .args(["-QUIET", "-NOLOGO", "-DLL", "-OUTPUT=Helper.dll"])
        .arg("Helper.il")
        .current_dir(dir.join("a")));
    assert_eq!(succeed(&app, &["run"]), "tool tool\n");
    assert!(app.join(".target/debug/Helper.dll").exists());
}

/// 例外には、ライブラリの中の場所を表示する
#[test]
fn position_in_library() {
    let dir = write_files(
        "position_in_library",
        &[
            ("adelie.toml", "[dependencies]\nA = { path = \"a/\" }\n"),
            (
                "src/main.ad",
                "fn main() { println!(A::first(Vec::new())); }",
            ),
            (
                "a/lib.ad",
                "pub fn first(items: Vec<i32>) -> i32 {\n    items[0]\n}",
            ),
        ],
    );
    let output = adelie(&dir, &["run"]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success());
    assert!(stderr.contains("(a/lib.ad:2:10)"), "{stderr}");
}
