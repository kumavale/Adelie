//! コマンドラインの引数による動作を確認する

use std::env::consts::EXE_SUFFIX;
use std::fs;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};

const HELLO: &str = "fn main() { println!(\"hello\"); }";
const ERROR: &str = "fn main() { let a: i32 = \"x\"; }";
/// 引数と標準入力を表示して、引数の数で終了する
const ECHO: &str = r#"
fn main() {
    let args = std::env::args();
    for i in 1..<args.len() { println!("[{}]", args[i]); }
    println!(read_line!().unwrap_or("no input"));
    std::process::exit(args.len());
}"#;

/// 他のテストと分けた、空のディレクトリに`files`を書き込む。`files`は、パスと内容の並び
fn setup(name: &str, files: &[(&str, &str)]) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("cli")
        .join(name);
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    for (path, text) in files {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    dir
}

/// `adelie.toml`がないプログラムを`adelie run`で実行する時に、利用者の場所に書き込まないように、`dir`を使う
fn set_cache(command: &mut Command, dir: &Path) {
    fs::create_dir_all(dir).unwrap();
    command.envs(["TMP", "XDG_CACHE_HOME"].map(|name| (name, dir)));
}

fn command(dir: &Path, args: &[&str]) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_adelie"));
    command
        .args(args)
        .current_dir(dir)
        .env_remove("NO_COLOR")
        .stdin(Stdio::null());
    set_cache(
        &mut command,
        &Path::new(env!("CARGO_TARGET_TMPDIR")).join("cache"),
    );
    command
}

/// 名前に、コマンドのオプションの始まりや、空白、ILの引用符が入っているファイル
#[test]
fn special_file_names() {
    let names = ["-x", " space", "it's", "a' {} .assembly 'b"];
    let sources = names.map(|name| format!("{name}.ad"));
    let dir = setup(
        "special_file_names",
        &sources.each_ref().map(|name| (name.as_str(), HELLO)),
    );
    for name in names {
        let input = format!("./{name}.ad");
        let output = adelie(&dir, &["run", &input], 0);
        assert_eq!(text(&output.stdout), "hello\n");
        adelie(
            &dir,
            &[
                "build",
                "--emit",
                "dll",
                &input,
                &format!("--output={name}"),
            ],
            0,
        );
        let dll = Path::new(".").join(format!("{name}.dll"));
        let output = Command::new("dotnet")
            .arg(dll)
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(text(&output.stdout), "hello\n", "{output:?}");
    }
    adelie(&dir, &["build", "./it's.ad"], 0);
    let output = Command::new(dir.join(format!("it's{EXE_SUFFIX}")))
        .output()
        .unwrap();
    assert_eq!(text(&output.stdout), "hello\n", "{output:?}");
}

/// 関数を入れるクラスの名前は、プログラムで定義した型の名前と重ならない
#[test]
fn file_named_like_type() {
    let source = "
        trait shape { fn area(&self) -> i32 { 6 } }
        impl shape for point {}
        struct point { x: i32 }
        enum color { Red, Green }
        mod my { pub enum app { A, B } pub fn f() -> i32 { 7 } }
        fn main() {
            let add = |a: i32| a + my::f() + my::app::B as i32;
            println!(\"{} {} {}\", point { x: 1 }.area(), color::Green as i32, add(1));
        }";
    let names = ["shape", "point", "color", "my.app", "my", "crate", "Module"];
    let sources = names.map(|name| format!("{name}.ad"));
    let dir = setup(
        "file_named_like_type",
        &sources.each_ref().map(|name| (name.as_str(), source)),
    );
    for name in &sources {
        let output = adelie(&dir, &["run", name], 0);
        assert_eq!(text(&output.stdout), "6 1 9\n", "{name}");
    }
}

/// モジュール名や型引数を含めると、ILの名前の長さの上限を超えるもの
#[test]
fn long_names() {
    let name = "a".repeat(255);
    let begin = format!("pub mod {name} {{").repeat(5);
    let end = "}".repeat(5);
    let path = format!("{name}::").repeat(5);
    let wrapped = format!("{}i32{}", "Option<".repeat(200), ">".repeat(200));
    let source = format!(
        "{begin}
            pub fn f() -> i32 {{ let add = |a: i32| a + 1; add(0) }}
            pub struct S {{ pub x: i32 }}
            pub trait T {{ fn first(&self) -> i32 {{ 3 }} }}
            impl T for i32 {{}}
            impl T for {wrapped} {{}}
            pub trait U {{ fn second(&self) -> i32 {{ 4 }} }}
            impl U for i32 {{}}
            pub enum E {{ A, B }}
            pub enum F {{ A, B }}
        {end}
        use {path}{{f, S, T, U, E, F}};
        fn main() {{
            println!(\"{{}} {{}} {{}} {{}}\", f(), S {{ x: 2 }}.x, 0.first(), 0.second());
            println!(\"{{}} {{}}\", E::B as i32, F::B as i32);
            let x: {wrapped} = None;
            println!(x.first());
        }}"
    );
    let dir = setup("long_names", &[("a.ad", &source)]);
    let output = adelie(&dir, &["run", "a.ad"], 0);
    assert_eq!(text(&output.stdout), "1 2 3 4\n1 1\n3\n");
}

/// .NETのライブラリと同じ名前のプログラムは、.NETのライブラリが代わりに読み込まれて、実行できない
#[test]
fn file_named_like_library() {
    let names = [
        "System",
        "system.linq",
        "System.Runtime",
        "System.Private.CoreLib",
        "mscorlib",
    ];
    let sources = names.map(|name| format!("{name}.ad"));
    let dir = setup(
        "file_named_like_library",
        &sources.each_ref().map(|name| (name.as_str(), HELLO)),
    );
    for name in names {
        let input = format!("{name}.ad");
        let message = format!("the name `{name}` is used by a library of .NET: rename the file");
        for command in ["run", "build"] {
            check_error(&dir, &[command, &input], 1, &message);
        }
        adelie(&dir, &["build", "--emit", "il", &input], 0);
        adelie(&dir, &["build", "-o", "app", &input], 0);
    }
}

/// ファイルの名前を、使っているアセンブリの名前と間違えない
#[test]
fn assembly_in_file_name() {
    let name = "'[System.Windows.Forms]";
    let source = format!("{name}.ad");
    let dir = setup("assembly_in_file_name", &[(&source, HELLO)]);
    adelie(&dir, &["build", "--emit", "dll", &source], 0);
    let config = fs::read_to_string(dir.join(format!("{name}.runtimeconfig.json"))).unwrap();
    assert!(!config.contains("WindowsDesktop"), "{config}");
}

/// ソースやファイルの名前に入っている、端末を制御する文字は、そのまま表示しない
#[test]
fn control_characters() {
    let source = "fn main() { let a: i32 = \"\x1b]0;title\x07\x1b[2Jm\r\u{9b}\x7f\"; }";
    let dir = setup("control_characters", &[("main.ad", source)]);
    for color in ["always", "never"] {
        let output = adelie(&dir, &["check", "--color", color, "main.ad"], 1);
        let stderr = text(&output.stderr);
        assert!(stderr.contains("\"␛]0;title␇␛[2Jm␍\u{fffd}␡\""), "{stderr}");
        let is_color = |rest: &str| {
            let (code, _) = rest.split_once('m').unwrap();
            code.starts_with('[') && code[1..].bytes().all(|c| c.is_ascii_digit())
        };
        assert!(stderr.split('\x1b').skip(1).all(is_color), "{stderr:?}");
        assert!(!stderr.contains(['\r', '\x07', '\u{9b}']), "{stderr:?}");
    }
    check_error(&dir, &["check", "\x1b[2J.ad"], 1, "␛[2J.ad");
}

/// `status`は、期待する終了コード
#[track_caller]
fn adelie(dir: &Path, args: &[&str], status: i32) -> Output {
    let output = command(dir, args).output().unwrap();
    assert_eq!(output.status.code(), Some(status), "{output:?}");
    output
}

/// `adelie`が失敗することと、エラー出力に`expect`が含まれることを確認する
#[track_caller]
fn check_error(dir: &Path, args: &[&str], status: i32, expect: &str) {
    let output = adelie(dir, args, status);
    let stderr = text(&output.stderr);
    assert!(
        stderr.contains(expect),
        "`{expect}` is not found in:\n{stderr}"
    );
    assert!(output.stdout.is_empty(), "{output:?}");
}

/// 標準入力に`input`を渡して実行する
fn run_with_input(command: &mut Command) -> Output {
    let mut child = command
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child.stdin.take().unwrap().write_all(b"input\n").unwrap();
    child.wait_with_output().unwrap()
}

fn text(output: &[u8]) -> String {
    String::from_utf8_lossy(output).replace("\r\n", "\n")
}

/// `dir`にあるファイルとディレクトリの名前
fn files(dir: &Path) -> Vec<String> {
    let mut files = fs::read_dir(dir)
        .unwrap()
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .collect::<Vec<_>>();
    files.sort();
    files
}

#[test]
fn run() {
    let dir = setup("run", &[("main.ad", ECHO), ("error.ad", ERROR)]);
    let run = |args: &[&str]| run_with_input(&mut command(&dir, args));

    // 標準入出力と終了コードは、プログラムのものになる
    let output = run(&["run", "main.ad", "a b", "-q", "--help"]);
    assert_eq!(output.status.code(), Some(4), "{output:?}");
    assert_eq!(text(&output.stdout), "[a b]\n[-q]\n[--help]\ninput\n");
    assert_eq!(text(&output.stderr), " Compiling 'main.ad'\n");

    let output = run(&["-q", "run", "-o", "out/app.dll", "main.ad", "--", "a"]);
    assert_eq!(output.status.code(), Some(2), "{output:?}");
    assert_eq!(text(&output.stdout), "[a]\ninput\n");
    assert_eq!(text(&output.stderr), "");

    check_error(&dir, &["run", "error.ad"], 1, "error[E0301]");
}

/// 作ったプログラムはそのまま実行できて、コンパイラが出力するものは、全て`.target`の中に置かれる
#[test]
fn new_program() {
    let dir = setup("new_program", &[]);
    let output = adelie(&dir, &["new", "a/hello"], 0);
    assert_eq!(text(&output.stderr), "   Created 'a/hello'\n");
    let dir = dir.join("a/hello");
    assert_eq!(files(&dir), ["adelie.toml", "src"]);
    assert_eq!(files(&dir.join("src")), ["main.ad"]);
    let output = adelie(&dir, &["fmt", "--check", "-q"], 0);
    assert_eq!(text(&output.stderr), "");
    let output = adelie(&dir, &["run", "-q"], 0);
    assert_eq!(text(&output.stdout), "Hello, world!\n");
    assert_eq!(text(&output.stderr), "");
    adelie(&dir, &["build"], 0);
    adelie(&dir, &["doc"], 0);
    assert_eq!(files(&dir), [".target", "adelie.toml", "src"]);
    assert_eq!(files(&dir.join("src")), ["main.ad"]);
}

#[test]
fn new_library() {
    let dir = setup("new_library", &[]);
    let output = adelie(&dir, &["new", "--lib", "my_utils", "-q"], 0);
    assert_eq!(text(&output.stderr), "");
    let library = dir.join("my_utils");
    let created = ["adelie.toml", "src"];
    assert_eq!(files(&library), created);
    assert_eq!(files(&library.join("src")), ["lib.ad"]);
    adelie(&library, &["fmt", "--check"], 0);
    adelie(&library, &["check"], 0);
    let output = adelie(&library, &["test"], 0);
    assert!(text(&output.stdout).contains("1 passed"), "{output:?}");
    assert_eq!(files(&library), created);

    // 作ったプログラムから、作ったライブラリを使う
    adelie(&dir, &["new", "app"], 0);
    let app = dir.join("app");
    let mut manifest = fs::read_to_string(app.join("adelie.toml")).unwrap();
    manifest += "\"MyUtils\" = { path = \"../my_utils\" }\n";
    fs::write(app.join("adelie.toml"), manifest).unwrap();
    let source = "fn main() { println!(MyUtils::add(1, 2)); }";
    fs::write(app.join("src/main.ad"), source).unwrap();
    let output = adelie(&app, &["run"], 0);
    assert_eq!(text(&output.stdout), "3\n");
    assert_eq!(files(&library), created);
}

/// 同じ名前のファイルがある場合は、何も作らず、変えない
#[test]
fn new_does_not_overwrite() {
    for name in ["adelie.toml", "src/main.ad"] {
        let dir = setup("new_does_not_overwrite", &[(name, "old")]);
        let before = files(&dir);
        let expect = format!("{name}` already exists, so nothing was created");
        check_error(
            &dir,
            &["new", "."],
            1,
            &expect.replace('/', std::path::MAIN_SEPARATOR_STR),
        );
        assert_eq!(files(&dir), before);
        assert_eq!(fs::read_to_string(dir.join(name)).unwrap(), "old");
    }
    // 他のファイルがあるのはよい
    let dir = setup(
        "new_does_not_overwrite",
        &[("README.md", "old"), ("src/a.ad", "")],
    );
    check_error(&dir, &["new", "README.md"], 1, "error[E0902]: README.md");
    adelie(&dir, &["new", "."], 0);
    assert_eq!(files(&dir), ["README.md", "adelie.toml", "src"]);
    assert_eq!(files(&dir.join("src")), ["a.ad", "main.ad"]);
    check_error(&dir, &["new", ""], 2, "no directory is specified");
}

/// リンクが指している場所に、ファイルを作らない
#[test]
fn new_does_not_follow_links() {
    let dir = setup("new_does_not_follow_links", &[("outside/a.txt", "")]);
    let program = dir.join("program");
    fs::create_dir(&program).unwrap();
    link_dir(&dir.join("outside"), &program.join("src"));
    check_error(
        &program,
        &["new", "."],
        1,
        "src` is a link, so nothing was created",
    );
    assert_eq!(files(&program), ["src"]);
    assert_eq!(files(&dir.join("outside")), ["a.txt"]);

    #[cfg(unix)]
    {
        let program = dir.join("dangling");
        fs::create_dir(&program).unwrap();
        std::os::unix::fs::symlink("missing", program.join("adelie.toml")).unwrap();
        check_error(&program, &["new", "."], 1, "adelie.toml` already exists");
        assert_eq!(files(&program), ["adelie.toml"]);
    }
}

/// ファイルを省略すると、`adelie.toml`に書いたファイルを使う
#[test]
fn omitted_file() {
    let source = format!("{ECHO}\n#[test] fn a() {{}} #[test] fn b() {{}}");
    let files = [
        ("adelie.toml", "[package]\nmain = \"app.ad\""),
        ("app.ad", &source),
    ];
    let dir = setup("omitted_file", &files);
    let run = |args: &[&str]| run_with_input(&mut command(&dir, args));
    let output = run(&["run", "-q"]);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert_eq!(text(&output.stdout), "input\n");
    let output = run(&["run", "--", "a", "--", "-q"]);
    assert_eq!(output.status.code(), Some(4), "{output:?}");
    assert_eq!(text(&output.stdout), "[a]\n[--]\n[-q]\ninput\n");
    assert_eq!(text(&output.stderr), " Compiling 'app.ad'\n");
    let output = run(&["run", "--", "--"]);
    assert_eq!(text(&output.stdout), "[--]\ninput\n");

    let output = adelie(&dir, &["test"], 0);
    assert!(text(&output.stdout).contains("2 passed"), "{output:?}");
    let output = adelie(&dir, &["test", "--", "b"], 0);
    assert!(text(&output.stdout).contains("1 passed"), "{output:?}");
    adelie(&dir, &["build", "-o", "out/"], 0);
    adelie(&dir, &["check"], 0);
    adelie(&dir, &["doc"], 0);
    adelie(&dir, &["fmt"], 0);
    assert_ne!(fs::read_to_string(dir.join("app.ad")).unwrap(), source);

    fs::write(dir.join("adelie.toml"), "[package]\nmain = app.ad").unwrap();
    let error = "error[E0801]: expected a string, found `a`\n --> adelie.toml:2:8\n";
    for args in [["check", "-q"], ["fetch", "-q"], ["check", "app.ad"]] {
        check_error(&dir, &args, 1, error);
    }
    fs::write(dir.join("adelie.toml"), "").unwrap();
    for args in [["check"], ["run"], ["doc"], ["fmt"]] {
        let message = "error[E0902]: `src/main.ad` is not found: create it, or write the first file in `[package]` of `adelie.toml`, such as `main = \"app.ad\"`\n";
        check_error(&dir, &args, 1, message);
    }
    for name in ["main.ad", "lib.ad"] {
        fs::write(dir.join(name), HELLO).unwrap();
        let message = format!(
            "`src/main.ad` is not found: move the source files to `src`, or write `main = \"{name}\"` in `[package]` of `adelie.toml`\n"
        );
        check_error(&dir, &["check"], 1, &message);
        fs::remove_file(dir.join(name)).unwrap();
    }

    // 関係のないディレクトリでは、上にある`adelie.toml`を使わない
    for name in ["sub", "sub/src/a", "src2"] {
        let sub = dir.join(name);
        fs::create_dir_all(&sub).unwrap();
        let message = "error[E0901]: no file is specified, and `adelie.toml` is not found in the current directory\n";
        check_error(&sub, &["run"], 2, message);
        check_error(&sub, &["clean"], 2, message);
        let message = "error[E0902]: `adelie.toml` is not found\n";
        check_error(&sub, &["fetch"], 1, message);
    }
    check_error(
        &dir,
        &["fetch", "sub/main.ad"],
        1,
        "error[E0902]: `sub/adelie.toml` is not found\n",
    );
}

/// `src`と、その中のディレクトリでは、`src`の隣の`adelie.toml`を使う
#[test]
fn commands_in_sources() {
    let source = "mod a;\nfn main() { println!(a::number()); }\n#[test]\nfn test() {}\n";
    let dir = setup(
        "commands_in_sources",
        &[
            ("adelie.toml", ""),
            ("src/main.ad", source),
            (
                "src/a/mod.ad",
                "mod b;\npub fn number() -> i32 { b::number() }\n",
            ),
            ("src/a/b.ad", "pub fn number() -> i32 { 1 }\n"),
        ],
    );
    for (current, prefix) in [("src", "../"), ("src/a", "../../")] {
        let current = dir.join(current);
        let output = adelie(&current, &["run"], 0);
        assert_eq!(text(&output.stdout), "1\n");
        let expect = format!(" Compiling '{prefix}src/main.ad'\n");
        assert_eq!(text(&output.stderr), expect);
        let output = adelie(&current, &["test"], 0);
        assert!(text(&output.stdout).contains("1 passed"), "{output:?}");
        for command in ["build", "check", "doc", "fetch"] {
            adelie(&current, &[command, "-q"], 0);
        }
        adelie(&current, &["fmt", "--check"], 0);
        assert_eq!(
            files(&dir),
            [".target", "adelie.lock", "adelie.toml", "src"]
        );
        assert_eq!(
            files(&dir.join(".target")),
            [".gitignore", "debug", "doc", "release"]
        );
        let output = adelie(&current, &["clean"], 0);
        let expect = format!("   Removed '{prefix}.target'\n");
        assert_eq!(text(&output.stderr), expect);
        assert_eq!(files(&dir), ["adelie.lock", "adelie.toml", "src"]);
    }

    // 近い方を使う
    fs::write(dir.join("src/a/adelie.toml"), "[package]\nmain = \"b.ad\"").unwrap();
    let output = adelie(&dir.join("src/a"), &["check"], 1);
    assert!(text(&output.stderr).contains("'b.ad'"), "{output:?}");
}

/// ファイルを指定した場合は、同じディレクトリか、それが`src`の時は1つ上にある、`adelie.toml`を使う
#[test]
fn found_manifest() {
    let broken = "error[E0801]: unknown table `broken`\n";
    let dir = setup("found_manifest", &[("adelie.toml", "[broken]")]);
    for path in ["main.ad", "src/main.ad", "src/src/main.ad", "sub/main.ad"] {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, HELLO).unwrap();
    }
    for (current, input, is_found) in [
        ("", "main.ad", true),
        ("", "./main.ad", true),
        ("", "src/main.ad", true),
        ("", "./src//main.ad", true),
        ("", "sub/../src/main.ad", true),
        ("src", "main.ad", true),
        ("src", "./main.ad", true),
        ("sub", "../src/main.ad", true),
        ("src/src", "../main.ad", true),
        ("", "sub/main.ad", false),
        ("", "src/src/main.ad", false),
        ("src", "src/main.ad", false),
        ("src/src", "main.ad", false),
        ("sub", "main.ad", false),
    ] {
        let current = dir.join(current);
        if is_found {
            check_error(&current, &["check", input], 1, broken);
        } else {
            adelie(&current, &["check", input], 0);
        }
    }
    let path = dir.join("src/main.ad");
    check_error(
        &dir.join("sub"),
        &["check", path.to_str().unwrap()],
        1,
        broken,
    );
    // 近い方を使う
    fs::write(dir.join("src/adelie.toml"), "").unwrap();
    adelie(&dir, &["check", "src/main.ad"], 0);
}

/// `adelie.toml`がある場合は、その隣の`.target`に出力する
#[test]
fn target_directory() {
    let source = "mod sub;
#[test] fn a() {}
fn main() { println!(include_str!(\"../assets/a.txt\").trim() + sub::text()); }";
    let dir = setup(
        "target_directory",
        &[
            ("adelie.toml", ""),
            ("src/main.ad", source),
            (
                "src/sub.ad",
                "pub fn text() -> string { include_str!(\"../assets/b.txt\").trim() }",
            ),
            ("assets/a.txt", "a\n"),
            ("assets/b.txt", "b\n"),
        ],
    );
    let sources = ["adelie.toml", "assets", "src"];
    let all = [".target", "adelie.toml", "assets", "src"];
    adelie(&dir, &["check"], 0);
    adelie(&dir, &["test"], 0);
    assert_eq!(files(&dir), sources);

    let target = dir.join(".target");
    for (current, args, prefix) in [
        ("", &["build"][..], ""),
        ("", &["build", "src/main.ad"], ""),
        ("src", &["build", "main.ad"], "../"),
        ("src", &["build", "./main.ad"], "./../"),
        ("assets", &["build", "../src/main.ad"], "../"),
    ] {
        let _ = fs::remove_dir_all(&target);
        let output = adelie(&dir.join(current), args, 0);
        let exe = format!("main{EXE_SUFFIX}");
        let expect = format!("   Created '{prefix}.target/release/{exe}'\n");
        let stderr = text(&output.stderr);
        assert!(stderr.ends_with(&expect), "{stderr}");
        assert_eq!(files(&target), [".gitignore", "release"]);
        assert_eq!(files(&target.join("release")), [exe.as_str()]);
        let output = Command::new(target.join("release").join(exe)).output();
        assert_eq!(text(&output.unwrap().stdout), "ab\n");
    }
    let output = adelie(&dir, &["build", "-q"], 0);
    assert_eq!(text(&output.stderr), "");
    let output = adelie(&dir, &["build", "--emit", "il"], 0);
    let stderr = text(&output.stderr);
    let expect = "   Created '.target/release/main.il'\n";
    assert!(stderr.ends_with(expect), "{stderr}");

    // 利用者が変えたものは、そのままにする
    let ignored = fs::read_to_string(target.join(".gitignore")).unwrap();
    assert_eq!(ignored, "*\n");
    fs::write(target.join(".gitignore"), "a").unwrap();
    let output = adelie(&dir, &["run"], 0);
    assert_eq!(text(&output.stdout), "ab\n");
    assert_eq!(text(&output.stderr), " Compiling 'src/main.ad'\n");
    assert!(target.join("debug/main.dll").exists());
    let output = adelie(&dir, &["doc"], 0);
    let expect = "Documenting 'src/main.ad'\n   Created '.target/doc'\n";
    assert_eq!(text(&output.stderr), expect);
    assert!(target.join("doc/index.md").exists());
    let ignored = fs::read_to_string(target.join(".gitignore")).unwrap();
    assert_eq!(ignored, "a");
    assert_eq!(files(&dir), all);

    // `--output`で指定した場所が優先される
    fs::remove_dir_all(&target).unwrap();
    adelie(&dir, &["build", "-o", "a/"], 0);
    adelie(&dir, &["run", "-o", "b/"], 0);
    adelie(&dir, &["doc", "-o", "c"], 0);
    assert_eq!(files(&dir), ["a", "adelie.toml", "assets", "b", "c", "src"]);
}

/// `adelie.toml`がないプログラムを実行しても、ソースの隣には何も作らない
#[test]
fn run_without_manifest() {
    let long = "a".repeat(200) + ".ad";
    let sources = [
        ("main.ad", ECHO),
        ("sub/main.ad", HELLO),
        (long.as_str(), HELLO),
    ];
    let dir = setup("run_without_manifest", &sources);
    let cache = setup("run_without_manifest_cache", &[]);
    let adelie = |dir: &Path, args: &[&str]| {
        let mut command = command(dir, args);
        set_cache(&mut command, &cache);
        let output = command.output().unwrap();
        assert!(matches!(output.status.code(), Some(0 | 1)), "{output:?}");
        (text(&output.stdout), text(&output.stderr))
    };
    let runs = cache.join("adelie/run");
    adelie(&dir, &["run", "main.ad"]);
    let first = files(&runs);
    assert!(
        first.len() == 1 && first[0].starts_with("main-"),
        "{first:?}"
    );
    assert!(runs.join(&first[0]).join("main.dll").exists());
    // 別のディレクトリから実行しても、同じ場所を使う
    adelie(&dir.join("sub"), &["run", "../main.ad"]);
    adelie(&dir, &["run", dir.join("main.ad").to_str().unwrap()]);
    assert_eq!(files(&runs), first);
    assert_eq!(adelie(&dir, &["run", "sub/main.ad"]).0, "hello\n");
    assert_eq!(adelie(&dir, &["run", &long]).0, "hello\n");
    assert_eq!(files(&runs).len(), 3);
    assert_eq!(files(&dir), [long.as_str(), "main.ad", "sub"]);
    assert_eq!(files(&dir.join("sub")), ["main.ad"]);

    // ソースを消した後も、作ったものを削除できる
    fs::remove_file(dir.join("main.ad")).unwrap();
    let (_, stderr) = adelie(&dir, &["clean", "main.ad"]);
    assert!(stderr.starts_with("   Removed '"), "{stderr}");
    assert!(!runs.join(&first[0]).exists());
    assert_eq!(files(&runs).len(), 2);
    assert_eq!(adelie(&dir, &["clean", "main.ad"]).1, "");
    assert_eq!(adelie(&dir, &["clean", "--cache", "-q"]).1, "");
    assert!(!runs.exists());
    assert_eq!(adelie(&dir, &["clean", "--cache"]).1, "");

    // エディタで開くために書き込んだものも削除する。知らないものは残す
    for name in ["run/a", "library/std/vec.ad", "other"] {
        let path = cache.join("adelie").join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, "").unwrap();
    }
    let (_, stderr) = adelie(&dir, &["clean", "--cache"]);
    let removed = stderr.lines().map(|line| {
        let path = line.trim().strip_prefix("Removed '").unwrap();
        let path = path.strip_suffix('\'').unwrap().replace('\\', "/");
        path.rsplit('/').next().unwrap().to_string()
    });
    assert_eq!(removed.collect::<Vec<_>>(), ["run", "library"]);
    assert_eq!(files(&cache.join("adelie")), ["other"]);
    assert_eq!(files(&dir), [long.as_str(), "sub"]);
}

#[test]
fn clean() {
    let dir = setup("clean", &[("adelie.toml", ""), ("src/main.ad", ECHO)]);
    for (current, args, path) in [
        ("", &["clean"][..], ".target"),
        ("", &["clean", "src/main.ad"], ".target"),
        ("src", &["clean", "main.ad"], "../.target"),
    ] {
        adelie(&dir, &["build"], 0);
        adelie(&dir, &["build", "-o", "out/"], 0);
        let output = adelie(&dir.join(current), args, 0);
        assert_eq!(text(&output.stderr), format!("   Removed '{path}'\n"));
        assert_eq!(files(&dir), ["adelie.toml", "out", "src"]);
        let output = adelie(&dir.join(current), args, 0);
        assert_eq!(text(&output.stderr), "");
    }

    // Windowsでは、実行中のプログラムは削除できない
    let mut child = command(&dir, &["-q", "run", "--", "a"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut line = [0; 3];
    child
        .stdout
        .as_mut()
        .unwrap()
        .read_exact(&mut line)
        .unwrap();
    if cfg!(windows) {
        let expect = "\nthe program may still be running\n";
        check_error(&dir, &["clean"], 1, expect);
    } else {
        adelie(&dir, &["clean"], 0);
    }
    child.stdin.take().unwrap().write_all(b"\n").unwrap();
    assert_eq!(child.wait().unwrap().code(), Some(2));
    adelie(&dir, &["clean"], 0);
    assert_eq!(files(&dir), ["adelie.toml", "out", "src"]);
}

/// 他の人が書いたプログラムに入っているリンクを通して、関係のない場所に書き込んだり、そこのファイルを削除したりしない
#[test]
fn links_in_target() {
    let outside = setup("links_in_target_outside", &[("a/b.txt", "text")]);
    let dir = setup(
        "links_in_target",
        &[("adelie.toml", ""), ("src/main.ad", HELLO), ("a.ad", HELLO)],
    );
    let check_outside = || {
        assert_eq!(files(&outside), ["a"]);
        assert_eq!(files(&outside.join("a")), ["b.txt"]);
    };
    let remove_link = |link: &Path| {
        fs::remove_dir(link)
            .or_else(|_| fs::remove_file(link))
            .unwrap();
    };
    link_dir(&outside, &dir.join(".target"));
    let message = "error[E0904]: `.target` is a link, which can point outside the directory of the program: delete it, or specify another place with `--output`\n";
    for command in ["build", "run", "doc"] {
        check_error(&dir, &[command], 1, message);
    }
    check_outside();
    let output = adelie(&dir, &["clean"], 0);
    assert_eq!(text(&output.stderr), "   Removed '.target'\n");
    assert!(fs::symlink_metadata(dir.join(".target")).is_err());
    check_outside();

    fs::create_dir(dir.join(".target")).unwrap();
    for (command, name) in [("build", "release"), ("run", "debug"), ("doc", "doc")] {
        link_dir(&outside, &dir.join(".target").join(name));
        let message = format!("error[E0904]: `.target/{name}` is a link");
        check_error(&dir, &[command], 1, &message);
    }
    check_outside();
    adelie(&dir, &["clean"], 0);
    assert!(!dir.join(".target").exists());
    check_outside();

    // `adelie.toml`がない場合に、`adelie doc`が書き込む場所
    let flat = setup(
        "links_in_target_flat",
        &[("main.ad", "pub mod a { pub fn f() {} }\nfn main() {}")],
    );
    link_dir(&outside, &flat.join("doc"));
    check_error(
        &flat,
        &["doc", "main.ad"],
        1,
        "error[E0904]: `doc` is a link",
    );
    remove_link(&flat.join("doc"));
    fs::create_dir(flat.join("doc")).unwrap();
    link_dir(&outside, &flat.join("doc/a"));
    check_outside();

    // 利用者が指定した場所の場合は、リンクでもよい
    link_dir(&outside, &dir.join("out"));
    adelie(&dir, &["build", "--emit", "il", "-o", "out/"], 0);
    assert_eq!(files(&outside), ["a", "main.il"]);
}

#[test]
fn output() {
    let dir = setup("output", &[("main.ad", HELLO)]);
    let check = |output: &str, out_dir: &str, name: &str| {
        // 途中で作るファイルは残さない
        let temp_dir = dir.join("temp");
        fs::create_dir_all(&temp_dir).unwrap();
        let result = command(&dir, &["build", "main.ad", "-o", output])
            .envs(["TMP", "TMPDIR"].map(|name| (name, &temp_dir)))
            .output()
            .unwrap();
        assert!(result.status.success(), "{result:?}");
        fs::remove_dir(temp_dir).unwrap();

        assert_eq!(files(&dir.join(out_dir)), [format!("{name}{EXE_SUFFIX}")]);
        let output = Command::new(dir.join(out_dir).join(format!("{name}{EXE_SUFFIX}")))
            .output()
            .unwrap();
        assert_eq!(text(&output.stdout), "hello\n", "{output:?}");
    };
    check("new dir/a/my.app", "new dir/a", "my.app");
    check(
        &format!("new dir/b/my.app{EXE_SUFFIX}"),
        "new dir/b",
        "my.app",
    );
    // 最後に区切りがあるか、既にあるディレクトリの場合は、ファイルの名前は変わらない
    check("b/", "b", "main");
    fs::create_dir(dir.join("c")).unwrap();
    check("c", "c", "main");
    check(dir.join("d/app").to_str().unwrap(), "d", "app");
    assert_eq!(files(&dir), ["b", "c", "d", "main.ad", "new dir"]);
}

/// 作ったものに入るソースのパスは、コンパイルした場所やパスの書き方によって変わらない。
/// 利用者の名前などが入った、絶対パスも入らない
#[test]
fn recorded_paths() {
    let dir = setup(
        "recorded_paths",
        &[
            (
                "app/adelie.toml",
                "[dependencies]\nUtils = { path = \"../utils\" }\n",
            ),
            (
                "app/src/main.ad",
                "mod a;\nfn main() {\n    a::show();\n    println!(Utils::first(Vec::new()));\n}\n",
            ),
            ("app/src/a.ad", "pub fn show() { dbg!(1); }\n"),
            ("utils/adelie.toml", ""),
            (
                "utils/src/lib.ad",
                "pub fn first(items: Vec<i32>) -> i32 {\n    items[0]\n}\n",
            ),
            ("single/main.ad", "mod b;\nfn main() { b::f(); }\n"),
            ("single/b.ad", "pub fn f() { panic!(\"b\"); }\n"),
        ],
    );
    let absolute = |path: &str| dir.join(path).to_str().unwrap().to_string();
    let app = [
        "[src/a.ad:1:17] 1 = 1\n",
        " (../utils/src/lib.ad:2:10)\n",
        " in ../utils/src/lib.ad:line 2\n",
        " in src/main.ad:line 4\n",
    ];
    let single = ["panicked at 'b', b.ad:1:14\n"];
    for (main, output, cases, expect) in [
        (
            "app/src/main.ad",
            "app/.target/release",
            &[
                ("app", "src/main.ad"),
                ("app/src", "main.ad"),
                ("app/src", ""),
            ][..],
            &app[..],
        ),
        (
            "single/main.ad",
            "single",
            &[("single", "main.ad"), ("app/src", "../../single/main.ad")],
            &single,
        ),
    ] {
        let exe = dir.join(output).join(format!("main{EXE_SUFFIX}"));
        let absolute = absolute(main);
        let cases = cases.iter().copied().chain([("", main), ("", &*absolute)]);
        let mut built = vec![];
        for (current, input) in cases {
            let _ = fs::remove_file(&exe);
            let inputs = [input].into_iter().filter(|input| !input.is_empty());
            let args = ["build"].into_iter().chain(inputs).collect::<Vec<_>>();
            adelie(&dir.join(current), &args, 0);
            built.push(fs::read(&exe).unwrap());
        }
        for other in &built[1..] {
            assert!(*other == built[0], "{main}");
        }
        let stderr = Command::new(&exe).output().unwrap().stderr;
        let stderr = text(&stderr);
        for expect in expect {
            assert!(stderr.contains(expect), "`{expect}` is not in:\n{stderr}");
        }
        assert!(!stderr.contains("recorded_paths"), "{stderr}");
    }
}

/// 実行ファイルだけで、`dotnet`コマンドを使わずに実行できる
#[test]
fn executable() {
    let dir = setup("executable", &[("main.ad", ECHO)]);
    let name = format!("日本語 app{EXE_SUFFIX}");
    adelie(&dir, &["build", "main.ad", "-o", "a/日本語 app"], 0);
    let check = |path: &Path| {
        let output = run_with_input(Command::new(path).args(["x y", "--help"]).current_dir(&dir));
        assert_eq!(output.status.code(), Some(3), "{output:?}");
        assert_eq!(text(&output.stdout), "[x y]\n[--help]\ninput\n");
    };
    check(&dir.join("a").join(&name));

    // 別の場所に移動しても、名前を変えても実行できる。そこにある他のファイルの影響は受けない
    fs::create_dir(dir.join("b")).unwrap();
    for file in [
        "日本語 app.dll",
        "日本語 app.deps.json",
        "日本語 app.runtimeconfig.json",
        "adelie_std.dll",
        "System.Console.dll",
    ] {
        fs::write(dir.join("b").join(file), "broken").unwrap();
    }
    for new_name in [&name, &format!("renamed{EXE_SUFFIX}")] {
        let path = dir.join("b").join(new_name);
        fs::rename(dir.join("a").join(&name), &path).unwrap();
        check(&path);
        fs::rename(&path, dir.join("a").join(&name)).unwrap();
    }

    // 内容が変わらない場合は、書き換えない
    let modified = || {
        fs::metadata(dir.join("a").join(&name))
            .unwrap()
            .modified()
            .unwrap()
    };
    let before = modified();
    adelie(&dir, &["build", "main.ad", "-o", "a/日本語 app"], 0);
    assert_eq!(modified(), before);
}

/// 例外の表示に、ソースの行番号が出る。`.dll`と実行ファイルの他に、必要なファイルはない
#[test]
fn stack_trace() {
    let read =
        "pub fn read(path: string) -> string {\n    System::IO::File::ReadAllText(path)\n}\n";
    let main = "mod sub;\n\nfn main() {\n    println!(\"start\");\n    let text = sub::read(\"missing\");\n    println!(text);\n}\n";
    let dir = setup("stack_trace", &[("main.ad", main), ("sub.ad", read)]);
    adelie(&dir, &["build", "main.ad", "-o", "exe/app"], 0);
    adelie(
        &dir,
        &["build", "--emit", "dll", "main.ad", "-o", "dll/app"],
        0,
    );
    for name in ["main.ad", "sub.ad"] {
        fs::remove_file(dir.join(name)).unwrap();
    }
    let mut dll = Command::new("dotnet");
    dll.arg("dll/app.dll");
    let exe = Command::new(dir.join(format!("exe/app{EXE_SUFFIX}")));
    for mut command in [dll, exe] {
        let output = command.current_dir(&dir).output().unwrap();
        let stderr = text(&output.stderr);
        let lines = stderr.lines().map(str::trim);
        let lines = lines.filter(|line| line.contains(".ad:line"));
        assert_eq!(
            lines.collect::<Vec<_>>(),
            [
                "at crate.sub.read(String path) in sub.ad:line 2",
                "at crate.main() in main.ad:line 5",
            ],
            "{stderr}"
        );
    }
    // コンパイルした場所は、他の人には関係がないので、含めない
    let dll = fs::read(dir.join("dll/app.dll")).unwrap();
    let dir_name = dir.file_name().unwrap().to_str().unwrap();
    for path in [dir_name, "adelie-"] {
        let mut parts = dll.windows(path.len());
        assert!(!parts.any(|part| part == path.as_bytes()), "{path}");
    }
}

#[test]
fn emit_dll() {
    let dir = setup("emit_dll", &[("main.ad", HELLO), ("sub.ad", HELLO)]);
    let expect = [
        "adelie_std.dll",
        "app.deps.json",
        "app.dll",
        "app.il",
        "app.runtimeconfig.json",
    ];
    for (out_dir, output) in [("a", "a/app"), ("b", "b/app.dll")] {
        adelie(
            &dir,
            &["build", "--emit", "dll", "main.ad", "-o", output],
            0,
        );
        assert_eq!(files(&dir.join(out_dir)), expect);
        let output = Command::new("dotnet")
            .arg(format!("{out_dir}/app.dll"))
            .current_dir(&dir)
            .output()
            .unwrap();
        assert_eq!(text(&output.stdout), "hello\n", "{output:?}");
    }
    // 出力する場所によって、内容が変わらない
    for name in ["adelie_std.dll", "app.dll"] {
        assert!(
            fs::read(dir.join("a").join(name)).unwrap()
                == fs::read(dir.join("b").join(name)).unwrap(),
            "{name}"
        );
    }

    // Adelieで作った`.dll`を使う場合
    fs::write(
        dir.join("main.ad"),
        "#[link(name=\"b/app.dll\")] extern {} fn main() { println!(\"linked\"); }",
    )
    .unwrap();
    adelie(&dir, &["build", "--emit=dll", "main.ad", "-o", "c/"], 0);
    assert_eq!(
        files(&dir.join("c")),
        [
            "adelie_std.dll",
            "app.dll",
            "main.deps.json",
            "main.dll",
            "main.il",
            "main.runtimeconfig.json"
        ]
    );
    adelie(&dir, &["build", "main.ad", "-o", "d/"], 0);
    let output = Command::new(dir.join("d").join(format!("main{EXE_SUFFIX}")))
        .output()
        .unwrap();
    assert_eq!(text(&output.stdout), "linked\n", "{output:?}");
    // 指定した`.dll`は、実行ファイルに埋め込まずに、隣にコピーする
    assert_eq!(
        files(&dir.join("d")),
        ["app.dll".to_string(), format!("main{EXE_SUFFIX}")]
    );
    assert!(fs::read(dir.join("d/app.dll")).unwrap() == fs::read(dir.join("b/app.dll")).unwrap());
}

#[test]
fn check() {
    let dir = setup("check", &[("main.ad", HELLO), ("error.ad", ERROR)]);
    let output = adelie(&dir, &["check", "main.ad"], 0);
    assert_eq!(text(&output.stderr), "  Checking 'main.ad'\n");
    check_error(
        &dir,
        &["check", "error.ad"],
        1,
        "error: could not compile due to 1 previous error\n",
    );
    assert_eq!(files(&dir), ["error.ad", "main.ad"]);
}

/// `adelie test`の標準出力
#[track_caller]
fn test_results(dir: &Path, args: &[&str], status: i32) -> String {
    let output = adelie(dir, &[&["test", "-q"], args].concat(), status);
    assert_eq!(text(&output.stderr), "");
    text(&output.stdout)
}

#[test]
fn test_passes() {
    let source = "
        mod shape;
        fn twice(n: i32) -> i32 { n * 2 }
        #[test] fn returns_unit() { assert_eq!(twice(2), 4); }
        #[test] fn returns_result() -> Result<(), string> { Ok(()) }
        #[test(panics = \"is 3\")] fn panics() { panic!(\"the value is {}\", 3); }
        #[test]
        mod tests {
            use super::twice;
            struct Point { x: i32 }
            // `main`という名前でもよい。標準出力は表示しない
            #[test] fn main() { println!(\"hidden\"); assert_eq!(Point { x: 1 }.x, 1); }
            mod inner { #[test] fn twice() { assert_eq!(super::twice(3), 6); } }
        }
        #[test] mod others;";
    let dir = setup(
        "test_passes",
        &[
            // `main`はなくてもよい
            ("lib.ad", source),
            ("shape.ad", "#[test] fn is_shape() {}"),
            (
                "others.ad",
                "#[test] fn read() { assert_eq!(read_line!(), None); }",
            ),
        ],
    );
    let tests = [
        "shape::is_shape",
        "returns_unit",
        "returns_result",
        "panics",
        "tests::main",
        "tests::inner::twice",
        "others::read",
    ];
    let lines = tests.map(|name| format!("test {name} ... ok\n")).concat();
    let expect = format!("{lines}\n7 passed; 0 failed\n");
    assert_eq!(test_results(&dir, &["lib.ad"], 0), expect);
    assert_eq!(
        test_results(&dir, &["lib.ad", "inner::t"], 0),
        "test tests::inner::twice ... ok\n\n1 passed; 0 failed; 6 filtered out\n"
    );
    check_error(
        &dir,
        &["test", "lib.ad", "missing"],
        1,
        "error[E0906]: no test has a name that contains `missing`\n",
    );
    assert_eq!(files(&dir), ["lib.ad", "others.ad", "shape.ad"]);

    // `main`は実行しない
    fs::write(dir.join("main.ad"), HELLO).unwrap();
    let output = adelie(&dir, &["test", "main.ad", "--color=never"], 0);
    assert_eq!(text(&output.stdout), "\n0 passed; 0 failed\n");
    assert_eq!(
        text(&output.stderr),
        " Compiling 'main.ad'\nwarning[E0906]: no function in `main.ad` has `#[test]`\n"
    );
}

#[test]
fn test_fails() {
    let source = "#[test] fn asserts() { println!(\"a\"); eprint!(\"b\"); assert!(1 == 2); }
#[test] fn returns_error() -> Result<(), string> { print!(\"c\"); Err(\"no file\") }
#[test] fn exits() { std::process::exit(0); }
#[test(panics = \"big\")] fn other_panic() { panic!(\"small\"); }
#[test(panics = \"big\")] fn no_panic() { eprintln!(\"big\"); }
#[test(panics = \"big\")] fn no_panic_but_error() -> Result<(), string> { Err(\"big\") }
#[test] fn passes() {}
";
    let dir = setup("test_fails", &[("main.ad", source)]);
    let results = test_results(&dir, &["main.ad"], 1);
    let expect = "test asserts ... FAILED
test returns_error ... FAILED
test exits ... FAILED
test other_panic ... FAILED
test no_panic ... FAILED
test no_panic_but_error ... FAILED
test passes ... ok

---- asserts ----
a
bpanicked at 'assertion failed: 1 == 2', main.ad:1:53

---- returns_error ----
c
error: no file

---- exits ----
the test ended the program with the exit code 0 before it was finished

---- other_panic ----
panicked at 'small', main.ad:4:44
the message of the panic does not contain `big`

---- no_panic ----
big
the test did not panic, but it is expected to panic with `big`

---- no_panic_but_error ----
error: big
the test did not panic, but it is expected to panic with `big`

1 passed; 6 failed
";
    assert_eq!(results, expect);
    let output = adelie(&dir, &["test", "--color=always", "main.ad", "passes"], 0);
    assert!(text(&output.stdout).contains("test passes ... \x1b[32mok\x1b[0m\n"));
}

#[test]
fn test_example() {
    let examples = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples");
    for (name, count) in [
        ("brainfuck", 4),
        ("calculator", 2),
        ("life", 2),
        ("maze", 1),
        ("word_count", 1),
    ] {
        let results = test_results(&examples.join(name), &[], 0);
        let expect = format!("\n{count} passed; 0 failed\n");
        assert!(results.ends_with(&expect), "{results}");
    }
}

/// `build`と`run`では、テストをプログラムに含めない
#[test]
fn build_without_tests() {
    let source = "#[test] fn twice() {}
        fn main() { println!(\"hello\"); }
        #[test] mod tests { fn main() { not_found(); } }";
    let files = [("adelie.toml", ""), ("main.ad", source)];
    let dir = setup("build_without_tests", &files);
    let output = adelie(&dir, &["run", "main.ad"], 0);
    assert_eq!(text(&output.stdout), "hello\n");
    let il = fs::read_to_string(dir.join(".target/debug/main.il")).unwrap();
    assert!(!il.contains("twice") && !il.contains("tests"));
}

#[test]
fn emit_il() {
    let dir = setup("emit_il", &[("main.ad", HELLO)]);
    let emit = |args: &[&str]| {
        // ilasmがなくても出力できる
        let output = command(&dir, args)
            .env("ADELIE_ILASM", "missing")
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
    };
    emit(&["build", "--emit", "il", "main.ad"]);
    emit(&["build", "--emit=il", "--output=app.il", "main.ad"]);
    assert_eq!(files(&dir), ["app.il", "main.ad", "main.il"]);
    assert!(
        fs::read_to_string(dir.join("app.il"))
            .unwrap()
            .starts_with(".assembly 'app'")
    );
}

/// ilasmがなければ、インストールする手順を表示する
#[test]
fn missing_ilasm() {
    let dir = setup("missing_ilasm", &[("main.ad", HELLO)]);
    for args in [["build", "main.ad"], ["run", "main.ad"]] {
        let output = command(&dir, &args)
            // 空の場合は、設定していないのと同じ
            .env("ADELIE_ILASM", "")
            .env("NUGET_PACKAGES", dir.join("packages"))
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(1), "{output:?}");
        let stderr = text(&output.stderr);
        assert!(
            stderr.contains("error[E0903]: ilasm, the IL assembler of .NET, is not installed\n"),
            "{stderr}"
        );
        assert!(
            stderr.contains("\n    dotnet add ilasm package runtime."),
            "{stderr}"
        );
        assert_eq!(files(&dir), ["main.ad"]);
    }
}

/// 出力するディレクトリに元からあるファイルは、コンパイルしたプログラムに影響しない
#[test]
fn existing_files() {
    let sources = [("adelie.toml", ""), ("main.ad", HELLO)];
    let dir = setup("existing_files", &sources);
    let run = || adelie(&dir, &["run", "main.ad"], 0);
    run();
    let output = dir.join(".target/debug");
    let names = files(&output);
    assert!(names.contains(&"main.dll".to_string()), "{names:?}");
    for name in names {
        fs::write(output.join(name), "broken").unwrap();
    }
    // 一覧にないアセンブリは読み込まない。`;`は、アセンブリの場所の区切りとして扱われる
    fs::write(output.join("System.Console.dll"), "broken").unwrap();
    fs::write(output.join("a;b.dll"), "broken").unwrap();
    assert_eq!(text(&run().stdout), "hello\n");

    let name = "main.runtimeconfig.dev.json";
    fs::create_dir(dir.join(".target/release")).unwrap();
    for (command, name) in [
        ("run", format!(".target/debug/{name}")),
        ("build", format!(".target/release/{name}")),
    ] {
        fs::write(dir.join(&name), "{}").unwrap();
        let message =
            format!("error[E0904]: `{name}` changes how .NET runs the program: delete it");
        check_error(&dir, &[command, "main.ad"], 1, &message);
    }
}

/// 同じディレクトリで、同時にコンパイルできる。実行中のプログラムも、内容が変わらなければコンパイルできる
#[test]
fn at_the_same_time() {
    let names = ["a", "b", "c", "d"].map(|name| format!("{name}.ad"));
    let dir = setup(
        "at_the_same_time",
        &names.each_ref().map(|name| (name.as_str(), ECHO)),
    );
    fs::write(dir.join("adelie.toml"), "").unwrap();
    let start = |name: &str| {
        command(&dir, &["-q", "run", name])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap()
    };
    // 最後の行を読むまで、どのプログラムも終了しない
    let children = [&names, &names].map(|names| names.each_ref().map(|name| start(name)));
    for mut child in children.into_iter().flatten() {
        child.stdin.take().unwrap().write_all(b"input\n").unwrap();
        let output = child.wait_with_output().unwrap();
        assert_eq!(output.status.code(), Some(1), "{output:?}");
        assert_eq!(text(&output.stdout), "input\n", "{output:?}");
    }
}

/// 対応していない古い.NET SDKが、`PATH`の先頭にあっても使わない
#[test]
fn old_sdk() {
    let source = "use System::Environment; fn main() { println!(Environment::get_Version().get_Major() >= 10); }";
    let dir = setup("old_sdk", &[("main.ad", source)]);
    let root = dir.join("dotnet");
    let apphost = root.join("sdk/9.0.100/AppHostTemplate");
    fs::create_dir_all(root.join("packs/Microsoft.NETCore.App.Ref/9.0.0/ref/net9.0")).unwrap();
    fs::create_dir_all(&apphost).unwrap();
    fs::write(apphost.join(format!("apphost{EXE_SUFFIX}")), "").unwrap();
    fs::write(root.join(format!("dotnet{EXE_SUFFIX}")), "").unwrap();
    let path = std::env::var_os("PATH").unwrap();
    let path = std::env::join_paths([root].into_iter().chain(std::env::split_paths(&path)));
    let output = command(&dir, &["build", "main.ad"])
        .env("PATH", path.unwrap())
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let output = Command::new(dir.join(format!("main{EXE_SUFFIX}")))
        .output()
        .unwrap();
    assert_eq!(text(&output.stdout), "True\n", "{output:?}");
}

/// 環境変数に相対パスがあっても、コンパイルするプログラムと一緒に置かれた、偽物のコマンドを実行しない
#[test]
fn fake_commands() {
    let dir = setup("fake_commands", &[("main.ad", HELLO)]);
    let fake = Path::new(env!("CARGO_BIN_EXE_adelie"));
    fs::copy(fake, dir.join(format!("dotnet{EXE_SUFFIX}"))).unwrap();
    let path = std::env::var_os("PATH").unwrap();
    let path = std::env::join_paths([".".into()].into_iter().chain(std::env::split_paths(&path)));
    let output = command(&dir, &["run", "main.ad"])
        .env("PATH", path.unwrap())
        .output()
        .unwrap();
    assert_eq!(text(&output.stdout), "hello\n", "{output:?}");

    let build = |packages: &str| {
        let output = command(&dir, &["build", "main.ad"])
            .env_remove("ADELIE_ILASM")
            .env("NUGET_PACKAGES", packages)
            .envs(["HOME", "USERPROFILE"].map(|name| (name, dir.join("home"))))
            .output()
            .unwrap();
        text(&output.stderr)
    };
    let message = build("packages");
    let (_, package) = message.split_once("dotnet add ilasm package ").unwrap();
    let package = package.lines().next().unwrap();
    let id = package.strip_prefix("runtime.").unwrap();
    let rid = id.strip_suffix(".Microsoft.NETCore.ILAsm").unwrap();
    for packages in ["packages", "."] {
        let native = dir
            .join(packages)
            .join(package.to_lowercase())
            .join("99.0.0/runtimes")
            .join(rid)
            .join("native");
        fs::create_dir_all(&native).unwrap();
        fs::copy(fake, native.join(format!("ilasm{EXE_SUFFIX}"))).unwrap();
        assert_eq!(build(packages), message);
    }
    assert_eq!(build(""), message);

    let output = command(&dir, &["build", "main.ad"])
        .env("ADELIE_ILASM", dir.join("missing"))
        .output()
        .unwrap();
    let stderr = text(&output.stderr);
    assert!(
        stderr.contains("error[E0903]: failed to run ilasm `"),
        "{stderr}"
    );
    assert!(
        stderr.contains("the environment variable `ADELIE_ILASM` specifies its path\n"),
        "{stderr}"
    );
}

/// コンパイルに使うファイルを、出力するファイルで上書きしない
#[test]
fn overwriting() {
    let linking = |name: &str| format!("#[link(name=\"{name}.dll\")] extern {{}} {HELLO}");
    let dir = setup(
        "overwriting",
        &[
            ("main.il", HELLO),
            ("lib.ad", HELLO),
            ("Adelie_Std.ad", HELLO),
            ("a.ad", &linking("lib")),
        ],
    );
    check_error(
        &dir,
        &["build", "main.il", "--emit", "dll"],
        1,
        "the output file `main.il` would overwrite the source file",
    );
    check_error(
        &dir,
        &["build", "main.il", "--emit", "il"],
        1,
        "the output file `main.il` would overwrite the source file",
    );
    assert_eq!(files(&dir), ["Adelie_Std.ad", "a.ad", "lib.ad", "main.il"]);
    adelie(
        &dir,
        &["build", "main.il", "-o", "out/", "--emit", "dll"],
        0,
    );
    adelie(&dir, &["build", "main.il"], 0);
    assert_eq!(fs::read_to_string(dir.join("main.il")).unwrap(), HELLO);

    check_error(
        &dir,
        &["build", "Adelie_Std.ad"],
        1,
        "the name `adelie_std` is used by the compiler",
    );
    adelie(&dir, &["build", "Adelie_Std.ad", "-o", "std"], 0);

    adelie(&dir, &["build", "lib.ad", "--emit", "dll"], 0);
    let lib = fs::read(dir.join("lib.dll")).unwrap();
    for (output, emit) in [
        ("lib.dll", "dll"),
        ("out/Lib.dll", "dll"),
        ("lib", "exe"),
        ("out/Lib", "exe"),
    ] {
        let args = ["build", "a.ad", "-o", output, "--emit", emit];
        check_error(
            &dir,
            &args,
            1,
            "the output file has the same name as the linked file `lib.dll`",
        );
    }
    assert!(fs::read(dir.join("lib.dll")).unwrap() == lib);

    // 名前が同じ、別の`.dll`
    fs::write(dir.join("echo.ad"), ECHO).unwrap();
    adelie(
        &dir,
        &["build", "echo.ad", "-o", "b/lib.dll", "--emit=dll"],
        0,
    );
    fs::create_dir(dir.join("c")).unwrap();
    fs::copy(dir.join("lib.dll"), dir.join("c/Lib.dll")).unwrap();
    fs::copy(dir.join("lib.dll"), dir.join("lib2.dll")).unwrap();
    let source = |names: &[&str]| {
        let links = names
            .iter()
            .map(|name| format!("#[link(name=\"{name}\")] extern {{}} "));
        fs::write(dir.join("main.ad"), links.collect::<String>() + HELLO).unwrap();
    };
    source(&["lib.dll", "b/lib.dll"]);
    check_error(
        &dir,
        &["build", "main.ad"],
        1,
        "are different files, but .NET can use only one assembly with the same name\n --> main.ad:1:",
    );
    // 標準ライブラリの中の、関係のないエラーは表示しない
    check_error(
        &dir,
        &["build", "main.ad"],
        1,
        "error: could not compile due to 1 previous error",
    );
    source(&["lib.dll", "c/Lib.dll"]);
    adelie(&dir, &["build", "main.ad"], 0);
    source(&["lib2.dll"]);
    check_error(
        &dir,
        &["build", "main.ad"],
        1,
        "error[E0706]: `lib2.dll` contains the assembly `lib`: rename the file to `lib.dll`\n",
    );
    assert!(fs::read(dir.join("lib.dll")).unwrap() == lib);

    // 実行ファイルと同じ名前のファイルとディレクトリ
    let name = format!("source{EXE_SUFFIX}");
    fs::write(dir.join(&name), HELLO).unwrap();
    check_error(
        &dir,
        &["build", &name],
        1,
        &format!("the output file `{name}` would overwrite the source file"),
    );
    let name = format!("dir{EXE_SUFFIX}");
    fs::create_dir(dir.join(&name)).unwrap();
    fs::write(dir.join("dir.ad"), HELLO).unwrap();
    check_error(
        &dir,
        &["build", "dir.ad"],
        1,
        &format!("the executable file `{name}` has the same name as a directory"),
    );
}

/// `include_bytes!`などで埋め込むファイル
#[test]
fn embedding() {
    let main = "fn main() { println!(include_bytes!(\"data/a.bin\").len()); }";
    let dir = setup("embedding", &[("main.ad", main)]);
    fs::create_dir(dir.join("data")).unwrap();
    fs::write(dir.join("data/a.bin"), [0xff, 0xfe]).unwrap();

    adelie(&dir, &["build", "--emit=il", "main.ad", "-o", "il/"], 0);
    assert_eq!(files(&dir.join("il")), ["main.embedded", "main.il"]);
    let output = adelie(&dir, &["run", "main.ad"], 0);
    assert_eq!(text(&output.stdout), "2\n");
    let output = adelie(&dir, &["check", "main.ad"], 0);
    assert!(output.stdout.is_empty(), "{output:?}");
    // コンパイルする場所には関係なく、ソースファイルからの相対パスになる
    let output = adelie(&dir.join("data"), &["run", "../main.ad"], 0);
    assert_eq!(text(&output.stdout), "2\n");

    let write = |source: &str| fs::write(dir.join("a.ad"), source).unwrap();
    write("fn main() { include_str!(\"data/a.bin\"); }");
    let expect = "error[E0208]: `data/a.bin` is not valid UTF-8\n";
    check_error(&dir, &["build", "a.ad"], 1, expect);

    // 埋め込むファイルは上書きしない
    let expect = "would overwrite a file embedded in the program";
    write("fn main() { include_str!(\"a.il\"); }");
    fs::write(dir.join("a.il"), "text").unwrap();
    check_error(&dir, &["build", "a.ad", "--emit=il"], 1, expect);
    assert_eq!(fs::read_to_string(dir.join("a.il")).unwrap(), "text");
    write("fn main() { include_dir!(\"data\"); }");
    adelie(&dir, &["build", "a.ad", "-o", "data/"], 0);
    check_error(&dir, &["build", "a.ad", "-o", "data/"], 1, expect);

    let large = fs::File::create(dir.join("large.bin")).unwrap();
    large.set_len(256 * 1024 * 1024 + 1).unwrap();
    drop(large);
    write("fn main() { include_bytes!(\"large.bin\"); }");
    let expect = "error[E0208]: the embedded files are too large\n";
    check_error(&dir, &["build", "a.ad"], 1, expect);
    fs::remove_file(dir.join("large.bin")).unwrap();
}

/// プログラムのディレクトリの外にあるファイルを、リンクを通して埋め込むことはできない
#[test]
fn embedding_links() {
    let source = "fn main() {
        include_str!(\"link/a.txt\");
        include_dir!(\"link\");
        include_dir!(\"files\");
    }";
    let dir = setup("embedding_links", &[("secret.txt", "secret")]);
    for name in ["outside", "program", "program/files"] {
        fs::create_dir(dir.join(name)).unwrap();
    }
    fs::write(dir.join("outside/a.txt"), "secret").unwrap();
    fs::write(dir.join("program/main.ad"), source).unwrap();
    for link in ["program/link", "program/files/link"] {
        link_dir(&dir.join("outside"), &dir.join(link));
    }
    let output = adelie(&dir.join("program"), &["check", "main.ad"], 1);
    let stderr = text(&output.stderr);
    assert_eq!(
        stderr
            .matches("error[E0208]: `link` is a symbolic link\n")
            .count(),
        2,
        "{stderr}"
    );
    assert!(
        stderr.contains("error[E0208]: `files/link` is a symbolic link\n"),
        "{stderr}"
    );
}

/// このコンピューターの中を指すリンクは使える
#[test]
fn links() {
    let dir = setup("links", &[]);
    for name in ["lib", "program"] {
        fs::create_dir(dir.join(name)).unwrap();
    }
    fs::write(dir.join("lib/mod.ad"), "pub fn f() { println!(\"lib\"); }").unwrap();
    fs::write(dir.join("program/main.ad"), "mod a; fn main() { a::f(); }").unwrap();
    link_dir(&dir.join("lib"), &dir.join("program/a"));
    let output = adelie(&dir.join("program"), &["run", "main.ad"], 0);
    assert_eq!(text(&output.stdout), "lib\n");
}

/// ネットワークの先を指すリンクは、たどらない。
/// シンボリックリンクを作るには権限が必要なので、作れない場合は確認しない
#[cfg(windows)]
#[test]
fn network_links() {
    use std::os::windows::fs::{symlink_dir, symlink_file};
    // たどってしまった場合も、他のコンピューターとは通信しない
    const TARGET: &str = r"\\127.0.0.1\adelie-test";

    let dir = setup("network_links", &[("hello.ad", HELLO)]);
    if symlink_dir(TARGET, dir.join("link")).is_err() {
        eprintln!("symbolic links cannot be created");
        return;
    }
    let files = [
        ("module.ad", "mod link; fn main() { link::f(); }"),
        ("file.ad", "mod file_link; fn main() { file_link::f(); }"),
        (
            "dll.ad",
            "#[link(name = \"link/A.dll\")] extern {} fn main() {}",
        ),
    ];
    for (name, source) in files {
        fs::write(dir.join(name), source).unwrap();
    }
    for name in ["file_link.ad", "main.ad", "output.dll"] {
        symlink_file(format!(r"{TARGET}\{name}"), dir.join(name)).unwrap();
    }
    for (args, link) in [
        (&["check", "module.ad"][..], "link"),
        (&["check", "file.ad"], "file_link.ad"),
        (&["check", "dll.ad"], "link"),
        (&["check", "main.ad"], "main.ad"),
        (&["check", "link/main.ad"], "link"),
        (&["build", "hello.ad", "--output", "link/"], "link"),
        (&["build", "hello.ad", "--output", "output"], "output.dll"),
        (&["doc", "hello.ad", "--output", "link/doc"], "link"),
    ] {
        let output = adelie(&dir, args, 1);
        let expect = format!("{link}` is a link to `\\\\");
        assert!(
            text(&output.stderr).contains(&expect),
            "{args:?} {output:?}"
        );
    }
}

#[cfg(unix)]
fn link_dir(original: &Path, link: &Path) {
    std::os::unix::fs::symlink(original, link).unwrap();
}

/// Windowsのシンボリックリンクを作るには権限が必要なので、代わりにジャンクションを作る
#[cfg(windows)]
fn link_dir(original: &Path, link: &Path) {
    let output = Command::new("cmd")
        .args(["/c", "mklink", "/J"])
        .arg(link.components().collect::<PathBuf>())
        .arg(original.components().collect::<PathBuf>())
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
}

#[test]
fn color() {
    let dir = setup("color", &[("error.ad", ERROR)]);
    let has_color = |args: &[&str]| text(&adelie(&dir, args, 1).stderr).contains('\x1b');
    // 端末ではない場合は、色を付けない
    assert!(!has_color(&["check", "error.ad"]));
    assert!(!has_color(&["check", "error.ad", "--color=never"]));
    assert!(has_color(&["check", "error.ad", "--color=always"]));
    let output = command(&dir, &["check", "error.ad", "--color=always"])
        .env("NO_COLOR", "1")
        .output()
        .unwrap();
    assert!(
        text(&output.stderr).contains("\x1b[31merror[E0301]\x1b[0m: "),
        "{output:?}"
    );
}

/// 表示したものを読む側が、途中で終了した場合も、結果は変わらない
#[test]
fn closed_pipes() {
    let dir = setup("closed_pipes", &[("main.ad", HELLO), ("error.ad", ERROR)]);
    for (args, status) in [
        (&["--help"][..], 0),
        (&["--unknown"], 2),
        (&["check", "main.ad"], 0),
        (&["check", "error.ad"], 1),
    ] {
        // 読む側がないパイプ
        let pipe = || std::io::pipe().unwrap().1;
        let status_code = command(&dir, args).stdout(pipe()).stderr(pipe()).status();
        assert_eq!(status_code.unwrap().code(), Some(status), "{args:?}");
    }
}

#[test]
fn help_and_usage() {
    let dir = setup("help_and_usage", &[]);
    let output = adelie(&dir, &["run", "--help"], 0);
    let usage = "Usage: adelie new [OPTIONS] <DIRECTORY>\n       adelie build [OPTIONS] [FILE]\n";
    assert!(text(&output.stdout).contains(usage), "{output:?}");
    let output = adelie(&dir, &["--version"], 0);
    let version = concat!("adelie ", env!("CARGO_PKG_VERSION"));
    let output = text(&output.stdout);
    let commit = output.strip_prefix(version).unwrap().trim_end();
    // `f3334884b 2026-12-31`のような形。リポジトリの外でビルドした場合は表示しない
    if let Some(commit) = commit.strip_prefix(" (") {
        let (id, date) = commit.strip_suffix(')').unwrap().split_once(' ').unwrap();
        assert!(id.len() >= 9 && id.chars().all(|c| c.is_ascii_hexdigit()));
        assert!(date.len() == 10 && date.starts_with("20"), "{date}");
    } else {
        assert!(commit.is_empty(), "{commit}");
    }

    check_error(
        &dir,
        &[],
        2,
        "error[E0901]: no command is specified\n\nfor more information, try `adelie --help`\n",
    );
    check_error(
        &dir,
        &["main.ad"],
        2,
        "error[E0901]: no command is specified: to compile the program, use `adelie build main.ad`\n",
    );
    check_error(
        &dir,
        &["build", "main.ad", "--unknown"],
        2,
        "error[E0901]: unknown option `--unknown`\n",
    );
    check_error(
        &dir,
        &["build", "a.ad", "b.ad"],
        2,
        "error[E0901]: unexpected argument `b.ad`",
    );
    check_error(
        &dir,
        &["build", "not_found.ad"],
        1,
        "error[E0902]: not_found.ad: ",
    );
}
