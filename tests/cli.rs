//! コマンドラインの引数による動作を確認する

use std::env::consts::EXE_SUFFIX;
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};

const HELLO: &str = "fn main() { println!(\"hello\"); }";
const ERROR: &str = "fn main() { let a: i32 = \"x\"; }";
/// 引数と標準入力を表示して、引数の数で終了する
const ECHO: &str = r#"
fn main() {
    let args = std::env::args();
    for i in 1..args.len() { println!("[{}]", args[i]); }
    println!(read_line!());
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
        fs::write(dir.join(path), text).unwrap();
    }
    dir
}

fn command(dir: &Path, args: &[&str]) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_adelie"));
    command
        .args(args)
        .current_dir(dir)
        .env_remove("NO_COLOR")
        .stdin(Stdio::null());
    command
}

/// 名前に、コマンドのオプションの始まりや、ILの引用符が入っているファイル
#[test]
fn special_file_names() {
    let names = ["-x", "it's", "a' {} .assembly 'b"];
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

    check_error(&dir, &["run", "error.ad"], 1, "error[E0012]");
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

#[test]
fn emit_dll() {
    let dir = setup("emit_dll", &[("main.ad", HELLO), ("sub.ad", HELLO)]);
    let expect = [
        "adelie_std.dll",
        "adelie_std.il",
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
            "adelie_std.il",
            "app.dll",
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
            .env_remove("ADELIE_ILASM")
            .env("NUGET_PACKAGES", dir.join("packages"))
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(1), "{output:?}");
        let stderr = text(&output.stderr);
        assert!(
            stderr.contains("error: ilasm, the IL assembler of .NET, is not installed\n"),
            "{stderr}"
        );
        assert!(
            stderr.contains("\n    dotnet add ilasm package runtime."),
            "{stderr}"
        );
        assert_eq!(files(&dir), ["main.ad"]);
    }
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
        text(&output.stderr).contains("\x1b[31merror[E0012]\x1b[0m: "),
        "{output:?}"
    );
}

#[test]
fn help_and_usage() {
    let dir = setup("help_and_usage", &[]);
    let output = adelie(&dir, &["run", "--help"], 0);
    assert!(
        text(&output.stdout).contains("Usage: adelie build [OPTIONS] <FILE>\n"),
        "{output:?}"
    );
    let output = adelie(&dir, &["--version"], 0);
    assert_eq!(
        text(&output.stdout),
        format!("adelie {}\n", env!("CARGO_PKG_VERSION"))
    );

    check_error(
        &dir,
        &[],
        2,
        "error: no command is specified\n\nfor more information, try `adelie --help`\n",
    );
    check_error(
        &dir,
        &["main.ad"],
        2,
        "error: no command is specified: to compile the program, use `adelie build main.ad`\n",
    );
    check_error(
        &dir,
        &["build", "main.ad", "--unknown"],
        2,
        "error: unknown option `--unknown`\n",
    );
    check_error(
        &dir,
        &["build", "a.ad", "b.ad"],
        2,
        "error: unexpected argument `b.ad`",
    );
    check_error(&dir, &["build", "not_found.ad"], 1, "error: not_found.ad: ");
}
