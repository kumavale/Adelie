//! `tests/*.ad`をコンパイルして実行し、正常終了することを確認する。
//! 標準出力は、ファイルの最後の`// stdout:`より後ろに書いたものと一致する。何も書いていない場合は、何も出力しない。

use std::collections::BTreeSet;
use std::env::consts::EXE_SUFFIX;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::thread;
use std::time::{Duration, Instant};

mod http;
mod linked;
mod local_library;
mod package;

macro_rules! e2e_tests {
    ($($(#[$attr:meta])* $name:ident,)*) => {
        $(
            #[test]
            $(#[$attr])*
            fn $name() {
                compile_and_run(&file_stem(stringify!($name)));
            }
        )*

        /// `.ad`ファイルを追加したのに、下の一覧に書き忘れるのを防ぐ
        #[test]
        fn all_files_are_listed() {
            let listed = BTreeSet::from([$(file_stem(stringify!($name))),*]);
            let files = fs::read_dir(tests_dir())
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .filter(|path| path.extension().is_some_and(|ext| ext == "ad"))
                .map(|path| path.file_stem().unwrap().to_str().unwrap().to_string())
                .collect::<BTreeSet<_>>();
            assert_eq!(listed, files);
        }
    };
}

e2e_tests! {
    arith,
    arguments,
    array,
    assign,
    assoc_type,
    block,
    borrow,
    r#box,
    builtin,
    call_before_fndec,
    cast,
    closure,
    closure_borrow,
    closure_scope,
    closure_value,
    collections,
    comment,
    compare,
    constant,
    control,
    debug,
    deep_stack,
    derive,
    disposable,
    dotnet_object,
    downcast,
    drop,
    drop_containers,
    drop_exception,
    drop_order,
    dyn_trait,
    entrypoint,
    r#enum,
    enum_fields,
    env,
    equality,
    exception,
    r#extern,
    float,
    format,
    format_spec,
    fs,
    for_enumerable,
    for_loop,
    format_expr,
    recursive,
    from,
    generic_trait,
    function,
    generics,
    if_let,
    implicitret,
    iterable,
    iterator,
    iterator_methods,
    json,
    let_chain,
    let_else,
    let_pattern,
    index,
    #[cfg_attr(not(windows), ignore = "Windows Forms is only available on Windows")]
    inheritance,
    integer,
    library,
    library_generics,
    #[cfg_attr(not(windows), ignore = "Windows Forms is only available on Windows")]
    linear,
    list_pattern,
    local_fn,
    local_item,
    loop_control,
    r#match,
    method,
    r#mod,
    net,
    newtype,
    never,
    noret,
    number,
    operators,
    option,
    parse,
    path,
    pointer,
    prelude,
    process,
    r#pub,
    random,
    reference,
    reference_field,
    reference_generic,
    reference_method,
    regex,
    r#return,
    self_value,
    send,
    slice,
    specific_impl,
    standard,
    std_traits,
    string,
    r#struct,
    supertrait_assoc,
    sync,
    temporary,
    thread,
    time,
    trait_search,
    traits,
    try_op,
    tuple,
    type_alias,
    type_inference,
    unary,
    unfold,
    unit,
    unused_result,
    r#use,
    variable,
    variadic,
    vec,
    vec_method,
    #[cfg_attr(not(windows), ignore = "Windows Forms is only available on Windows")]
    windows_forms,
    word_names,
}

/// `box`などの予約語は`r#box`と書く必要があるので、`r#`を取り除く
fn file_stem(test_name: &str) -> String {
    test_name.trim_start_matches("r#").to_string()
}

fn tests_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests")
}

/// テストごとの出力先。テストは並列に実行されるので、出力先を分ける
fn output_dir(name: &str) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("e2e")
        .join(name);
    fs::create_dir_all(&dir).unwrap();
    dir
}

/// コンパイルに成功したら、実行するコマンドを返す
fn compile(name: &str, source: &str) -> Command {
    let dir = output_dir(name);
    fs::write(dir.join(format!("{name}.ad")), source).unwrap();
    compile_file(&dir, name)
}

/// `dir`にある`{name}.ad`をコンパイルする
fn compile_file(dir: &Path, name: &str) -> Command {
    run(Command::new(env!("CARGO_BIN_EXE_adelie"))
        .args(["build", &format!("{name}.ad")])
        .current_dir(dir));
    let mut command = Command::new(executable(dir, name));
    command.current_dir(dir);
    command
}

/// `compile_file`で作られる実行ファイル
fn executable(dir: &Path, name: &str) -> PathBuf {
    dir.join(format!("{name}{EXE_SUFFIX}"))
}

/// `compile`で作った実行ファイルに、`text`が含まれているか
fn contains(name: &str, text: &str) -> bool {
    file_contains(&executable(&output_dir(name), name), text)
}

/// 埋め込まれたファイルは、圧縮されていない
fn file_contains(path: &Path, text: &str) -> bool {
    let data = fs::read(path).unwrap();
    data.windows(text.len())
        .any(|bytes| bytes == text.as_bytes())
}

/// `from`の中のファイルを、ディレクトリも含めて`to`にコピーする
fn copy_dir(from: &Path, to: &Path) {
    fs::create_dir_all(to).unwrap();
    for entry in fs::read_dir(from).unwrap() {
        let path = entry.unwrap().path();
        let to = to.join(path.file_name().unwrap());
        if path.is_dir() {
            copy_dir(&path, &to);
        } else {
            fs::copy(&path, &to).unwrap();
        }
    }
}

fn compile_and_run(name: &str) {
    let source = fs::read_to_string(tests_dir().join(format!("{name}.ad"))).unwrap();
    let stdout = run(&mut compile(name, &source));
    // コメントの行末の空白は、`adelie fmt`で取り除かれる
    let lines = stdout
        .lines()
        .map(|line| line.trim_end().to_string() + "\n");
    assert_eq!(lines.collect::<String>(), expected_stdout(&source));
}

/// `// stdout:`より後ろに、コメントで書いた出力
fn expected_stdout(source: &str) -> String {
    source
        .lines()
        .skip_while(|line| *line != "// stdout:")
        .skip(1)
        .map(|line| {
            let line = line.strip_prefix("//").expect("expected a comment");
            line.strip_prefix(' ').unwrap_or(line).to_string() + "\n"
        })
        .collect()
}

fn run(command: &mut Command) -> String {
    let output = command
        .stdin(Stdio::null())
        .output()
        .unwrap_or_else(|e| panic!("failed to execute {command:?}: {e}"));
    assert!(
        output.status.success(),
        "{command:?}: {}\n--- stdout\n{}\n--- stderr\n{}",
        output.status,
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr),
    );
    String::from_utf8_lossy(&output.stdout).into_owned()
}

/// `main`の中で`stmt`を実行するとpanicして、`message`が標準エラー出力に出力されることを確認する
#[track_caller]
fn check_panic(name: &str, stmt: &str, message: &str) {
    check_panic_at(name, stmt, message, "2:5");
}

/// `position`は、panicした場所の行と列
#[track_caller]
fn check_panic_at(name: &str, stmt: &str, message: &str, position: &str) {
    let mut command = compile(name, &format!("fn main() {{\n    {stmt}\n}}\n"));
    let output = command.stdin(Stdio::null()).output().unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr).replace("\r\n", "\n");
    assert_eq!(output.status.code(), Some(101), "{output:?}");
    assert!(output.stdout.is_empty(), "{output:?}");
    assert_eq!(
        stderr.trim_end(),
        format!("panicked at '{message}', {name}.ad:{position}")
    );
}

/// `main`が`Err`を返した場合は、エラーを表示して、終了コードが`1`になる
#[test]
fn main_result() {
    let check = |name: &str, source: &str, code: i32, stdout: &str, stderr: &str| {
        let mut command = compile(name, source);
        let output = command.stdin(Stdio::null()).output().unwrap();
        let text = |bytes: &[u8]| String::from_utf8_lossy(bytes).replace("\r\n", "\n");
        assert_eq!(output.status.code(), Some(code), "{output:?}");
        assert_eq!(text(&output.stdout), stdout);
        assert_eq!(text(&output.stderr), stderr);
    };
    check(
        "main_ok",
        "fn main() -> Result<(), string> { println!(1); Ok(()) }",
        0,
        "1\n",
        "",
    );
    let source = r#"
enum Error { NotFound(string), Stopped }
type Result = std::result::Result<(), Error>;

impl Display for Error {
    fn to_string(&self) -> string {
        match self {
            Error::NotFound(name) => format!("not found: {name}"),
            Error::Stopped => "停止しました",
        }
    }
}

struct Guard { name: string }
impl Drop for Guard { fn drop(&mut self) { println!("drop {}", self.name); } }

fn find(name: string) -> Result { Err(Error::NotFound(name)) }
fn stop(is_stopped: bool) -> Result { if is_stopped { Err(Error::Stopped) } else { Ok(()) } }

fn main() -> Result {
    let _guard = Guard { name: "a" };
    stop(IS_STOPPED)?;
    find("b")?;
    println!("not reached");
    Ok(())
}
"#;
    check(
        "main_err",
        &source.replace("IS_STOPPED", "false"),
        1,
        "drop a\n",
        "error: not found: b\n",
    );
    check(
        "main_err_unicode",
        &source.replace("IS_STOPPED", "true"),
        1,
        "drop a\n",
        "error: 停止しました\n",
    );
}

/// 同じスレッドで2回使うと、同じ値への`&mut`が2つできてしまう
#[test]
fn panic_mutex() {
    let lock =
        "let a = std::sync::Mutex::new(1); let b = a.share(); a.lock(|_| b.lock(|n| *n += 1));";
    check_panic_at(
        "panic_mutex",
        lock,
        "the value of the `Mutex` is already used by this thread",
        &format!("2:{}", 5 + lock.find("lock(|n|").unwrap()),
    );
}

/// 標準入力。`read_line!`と`std::io::stdin`は、続きから読む
#[test]
fn standard_input() {
    let name = "standard_input";
    let source = r#"
use std::io;

fn main() {
    let input = io::stdin();
    println!("{:?} {:?}", read_line!(), input.read_line().unwrap());
    for line in input.lines().take(2) { println!("{:?}", line.unwrap()); }
    println!("{:?}", io::stdin().read_to_string().unwrap());
    // 入力が終わった後は、何度読んでも同じになる
    println!("{:?} {:?} {}", read_line!(), input.read_line().unwrap(), input.lines().count());
    println!(input.is_terminal());
}"#;
    let mut command = compile(name, source);
    let path = output_dir(name).join("input.txt");
    for (input, expected) in [
        (
            "a\r\n\n  b\nc\nd\n\ne",
            "Some(\"a\") Some(\"\")\n\"  b\"\n\"c\"\n\"d\\n\\ne\"\nNone None 0\nFalse\n",
        ),
        ("a", "Some(\"a\") None\n\"\"\nNone None 0\nFalse\n"),
        ("", "None None\n\"\"\nNone None 0\nFalse\n"),
    ] {
        fs::write(&path, input).unwrap();
        let stdin = fs::File::open(&path).unwrap();
        let output = command.stdin(stdin).output().unwrap();
        assert!(output.status.success(), "{output:?}");
        let stdout = String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n");
        assert_eq!(stdout, expected);
    }
}

/// 端末以外との入出力では、Windowsの地域の設定に関係なく、UTF-8を使う
#[test]
fn text_encoding() {
    let name = "text_encoding";
    let source = r#"
use std::io;
use std::io::ErrorKind;

fn main() {
    println!("あé😀");
    eprint!("いé😀");
    let line = read_line!().unwrap();
    // 準備は1回だけなので、入力の続きから読む
    if line == "again" { return main(); }
    println!("{line}|{}", io::stdin().read_line().unwrap().unwrap());
    // 正しくない部分の後は、読まれないことがあるが、必ず終わる
    let mut errors = 0;
    for line in io::stdin().lines() {
        match line {
            Ok(_) => (),
            Err(error) => { assert_eq!(error.kind(), ErrorKind::InvalidData); errors += 1; }
        }
    }
    println!(errors);
}"#;
    let mut command = compile(name, source);
    let path = output_dir(name).join("input.txt");
    // .NETは、4096バイトずつ読む
    let lines = "\n".repeat(5000);
    for (input, expected) in [
        (
            "\u{feff}うé😀\nえ\nお\n".as_bytes().to_vec(),
            "うé😀|え\n0\n",
        ),
        (
            [format!("a\nb{lines}").as_bytes(), &[0x82, 0xa0]].concat(),
            "a|b\n1\n",
        ),
    ] {
        fs::write(&path, input).unwrap();
        let stdin = fs::File::open(&path).unwrap();
        let output = command.stdin(stdin).output().unwrap();
        assert!(output.status.success(), "{output:?}");
        let stdout = String::from_utf8(output.stdout).unwrap();
        assert_eq!(stdout.replace("\r\n", "\n"), format!("あé😀\n{expected}"));
        assert_eq!(String::from_utf8(output.stderr).unwrap(), "いé😀");
    }

    fs::write(&path, "again\nう\nえ\n").unwrap();
    let stdin = fs::File::open(&path).unwrap();
    let stdout = String::from_utf8(command.stdin(stdin).output().unwrap().stdout).unwrap();
    assert_eq!(stdout.replace("\r\n", "\n"), "あé😀\nあé😀\nう|え\n0\n");
}

/// `eprint!`と`eprintln!`は、標準エラー出力に書く
#[test]
fn standard_error() {
    let source = r#"
        fn main() {
            println!("out");
            eprint!("{}-", 1);
            eprint!('a');
            eprintln!();
            eprintln!("{} {} {} {} {}", 1.5, true, 'c', "s", ());
            eprintln!(-1);
            let name = "x";
            eprintln!("{name}: {{}}");
        }
    "#;
    let output = compile("standard_error", source)
        .stdin(Stdio::null())
        .output()
        .unwrap();
    let text = |bytes: &[u8]| String::from_utf8_lossy(bytes).replace("\r\n", "\n");
    assert!(output.status.success(), "{output:?}");
    assert_eq!(text(&output.stdout), "out\n");
    assert_eq!(text(&output.stderr), "1-a\n1.5 True c s ()\n-1\nx: {}\n");
}

/// `dbg!`は、場所と式も標準エラー出力に書く
#[test]
fn dbg() {
    let source =
        "fn main() {\n    let a = dbg!(1 + 2) * 2;\n    println!(dbg!([a,\n        1]).len());\n}";
    let output = compile("dbg", source).output().unwrap();
    let text = |bytes: &[u8]| String::from_utf8_lossy(bytes).replace("\r\n", "\n");
    assert_eq!(text(&output.stdout), "2\n");
    assert_eq!(
        text(&output.stderr),
        "[dbg.ad:2:13] 1 + 2 = 3\n[dbg.ad:3:14] [a, 1] = [\n    6,\n    1,\n]\n"
    );
}

/// 上限に近い深さまで入れ子にしたプログラム
#[test]
fn deep_nesting() {
    let nest = |before: &str, center: &str, after: &str| {
        [&before.repeat(400), center, &after.repeat(400)].concat()
    };
    let source = format!(
        "fn main() {{ let a = 1; println!({}); println!({}); {} }}",
        nest("(", "a", ")"),
        nest("", "a", " + a"),
        nest("if true {", "println!(a);", "}"),
    );
    let stdout = run(&mut compile("deep_nesting", &source));
    assert_eq!(stdout.replace("\r\n", "\n"), "1\n401\n1\n");
}

/// Windowsのエディタなどが先頭に付ける、BOMは無視する
#[test]
fn byte_order_mark() {
    let source = "\u{feff}fn main() { println!(1); }";
    let stdout = run(&mut compile("byte_order_mark", source));
    assert_eq!(stdout.trim_end(), "1");
}

/// 前のものを何度も使うクロージャや、入れ子にしたループとクロージャ。
/// 使うたびに中身を調べると、1段ごとに時間が2倍になって、終わらなくなる
#[test]
fn repeated_analysis() {
    let calls = (1..=60)
        .map(|i| format!("let c{i} = || c{0}() + c{0}();", i - 1))
        .collect::<String>();
    let nest = |before: &dyn Fn(i32) -> String, after: &str| {
        let before = (1..=25).map(before).collect::<String>();
        before + &after.repeat(25)
    };
    let body = "while n < 3 { n += 1; ";
    let loops = nest(
        &|i| format!("let mut a{i}: i32; {body} a{i} = n; print!(a{i});"),
        "}",
    );
    let closures = nest(&|_| format!("let f = || {{ {body} print!(n);"), "} }; f();");
    let source = format!(
        "fn main() {{ let c0 = || 1; {calls} println!(c5()); let mut n = 0; if n > 0 {{ c60(); }} {loops} n = 0; {closures} }}"
    );
    let stdout = run(&mut compile("repeated_analysis", &source));
    assert_eq!(stdout.replace("\r\n", "\n"), "32\n123123");
}

/// 複数のファイルに分けたプログラム
#[test]
fn modules() {
    let dir = output_dir("modules");
    copy_dir(&tests_dir().join("modules"), &dir);
    let output = compile_file(&dir, "main")
        .stdin(Stdio::null())
        .output()
        .unwrap();
    let text = |bytes: &[u8]| String::from_utf8_lossy(bytes).trim_end().to_string();
    assert_eq!(output.status.code(), Some(101), "{output:?}");
    assert_eq!(text(&output.stdout), "ok");
    // 位置は、`panic!`を書いたファイルの中での位置になる
    assert_eq!(
        text(&output.stderr),
        "panicked at 'message', number/two.ad:3:5"
    );
}

/// `include_str!`などで埋め込んだファイルは、実行する時にはなくてもよい
#[test]
fn embedded_files() {
    let dir = output_dir("embedded_files");
    fs::remove_dir_all(&dir).unwrap();
    // 文字列リテラルとして出力できる長さを超えるもの
    let long = "あ".repeat(400_000) + "end";
    let bytes = (0..=255).collect::<Vec<u8>>();
    let files: [(&str, &[u8]); 12] = [
        ("main.ad", EMBEDDING.as_bytes()),
        ("sub/inner.ad", EMBEDDING_INNER.as_bytes()),
        ("message.txt", "{x}\r\n\"\\日本語😀\0".as_bytes()),
        ("bom.txt", "\u{feff}bom".as_bytes()),
        ("long.txt", long.as_bytes()),
        ("bytes.bin", &bytes),
        ("empty.txt", b""),
        ("ui/index.html", b"<html>"),
        ("ui/css/main.css", b"body {}"),
        ("ui/日本語/a b.txt", b"text"),
        ("ui/.env", b"HIDDEN_FILE"),
        ("ui/.git/config", b"HIDDEN_DIRECTORY"),
    ];
    for (path, content) in files {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, content).unwrap();
    }
    fs::create_dir(dir.join("ui/empty")).unwrap();
    compile_file(&dir, "main");

    let data = fs::read(executable(&dir, "main")).unwrap();
    let contains = |text: &[u8]| data.windows(text.len()).any(|bytes| bytes == text);
    assert!(contains(b"body {}"));
    assert!(!contains(b"HIDDEN"));

    let other = output_dir("embedded_files_moved");
    fs::copy(executable(&dir, "main"), executable(&other, "main")).unwrap();
    run(Command::new(executable(&other, "main")).current_dir(&other));
}

const EMBEDDING: &str = r#"
use std::embed::Dir;
mod sub { pub mod inner; }

struct App { files: Dir, icon: Vec<u8> }

fn main() {
    assert_eq!(include_str!("message.txt"), "{x}\r\n\"\\日本語😀\0");
    assert_eq!("{}".len() + include_str!("bom.txt",).len(), 5);
    assert_eq!(include_str!("bom.txt"), "bom");
    assert_eq!(include_str!("empty.txt"), "");
    let long = include_str!("long.txt");
    assert_eq!(long.len(), 400003);
    assert!(long.starts_with("ああ"));
    assert!(long.ends_with("あend"));

    let mut bytes = include_bytes!("bytes.bin");
    assert_eq!(bytes.len(), 256);
    for i in 0..<256 { assert_eq!(bytes[i] as i32, i); }
    // 毎回、新しい値になる
    bytes[0] = 1u8;
    for _ in 0..<2 { assert_eq!(include_bytes!("bytes.bin")[0], 0u8); }
    assert_eq!(include_bytes!("empty.txt").len(), 0);

    let app = App { files: include_dir!("ui"), icon: include_bytes!("./ui/../bytes.bin") };
    assert_eq!(app.icon.len(), 256);
    let paths = app.files.paths();
    assert_eq!(paths.len(), 3);
    assert_eq!(paths[0], "css/main.css");
    assert_eq!(paths[1], "index.html");
    assert_eq!(paths[2], "日本語/a b.txt");
    assert_eq!(text(&app.files, "index.html"), "<html>");
    assert_eq!(text(&app.files, "css/main.css"), "body {}");
    assert_eq!(text(&app.files, "日本語/a b.txt"), "text");
    assert!(app.files.contains("index.html"));
    for path in [".env", ".git/config", "css", "Index.html", "./index.html", ""] {
        assert!(!app.files.contains(path));
        assert!(app.files.get(path).is_none());
    }
    assert_eq!(include_dir!("ui/empty").paths().len(), 0);
    assert_eq!(sub::inner::index(), "<html>");
}

fn text(files: &Dir, path: string) -> string {
    System::Text::Encoding::get_UTF8().GetString(files.get(path).unwrap())
}
"#;

const EMBEDDING_INNER: &str = r#"
pub fn index() -> string { include_str!("../ui/index.html") }
"#;

#[test]
fn example_modules() {
    let stdout = run(&mut compile_example("modules"));
    let expected = "circle: area = 3.141592653589793, perimeter = 6.283185307179586\n\
        rect: area = 12, perimeter = 14\n\
        rect: area = 25, perimeter = 20\n";
    assert_eq!(stdout.replace("\r\n", "\n"), expected);
}

#[test]
fn example_fizzbuzz() {
    let stdout = run(&mut compile_example("fizzbuzz"));
    let lines = stdout.lines().collect::<Vec<_>>();
    assert_eq!(lines.len(), 100);
    assert_eq!(lines[..5], ["1", "2", "Fizz", "4", "Buzz"]);
    assert_eq!(lines[14], "FizzBuzz");
}

#[test]
fn example_calculator() {
    let cases = [
        ("1 + 2 * (3 - 4)", "-1"),
        ("8 - 3 - 2", "3"),
        ("-(-3) * 2.5 / 3", "2.5"),
        ("1 / (2 - 2)", "error: division by zero"),
        ("(1 + 2", "error: unexpected end of the expression"),
        ("1 2", "error: unexpected `2`"),
        ("1.2.3", "error: invalid number `1.2.3`"),
    ];
    let mut command = compile_example("calculator");
    // 最後の行の後は、入力が終わる
    let input = cases.map(|(expression, _)| expression).join("\n");
    let path = output_dir("example_calculator_input").join("input.txt");
    fs::write(&path, input).unwrap();
    let output = command
        .stdin(fs::File::open(&path).unwrap())
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let stdout = String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n");
    let expected = cases.map(|(_, result)| format!("> {result}\n")).concat();
    assert_eq!(
        stdout,
        format!("Enter an expression, or an empty line to quit\n{expected}> ")
    );
}

/// 時間は実行するたびに変わるので、計算の結果だけを確認する
#[test]
fn example_benchmark() {
    let stdout = run(&mut compile_example("benchmark"));
    let results = stdout
        .lines()
        .map(|line| line.split(" (").next().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(
        results,
        [
            "for loop: 333333666666",
            "Iterator: 333333666666",
            "LINQ: 333333666666"
        ]
    );
}

/// 命令ごとの動きは、サンプルの中の`#[test]`で確認する
#[test]
fn example_brainfuck() {
    compile_example("brainfuck");
    let dir = output_dir("example_brainfuck");
    fs::write(dir.join("outside.bf"), "++++++++[>++++++++<-]>.<<.").unwrap();
    fs::write(dir.join("unclosed.bf"), "+.\n[").unwrap();
    let run = |args: &[&str]| {
        let mut command = Command::new(executable(&dir, "main"));
        let output = command.current_dir(&dir).args(args).output().unwrap();
        let text = |bytes| String::from_utf8_lossy(bytes).replace("\r\n", "\n");
        (
            output.status.code().unwrap(),
            text(&output.stdout),
            text(&output.stderr),
        )
    };
    for (args, code, stdout, stderr) in [
        (&["hello.bf"][..], 0, "Hello, Adelie!\n", ""),
        // エラーになる前に出力したものも表示する
        (
            &["outside.bf"],
            1,
            "@",
            "error: the pointer is out of the memory\n",
        ),
        (&["unclosed.bf"], 1, "", "error: `[` without `]` at 2:1\n"),
        (&[], 2, "", "usage: brainfuck [--compare] <file>\n"),
    ] {
        let expect = (code, stdout.to_string(), stderr.to_string());
        assert_eq!(run(args), expect, "{args:?}");
    }
    let (code, stdout, _) = run(&["--compare", "alphabet.bf"]);
    let names = stdout.lines().map(|line| line.split(": ").next().unwrap());
    assert_eq!(code, 0);
    assert_eq!(names.collect::<Vec<_>>(), ["interpreter", "JIT compiler"]);
}

fn compile_example(name: &str) -> Command {
    let dir = output_dir(&format!("example_{name}"));
    copy_dir(&tests_dir().join("../examples").join(name), &dir);
    compile_file(&dir, "main")
}

/// `runtimeconfig.json`の中の、Windows Formsを使うための設定
const WINDOWS_DESKTOP: &str = r#""name": "Microsoft.WindowsDesktop.App""#;

/// ウィンドウを表示し続けるので、コンパイルだけを確認する
#[test]
#[cfg_attr(not(windows), ignore = "Windows Forms is only available on Windows")]
fn example_counter() {
    compile_example("counter");
    // 起動した時に、コンソールを開かない
    let counter = executable(&output_dir("example_counter"), "main");
    assert_eq!(subsystem(&counter), 2);
    compile("console", "fn main() {}");
    assert_eq!(subsystem(&executable(&output_dir("console"), "console")), 3);
    assert!(file_contains(&counter, WINDOWS_DESKTOP) && !contains("console", WINDOWS_DESKTOP));
}

/// `std::webview`を使うプログラム。ウィンドウを開かずに確認できることだけを確認する
#[test]
#[cfg_attr(not(windows), ignore = "std::webview is only available on Windows")]
fn webview_program() {
    let name = "webview_program";
    let dir = output_dir(name);
    fs::create_dir_all(dir.join("ui")).unwrap();
    fs::write(dir.join("ui/index.html"), "").unwrap();
    let source = |stmts: &str| format!("use std::webview::Window; fn main() {{ {stmts} }}");
    // 終了コードと、標準出力と標準エラー出力に書いたもの
    let run = |stmts: &str| {
        let output = compile(name, &source(stmts)).output().unwrap();
        let written = [output.stdout, output.stderr].concat();
        (
            output.status.code().unwrap(),
            String::from_utf8_lossy(&written).into_owned(),
        )
    };

    // 標準ライブラリだけがWindows Formsを使う場合も、ウィンドウを表示するプログラムになる
    let new = "let mut window = Window::new(\"com.example.test\", include_dir!(\"ui\"));";
    let (code, written) = run(&format!(
        "{new} if std::env::args().len() > 1 {{ window.run(); }}"
    ));
    assert_eq!((code, written.as_str()), (0, ""));
    assert_eq!(subsystem(&executable(&dir, name)), 2);
    assert!(contains(name, WINDOWS_DESKTOP));
    assert!(contains(name, "STAThreadAttribute"));

    for identifier in [
        "",
        "test",
        "com.",
        "..",
        "com..a",
        "com.a/b",
        "com.a\\\\b",
        "c:.a",
        "com.テスト",
    ] {
        let (code, written) = run(&format!(
            "Window::new(\"{identifier}\", include_dir!(\"ui\"));"
        ));
        assert_eq!(code, 101, "{identifier}");
        assert!(
            written.contains("cannot be used as an identifier")
                && written.contains(&format!("{name}.ad:1:")),
            "{written}"
        );
    }
    let (code, written) = run(&format!(
        "{new} window.command(\"a\", |n: i32| n); window.command(\"a\", |n: i32| n);"
    ));
    assert_eq!(code, 101);
    assert!(
        written.contains("the command `a` already exists"),
        "{written}"
    );
    let (code, written) = run(&format!("{new} window.set_size(0, 1);"));
    assert_eq!(code, 101);
    assert!(written.contains("must be positive"), "{written}");

    fs::rename(dir.join("ui/index.html"), dir.join("ui/a.html")).unwrap();
    let (code, written) = run("Window::new(\"com.example.test\", include_dir!(\"ui\"));");
    assert_eq!(code, 101);
    assert!(
        written.contains("does not contain `index.html`"),
        "{written}"
    );
}

/// ウィンドウを開いて、ページとの間の通信を確認する。
/// WebView2は、`%LOCALAPPDATA%\com.example.adelie-test`に、ページのデータを保存する
#[test]
#[ignore = "requires the WebView2 Runtime, and opens a window"]
fn webview_window() {
    let dir = output_dir("webview");
    copy_dir(&tests_dir().join("webview"), &dir);
    fs::write(dir.join("ui/sub/名前 1.txt"), "こんにちは").unwrap();
    let mut child = compile_file(&dir, "main")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    // エラーのダイアログを表示した場合は、終了しない
    let start = Instant::now();
    while child.try_wait().unwrap().is_none() {
        if start.elapsed() > Duration::from_secs(60) {
            child.kill().unwrap();
        }
        thread::sleep(Duration::from_millis(50));
    }
    let output = child.wait_with_output().unwrap();
    let source = fs::read_to_string(dir.join("main.ad")).unwrap();
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n"),
        expected_stdout(&source),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(output.status.success());
}

/// ウィンドウを表示し続けるので、コンパイルだけを確認する
#[test]
#[cfg_attr(not(windows), ignore = "std::webview is only available on Windows")]
fn example_todo() {
    compile_example("todo");
}

/// 文字列リテラルに、ILでの型の書き方があっても、その型を使うプログラムにはならない
#[test]
fn string_literals_are_not_types() {
    let name = "string_literals";
    let text = "[System.Windows.Forms] '<fn>rr_v'";
    let source = format!("fn main() {{ println!(\"{text}\"); }}");
    assert_eq!(run(&mut compile(name, &source)).trim_end(), text);
    assert!(!contains(name, WINDOWS_DESKTOP));
    // 文字列はUTF-16で、型の名前はUTF-8で書かれる
    assert!(!contains(name, "<fn>rr_v"));
    if cfg!(windows) {
        assert_eq!(subsystem(&executable(&output_dir(name), name)), 3);
    }
}

/// 実行ファイルのPEヘッダの`Subsystem`。`2`はGUI、`3`はコンソールを表す
fn subsystem(path: &Path) -> u16 {
    let exe = fs::read(path).unwrap();
    let header = u32::from_le_bytes(exe[0x3c..0x40].try_into().unwrap()) as usize;
    u16::from_le_bytes(exe[header + 0x5c..header + 0x5e].try_into().unwrap())
}

/// コンパイラが使うものと同じパッケージのilasm
fn ilasm() -> PathBuf {
    if let Some(path) = std::env::var_os("ADELIE_ILASM") {
        return PathBuf::from(path);
    }
    let packages = std::env::var_os("NUGET_PACKAGES")
        .map(PathBuf::from)
        .unwrap_or_else(|| {
            std::env::home_dir()
                .unwrap()
                .join(".nuget")
                .join("packages")
        });
    let os = if cfg!(windows) {
        "win"
    } else if cfg!(target_os = "macos") {
        "osx"
    } else {
        "linux"
    };
    let arch = if cfg!(target_arch = "aarch64") {
        "arm64"
    } else {
        "x64"
    };
    let rid = format!("{os}-{arch}");
    let versions = fs::read_dir(packages.join(format!("runtime.{rid}.microsoft.netcore.ilasm")));
    versions
        .into_iter()
        .flatten()
        .map(|entry| {
            entry
                .unwrap()
                .path()
                .join("runtimes")
                .join(&rid)
                .join("native")
                .join(format!("ilasm{EXE_SUFFIX}"))
        })
        .find(|path| path.is_file())
        .expect("ilasm is not installed")
}

/// `#[link(name="...")]`で指定した、自作のdll
#[test]
fn linked_assembly() {
    let dir = output_dir("linked_assembly");
    copy_dir(&tests_dir().join("linked"), &dir);
    fs::create_dir_all(dir.join("lib")).unwrap();
    for name in ["Test-Base", "Test-Shapes"] {
        let output = format!("-OUTPUT=lib/{name}.dll");
        run(Command::new(ilasm())
            .args(["-QUIET", "-NOLOGO", "-DLL", &output, &format!("{name}.il")])
            .current_dir(&dir));
    }
    let mut command = compile_file(&dir, "main");
    // 実行ファイルの隣にコピーした方を使う。それらを差し替えられるように、実行ファイルには埋め込まない
    fs::remove_dir_all(dir.join("lib")).unwrap();
    let stdout = run(&mut command);
    let expect = "12\ncircle\nshape renamed\n12\n15\n-3\n4 6\n11\n2 renamed\n7\n7\n120\n";
    assert_eq!(stdout.replace("\r\n", "\n"), expect);
    let exe = fs::read(executable(&dir, "main")).unwrap();
    for name in ["Test-Base", "Test-Shapes"] {
        let dll = fs::read(dir.join(format!("{name}.dll"))).unwrap();
        assert!(!exe.windows(dll.len()).any(|bytes| bytes == dll), "{name}");
    }
}

/// 循環している型や、.NETと同じ名前で形の違う型が入っている、壊れたdll。
/// コンパイルできなくても、panicしたり、終わらなくなったりしてはならない
#[test]
fn broken_assembly() {
    let dir = output_dir("broken_assembly");
    fs::copy(tests_dir().join("linked/Broken.il"), dir.join("Broken.il")).unwrap();
    run(Command::new(ilasm())
        .args([
            "-QUIET",
            "-NOLOGO",
            "-DLL",
            "-OUTPUT=Broken.dll",
            "Broken.il",
        ])
        .current_dir(&dir));
    let compile = |args: &[&str], stmt: &str| {
        let source =
            format!("#[link(name=\"Broken.dll\")]\nextern {{}}\nuse N::*;\nfn main() {{ {stmt} }}");
        fs::write(dir.join("main.ad"), source).unwrap();
        let mut command = Command::new(env!("CARGO_BIN_EXE_adelie"));
        let output = command.args(args).current_dir(&dir).output().unwrap();
        let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
        assert!(!stderr.contains("ilasm failed"), "{stderr}");
        (output.status.code(), stderr)
    };
    for stmt in [
        "A::S(); G::<i32>::S(); C::S(); List::S();",
        "let _list = List::list(); let _func = List::func(); let _quote = List::quote();",
    ] {
        let (code, stderr) = compile(&["build", "--emit", "dll", "main.ad"], stmt);
        assert_eq!(code, Some(0), "{stderr}");
    }
    for (stmt, expect) in [
        ("A::Nothing();", "no method named `Nothing`"),
        ("G::<i32>::Nothing();", "no method named `Nothing`"),
        (
            "let c = C::New(); let i = c as I<string>;",
            "cannot cast as `I<string>`",
        ),
        ("Params::Outer(1);", "it uses an invalid signature"),
        ("Params::Outer::<i32>(1);", "it uses an invalid signature"),
        ("Params::Type();", "it uses an invalid signature"),
        ("Params::Count();", "it uses an invalid signature"),
        ("Params::None();", "it uses an invalid signature"),
        ("Params::Field;", "it uses an invalid signature"),
        ("Params::Text;", "its value is invalid"),
        ("Params::Number;", "its value is invalid"),
        (
            "0 as N::Real;",
            "`Real` is not supported yet, because it is an enum whose values are not integers",
        ),
        ("0 as N::Empty;", "`Empty` is not supported yet"),
        (
            "let c = Diamond::New(); let i = c as I<string>;",
            "cannot cast as `I<string>`",
        ),
        (
            "let c = Loop::<i32>::New(); let i = c as In<Loop<i32>, Loop<i32>>;",
            "cannot cast as `In<Loop<i32>, Loop<i32>>`",
        ),
    ] {
        let (code, stderr) = compile(&["build", "--emit", "dll", "main.ad"], stmt);
        assert_eq!(code, Some(1), "{stderr}");
        assert!(stderr.contains(expect), "{stderr}");
    }
    // 切り詰めたものと、メタデータの一部を書き換えたもの
    let dll = fs::read(dir.join("Broken.dll")).unwrap();
    let metadata = dll.windows(4).position(|bytes| bytes == b"BSJB").unwrap();
    for i in 0..30 {
        let mut dll = dll.clone();
        if i < 5 {
            dll.truncate(dll.len() * i / 5);
        } else {
            let position = metadata + (dll.len() - metadata) * (i - 5) / 25;
            dll[position..position + 4].fill([0x00, 0x01, 0xff][i % 3]);
        }
        fs::write(dir.join("Broken.dll"), dll).unwrap();
        let (code, stderr) = compile(
            &["check", "main.ad"],
            "let c = C::New(); A::S(); G::<i32>::S(); List::list();",
        );
        assert!(matches!(code, Some(0 | 1)), "{i}: {code:?}\n{stderr}");
    }
}

/// 実行ファイルには、.NETの起動用のプログラムが入るので、そのライセンスの文章も入れる
#[test]
fn license_of_apphost() {
    compile("license_of_apphost", "fn main() {}");
    for text in [
        "Copyright (c) .NET Foundation and Contributors",
        "Permission is hereby granted, free of charge",
    ] {
        assert!(contains("license_of_apphost", text), "{text}");
    }
}

/// 標準ライブラリのうち、使っていないものは出力しない
#[test]
fn unused_std_items() {
    let has_option = |name: &str, source: &str| {
        compile(name, source);
        contains(name, "Option`1")
    };
    let source = "fn main() { let mut v = Vec::new(); v.push(1); assert_eq!(v.len(), 1); if v[0] == 2 { panic!(\"{}\", v[0]); } }";
    assert!(!has_option("unused_option", source));
    assert!(has_option(
        "used_option",
        "fn main() { let mut v = Vec::<i32>::new(); v.pop(); }"
    ));
    // 使っていない関数の戻り値の型
    compile(
        "unused_types",
        "fn main() { println!(Vec::from([\"a\"]).is_empty()); }",
    );
    for name in ["IntoIter`1", "Option`1", "Rev`1", "Ordering"] {
        assert!(!contains("unused_types", name), "{name}");
    }
}

/// 標準ライブラリだけを使うプログラムは、新しい.NETでコンパイルしても、対応している最も古い.NETで実行できる
#[test]
fn required_version() {
    let source = "fn main() { let _start = std::time::Instant::now(); println!(\"a b\".split(\" \").len()); assert_eq!(1, 1); }";
    assert_eq!(
        run(&mut compile("required_version", source)).trim_end(),
        "2"
    );
    assert!(contains("required_version", r#""version": "10.0.0""#));
}

#[test]
fn command_line_arguments() {
    let source = "fn main() { let args = std::env::args(); println!(\"{} {} {}\", args.len(), args[1], args[2]); }";
    let stdout = run(compile("command_line_arguments", source).args(["a", "b c"]));
    assert_eq!(stdout.trim_end(), "3 a b c");
}

#[test]
fn exit_code() {
    let mut command = compile(
        "exit_code",
        "fn f() -> i32 { std::process::exit(3) } fn main() { println!(1); f(); println!(2); }",
    );
    let output = command.stdin(Stdio::null()).output().unwrap();
    assert_eq!(output.status.code(), Some(3), "{output:?}");
    assert_eq!(String::from_utf8_lossy(&output.stdout).trim_end(), "1");
}

#[test]
fn panic_messages() {
    check_panic("panic_explicit", "panic!();", "explicit panic");
    check_panic("panic_string", r#"panic!("a{{b}}");"#, "a{b}");
    check_panic("panic_value", "panic!(1 + 2);", "3");
    check_panic("panic_format", r#"panic!("{} {{{}}}", 1, 'x');"#, "1 {x}");
    check_panic(
        "panic_format_spec",
        r#"panic!("{:>4}{1:.1}{0}", 'x', 1.25);"#,
        "   x1.2x",
    );
    for (count, name) in [(-1, "negative"), (65536, "large")] {
        check_panic_at(
            &format!("panic_format_{name}_count"),
            &format!("let count = {count}; println!(\"a{{:count$}}\", 1);"),
            &format!(
                "the width and the precision must be between 0 and 65535, but this value is {count}"
            ),
            &format!("2:{}", if count < 0 { 30 } else { 33 }),
        );
    }
    // 数値は、地域の設定に関係なく、同じ形で表示する
    let culture = "let culture = System::Globalization::CultureInfo(\"\"); \
        culture.get_NumberFormat().set_NumberDecimalSeparator(\",\"); \
        System::Globalization::CultureInfo::set_CurrentCulture(culture);\n    ";
    check_panic_at(
        "panic_culture",
        &format!("{culture}panic!(1.5);"),
        "1.5",
        "3:5",
    );
    check_panic_at(
        "panic_assert_eq_culture",
        &format!("{culture}assert_eq!(1.5, 2.5);"),
        "assertion `left == right` failed\n  left: 1.5\n right: 2.5",
        "3:5",
    );
    check_panic(
        "panic_assert",
        r#"assert!("a" == "b");"#,
        r#"assertion failed: "a" == "b""#,
    );
    // 空白は、書いてあるとおりに表示する
    check_panic_at(
        "panic_assert_source",
        "let s = \"あ\"; assert!(s.is_empty()\n    || s.len()>=2 ,);",
        "assertion failed: s.is_empty() || s.len()>=2",
        "2:18",
    );
    check_panic(
        "panic_assert_eq",
        "assert_eq!(1, 2);",
        "assertion `left == right` failed\n  left: 1\n right: 2",
    );
    check_panic(
        "panic_assert_ne",
        "assert_ne!([1, 2], [1, 2]);",
        "assertion `left != right` failed\n  left: [1, 2]\n right: [1, 2]",
    );
    check_panic(
        "panic_assert_eq_string",
        r#"assert_eq!("{0}", "{1}");"#,
        "assertion `left == right` failed\n  left: \"{0}\"\n right: \"{1}\"",
    );
}

#[test]
fn panic_messages_of_slice() {
    for (name, expr, message, column) in [
        ("panic_chunks", "v.chunks(0)", "chunks", 7),
        ("panic_windows", "v[1..].windows(-1)", "windows", 12),
    ] {
        check_panic_at(
            name,
            &format!("let v = Vec::from([1, 2, 3]); assert_eq!(v.len(), 3);\n    {expr}.count();"),
            &format!("the size of the {message} must be positive"),
            &format!("3:{column}"),
        );
    }
}

/// 番号、範囲、キーの誤りと、`0`での割り算は、`panic!`ではなく、受け取れる例外になる
#[test]
fn exception_messages() {
    let index = |len: i32, index: i32| {
        format!(
            "IndexOutOfRangeException: index out of range: the length is {len}, but the index is {index}"
        )
    };
    let range = |len: i32, range: &str| {
        format!(
            "IndexOutOfRangeException: range out of range: the length is {len}, but the range is {range}"
        )
    };
    let key = || "KeyNotFoundException: the key is not found in the `HashMap`".to_string();
    let zero = || "DivideByZeroException: division by zero".to_string();
    // 例外が発生しても、値は変わらない
    let variables = r#"let mut v = Vec::from([1, 2, 3]); let mut a = [1, 2]; let mut three = 3;
        let mut names = Vec::from(["a"]); let mut words = ["a"];
        let mut rows = Vec::from([Vec::from([1])]); let mut lists = [Vec::from([1])];
        let mut queue = VecDeque::from([1]); let map = HashMap::from([("a", 1)]);"#;
    let show = r#""{v:?}{a:?}{names:?}{words:?}{rows:?}{lists:?}{queue:?}{map:?}{three}""#;
    let mut source =
        "use std::collections::{HashMap, VecDeque};\nuse std::exception::catch;\n".to_string();
    let mut main = String::new();
    let mut expected = String::new();
    for (i, (statement, message, column)) in [
        ("println!(v[three]);", index(3, 3), 11),
        ("println!(v[-1]);", index(3, -1), 11),
        ("println!(names[three]);", index(1, 3), 15),
        ("println!(&names[three]);", index(1, 3), 16),
        ("println!(rows[0][three]);", index(1, 3), 17),
        ("println!(a[three]);", index(2, 3), 11),
        ("println!(words[three].len());", index(1, 3), 15),
        ("println!(queue[three]);", index(1, 3), 15),
        ("println!(v[1..][2]);", index(2, 2), 16),
        ("println!(v[1..][-1]);", index(2, -1), 16),
        ("v[three] = 1;", index(3, 3), 2),
        ("v[three] += 1;", index(3, 3), 2),
        ("names[three] = \"b\";", index(1, 3), 6),
        ("rows[three] = Vec::new();", index(1, 3), 5),
        ("a[three] = 1;", index(2, 3), 2),
        ("a[three] += 1;", index(2, 3), 2),
        ("words[three] = \"b\";", index(1, 3), 6),
        ("lists[three] = Vec::new();", index(1, 3), 6),
        ("queue[three] = 1;", index(1, 3), 6),
        ("v.insert(4, 1);", index(3, 4), 3),
        ("v.insert(-1, 1);", index(3, -1), 3),
        ("println!(v.remove(three));", index(3, 3), 12),
        ("v.swap(0, three);", index(3, 3), 3),
        ("a.swap(-1, 0);", index(2, -1), 3),
        ("println!(v[4..].len());", range(3, "4.."), 11),
        ("println!(v[3..<2].len());", range(3, "3..<2"), 11),
        ("println!(v[1..<=3].len());", range(3, "1..<=3"), 11),
        ("println!(v[-1..<2].len());", range(3, "-1..<2"), 11),
        (
            "println!(v[0..<=2147483647].len());",
            range(3, "0..<=2147483647"),
            11,
        ),
        ("println!([1][2..].len());", range(1, "2.."), 13),
        ("println!(\"abc\"[2..<9].len());", range(3, "2..<9"), 15),
        ("println!(\"abc\"[4..].len());", range(3, "4.."), 15),
        ("println!(v[1..][1..][..<2].len());", range(1, "0..<2"), 21),
        ("println!(map[&\"b\"]);", key(), 13),
        ("println!(three / (three - 3));", zero(), 10),
        ("println!(three % (three - 3));", zero(), 10),
        ("println!(1i64 / (three - 3) as i64);", zero(), 10),
        ("println!(1u64 % (three - 3) as u64);", zero(), 10),
        ("println!(1u8 / (three - 3) as u8);", zero(), 10),
        ("three /= three - 3;", zero(), 1),
        ("println!(three.rem_euclid(0));", zero(), 16),
        ("println!((|n: i32| 1 / n)(0));", zero(), 20),
    ]
    .into_iter()
    .enumerate()
    {
        source += &format!(
            "fn test{i}() {{ {} let result = catch(|| {{\n",
            variables.replace('\n', " ")
        );
        let line = source.lines().count() + 1;
        source +=
            &format!("{statement}\n}}); assert_eq!(format!({show}), values()); show(result); }}\n");
        main += &format!("test{i}();\n");
        expected += &format!("{message} (exception_messages.ad:{line}:{column})\n");
    }
    source += &format!(
        r#"fn values() -> string {{ {variables} three += 0; format!({show}) }}
fn show(result: Result<(), System::Exception>) {{
    let error = result.err().unwrap();
    println!("{{error.GetType().get_Name()}}: {{error}}");
}}
fn main() {{ {main} }}"#
    );
    let stdout = run(&mut compile("exception_messages", &source));
    assert_eq!(stdout.replace("\r\n", "\n"), expected);
}

/// 受け取らなかった例外は、ソースの中の場所と一緒に表示して、プログラムを終了する
#[test]
fn unhandled_exception() {
    let source = "fn main() {\n    let v = Vec::from([1]);\n    println!(v[v.len()]);\n}\n";
    let mut command = compile("unhandled_exception", source);
    let output = command.stdin(Stdio::null()).output().unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success() && output.stdout.is_empty(),
        "{output:?}"
    );
    let expected = "System.IndexOutOfRangeException: index out of range: the length is 1, but the index is 1 (unhandled_exception.ad:3:15)";
    assert!(stderr.contains(expected), "{stderr}");
}

/// `unwrap`などは、呼び出した場所を表示する
#[test]
fn panic_messages_of_time() {
    let date = "let d = Date::from_ymd(9999, 12, 1).unwrap(); let t = d.at_utc(0, 0, 0).unwrap();";
    for (i, (call, message)) in [
        ("d.add_months(1)", "the year must be from 1 to 9999"),
        ("d.add_days(-2147483647)", "the year must be from 1 to 9999"),
        ("d.add_years(2147483647)", "the year must be from 1 to 9999"),
        (
            "let _x = t + Duration::from_secs(9000000000)",
            "the year must be from 1 to 9999",
        ),
        (
            "t.duration_since(&DateTime::now()).unwrap()",
            "a duration is too long: ",
        ),
        (
            "Duration::from_secs_f64(-1.0)",
            "a duration must be from 0 to about 9223372036 seconds: -1",
        ),
        (
            "Duration::from_secs_f64(0.0 / 0.0)",
            "a duration must be from 0 to about 9223372036 seconds: NaN",
        ),
        (
            "Duration::from_secs_f64(9300000000.0)",
            "a duration must be from 0 to about 9223372036 seconds: 9300000000",
        ),
        (
            "let _x = Duration::from_secs(1) - Duration::from_millis(1500)",
            "a duration must not be negative: 1s - 1.5s",
        ),
        (
            "let _x = Duration::from_secs(9000000000) + Duration::from_secs(9000000000)",
            "the sum of the durations is too long: 9000000000s + 9000000000s",
        ),
    ]
    .into_iter()
    .enumerate()
    {
        let source = format!(
            "use std::time::{{Date, DateTime, Duration}}; fn main() {{ {date} println!(\"{{d}} {{t}} {{}}\", DateTime::now());\n{call}; }}"
        );
        let output = compile(&format!("panic_time_{i}"), &source)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(101), "{output:?}");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.starts_with(&format!("panicked at '{message}")),
            "{stderr}"
        );
        // 演算子の場合は、標準ライブラリの中の位置になる
        assert_eq!(stderr.contains(".ad:2:"), !call.contains("_x"), "{stderr}");
    }
}

#[test]
fn panic_messages_of_random() {
    for (i, (call, message)) in [
        (
            "random::range(5..<5)",
            "cannot choose a value from the range `5..<5`",
        ),
        (
            "random::range(2..<=1)",
            "cannot choose a value from the range `2..<=1`",
        ),
        (
            "random::range(0.0 / 0.0..<1.0)",
            "cannot choose a value from the range `NaN..<1`",
        ),
        (
            "random::range(0.0..<1.0 / 0.0)",
            "cannot choose a value from the range `0..<Infinity`",
        ),
        (
            "random::chance(1.5)",
            "the probability must be from 0 to 1: 1.5",
        ),
        (
            "random::chance(0.0 / 0.0)",
            "the probability must be from 0 to 1: NaN",
        ),
        (
            "random::bytes(-1)",
            "the number of bytes must not be negative: -1",
        ),
    ]
    .into_iter()
    .enumerate()
    {
        check_panic_at(
            &format!("panic_random_{i}"),
            &format!("use std::random; {call};"),
            message,
            "2:22",
        );
    }
    check_panic_at(
        "panic_random_method",
        "let mut rng = std::random::Rng::new();\n    rng.range('b'..<'a');",
        "cannot choose a value from the range `b..<a`",
        "3:9",
    );
}

#[test]
fn panic_messages_of_unwrap() {
    let none = "let a: Option<Vec<i32>> = None;\n    ";
    check_panic_at(
        "panic_unwrap",
        &format!("{none}a.unwrap();"),
        "called `Option::unwrap()` on a `None` value",
        "3:7",
    );
    check_panic_at(
        "panic_expect",
        &format!("{none}let _v = a.expect(\"no {{0}}\");"),
        "no {0}",
        "3:16",
    );
    let err = "let a: Result<i32, string> = Err(\"x\");\n    ";
    check_panic_at(
        "panic_unwrap_result",
        &format!("{err}a.unwrap();"),
        "called `Result::unwrap()` on an `Err` value: \"x\"",
        "3:7",
    );
    check_panic_at(
        "panic_expect_result",
        &format!("{err}Result::expect(a, \"message\");"),
        "message: \"x\"",
        "3:5",
    );
    let ok = "let a: Result<i32, string> = Ok(1);\n    ";
    check_panic_at(
        "panic_unwrap_err",
        &format!("{ok}a.unwrap_err();"),
        "called `Result::unwrap_err()` on an `Ok` value: 1",
        "3:7",
    );
    // クロージャの中では、クロージャの中の位置になる
    check_panic_at(
        "panic_unwrap_closure",
        "let f = |x: Option<i32>|\n        x.unwrap();\n    f(None);",
        "called `Option::unwrap()` on a `None` value",
        "3:11",
    );
    check_panic_at(
        "panic_pow",
        "let n = -1;\n    2.pow(n);",
        "the exponent must not be negative: -1",
        "3:7",
    );
    check_panic_at(
        "panic_repeat",
        "let n = -1;\n    \"a\".repeat(n);",
        "the count must not be negative: -1",
        "3:9",
    );
    check_panic_at(
        "panic_resize",
        "let mut v = Vec::from([1]);\n    v.resize(v.len() - 2, 0);",
        "the length must not be negative: -1",
        "3:7",
    );
    check_panic_at(
        "panic_to_digit",
        "'a'.to_digit(37);",
        "the base must be from 2 to 36: 37",
        "2:9",
    );
    check_panic_at(
        "panic_duration",
        "std::time::Duration::from_millis(-1);",
        "a duration must not be negative: -1",
        "2:5",
    );
    // 関数を値として使う場合は、値にした場所になる
    check_panic_at(
        "panic_duration_function",
        "let f = std::time::Duration::from_secs;\n    f(10000000000);",
        "a duration is too long: 10000000000",
        "2:13",
    );
    check_panic_at(
        "panic_step_by",
        "let _x = (0..<3).step_by(0);",
        "the step of `step_by` must be positive",
        "2:22",
    );
}

/// `Debug`か`Display`を実装している型は、それで表示する。実装していない型は、.NETの`ToString`で表示する
#[test]
fn panic_messages_by_traits() {
    let check = |name: &str, stmt: &str, items: &str, message: &str| {
        check_panic(name, &format!("{stmt} }} {items} fn end() {{"), message)
    };
    let display = "struct P { x: i32 } impl Display for P { fn to_string(&self) -> string { \"P\" + self.x.to_string() } }";
    let eq = "impl Eq for P { fn eq(&self, other: &P) -> bool { self.x == other.x } }";
    check(
        "panic_display",
        "panic!(\"{} {}\", P { x: 1 }, 2);",
        display,
        "P1 2",
    );

    let assert_eq = "assert_eq!(P { x: 1 }, P { x: 2 });";
    let message = |left: &str, right: &str| {
        format!("assertion `left == right` failed\n  left: {left}\n right: {right}")
    };
    check(
        "panic_assert_eq_display",
        assert_eq,
        display,
        &message("P1", "P2"),
    );
    check(
        "panic_assert_eq_by_traits",
        assert_eq,
        &format!("{display} {eq}"),
        &message("P1", "P2"),
    );
    check(
        "panic_assert_eq_by_eq",
        assert_eq,
        "#[derive(Eq)] struct P { x: i32 }",
        &message("P", "P"),
    );
    check(
        "panic_assert_eq_debug",
        assert_eq,
        &format!(
            "#[derive(Debug)] {}",
            display.split(" impl").next().unwrap()
        ),
        &message("P { x: 1 }", "P { x: 2 }"),
    );
    check(
        "panic_assert_eq_debug_and_eq",
        "assert_eq!(Some(P { x: 1 }), None);",
        "#[derive(Debug, Eq)] struct P { x: i32 }",
        &message("Some(P { x: 1 })", "None"),
    );
    check(
        "panic_assert_ne_by_traits",
        "assert_ne!(P { x: 1 }, P { x: 1 });",
        &format!("{display} {eq}"),
        "assertion `left != right` failed\n  left: P1\n right: P1",
    );
}
