//! `examples`のプログラム。計算の内容は、それぞれのプログラムの中の`#[test]`で確認する

use super::{
    WINDOWS_DESKTOP, compile, contains, copy_dir, executable, file_contains, output_dir, run,
    subsystem, tests_dir,
};
use std::fs::{self, File};
use std::io::{BufRead, BufReader, Read, Write};
use std::net::TcpStream;
use std::path::PathBuf;
use std::process::{Child, Command, Stdio};

struct Example {
    dir: PathBuf,
}

/// 終了コードと、標準出力と標準エラー出力に書いたもの
type Output = (i32, String, String);

impl Example {
    fn compile(name: &str) -> Example {
        let dir = output_dir(&format!("example_{name}"));
        copy_dir(&tests_dir().join("../examples").join(name), &dir);
        run(Command::new(env!("CARGO_BIN_EXE_adelie"))
            .arg("build")
            .current_dir(&dir));
        Example { dir }
    }

    fn executable(&self) -> PathBuf {
        executable(&self.dir.join(".target/release"), "main")
    }

    fn command(&self, args: &[&str]) -> Command {
        let mut command = Command::new(self.executable());
        command.current_dir(&self.dir).args(args);
        command
    }

    fn run(&self, args: &[&str]) -> Output {
        self.run_with(args, "")
    }

    /// `input`の後は、標準入力が終わる
    fn run_with(&self, args: &[&str], input: &str) -> Output {
        let path = self.dir.join("input.txt");
        fs::write(&path, input).unwrap();
        let output = self
            .command(args)
            .stdin(File::open(&path).unwrap())
            .output()
            .unwrap();
        let text = |bytes| String::from_utf8_lossy(bytes).replace("\r\n", "\n");
        (
            output.status.code().unwrap(),
            text(&output.stdout),
            text(&output.stderr),
        )
    }

    /// 正常に終了することを確認して、標準出力に書いたものを返す
    #[track_caller]
    fn stdout(&self, args: &[&str], input: &str) -> String {
        let (code, stdout, stderr) = self.run_with(args, input);
        assert_eq!((code, stderr.as_str()), (0, ""), "{stdout}");
        stdout
    }
}

fn ok(stdout: &str) -> Output {
    (0, stdout.to_string(), String::new())
}

fn error(code: i32, stderr: &str) -> Output {
    (code, String::new(), stderr.to_string())
}

#[test]
fn fizzbuzz() {
    let stdout = Example::compile("fizzbuzz").stdout(&[], "");
    let lines = stdout.lines().collect::<Vec<_>>();
    assert_eq!(lines.len(), 100);
    assert_eq!(lines[..5], ["1", "2", "Fizz", "4", "Buzz"]);
    assert_eq!(lines[14], "FizzBuzz");
}

#[test]
fn guess() {
    let input = (0..=100).map(|i| format!("{i}\n")).collect::<String>();
    let example = Example::compile("guess");
    let stdout = example.stdout(&[], &format!("a\n{input}"));
    assert!(
        stdout.starts_with("Guess the number between 1 and 100\n> Enter a number\n> Too small")
    );
    let count = stdout.matches("Too small").count() + 1;
    let last = format!("> Correct! Number of guesses: {count}\n");
    assert!(stdout.ends_with(&last), "{stdout}");
    assert!(example.stdout(&[], "1000").contains("> Too large\n"));
}

#[test]
fn modules() {
    assert_eq!(
        Example::compile("modules").run(&[]),
        ok(
            "circle: area = 3.141592653589793, perimeter = 6.283185307179586\n\
            rect: area = 12, perimeter = 14\n\
            rect: area = 25, perimeter = 20\n"
        )
    );
}

#[test]
fn calculator() {
    let cases = [
        ("1 + 2 * (3 - 4)", "-1"),
        ("8 - 3 - 2", "3"),
        ("-(-3) * 2.5 / 3", "2.5"),
        ("1 / (2 - 2)", "error: division by zero"),
        ("(1 + 2", "error: unexpected end of the expression"),
        ("1 2", "error: unexpected `2`"),
        ("1.2.3", "error: invalid number `1.2.3`"),
    ];
    let input = cases.map(|(expression, _)| expression).join("\n");
    let expect = cases.map(|(_, result)| format!("> {result}\n")).concat();
    assert_eq!(
        Example::compile("calculator").stdout(&[], &input),
        format!("Enter an expression, or an empty line to quit\n{expect}> ")
    );
}

#[test]
fn word_count() {
    let example = Example::compile("word_count");
    fs::write(example.dir.join("a.txt"), "The cat, the dog\nand THE bird.").unwrap();
    let expect = "the     3 ###\nand     1 #\nbird    1 #\ncat     1 #\ndog     1 #\n";
    assert_eq!(example.run(&["a.txt"]), ok(expect));
    assert_eq!(example.run(&[]), error(2, "usage: word_count <file>\n"));
    let (code, _, stderr) = example.run(&["missing.txt"]);
    assert!(code == 1 && stderr.starts_with("error: "), "{stderr}");
}

#[test]
fn search() {
    let example = Example::compile("search");
    let dir = example.dir.join("dir");
    fs::create_dir_all(&dir).unwrap();
    fs::write(dir.join("a.ad"), "fn a() {}\n\n    fn b() {}\n").unwrap();
    fs::write(dir.join("a.txt"), "fn c() {}\n").unwrap();
    let path = PathBuf::from("dir").join("a.ad");
    let path = path.display();
    let expect = format!("{path}:1: fn a() {{}}\n{path}:3: fn b() {{}}\n2 line(s) found\n");
    assert_eq!(example.run(&["fn \\w+", "dir"]), ok(&expect));
    let (code, _, stderr) = example.run(&["(", "dir"]);
    assert!(code == 1 && stderr.starts_with("error: "), "{stderr}");
}

#[test]
fn notes() {
    let example = Example::compile("notes");
    let path = example.dir.join("notes.json");
    let _ = fs::remove_file(&path);
    assert_eq!(example.run(&["list"]), ok(""));
    assert_eq!(example.run(&["add", "Buy milk"]), ok(""));
    assert_eq!(example.run(&["add", "日本語"]), ok(""));
    let stdout = example.stdout(&["list"], "");
    let lines = stdout.lines().collect::<Vec<_>>();
    assert_eq!(lines.len(), 2);
    assert!(lines[0].starts_with("  1 2") && lines[0].ends_with(" Buy milk"));
    assert!(lines[1].starts_with("  2 2") && lines[1].ends_with(" 日本語"));
    assert_eq!(
        example.stdout(&["list", "MILK"], ""),
        format!("{}\n", lines[0])
    );
    for number in ["0", "3", "-1", "a"] {
        let expect = error(1, &format!("error: there is no note `{number}`\n"));
        assert_eq!(example.run(&["remove", number]), expect);
    }
    assert_eq!(example.run(&["remove", "1"]), ok("removed: Buy milk\n"));
    assert_eq!(example.stdout(&["list"], "").lines().count(), 1);
    fs::write(&path, "[{\"text\": 1}]").unwrap();
    let expect = "error: notes.json: `[0].text`: expected a string, found a number\n";
    assert_eq!(example.run(&["list"]), error(1, expect));
}

#[test]
fn life() {
    let stdout = Example::compile("life").stdout(&["2"], "");
    assert!(stdout.starts_with("\u{1b}[2J\u{1b}[H"));
    assert!(stdout.ends_with("\ngeneration 2\n"));
    // 2回分の、20行の世界と世代の番号
    assert_eq!(stdout.lines().count(), 2 * 21);
}

#[test]
fn maze() {
    let example = Example::compile("maze");
    let stdout = example.stdout(&["12"], "");
    assert!(stdout.ends_with("\nmaze 12, 136 steps\n"), "{stdout}");
    assert_eq!(stdout.matches('.').count(), 137);
    assert_eq!(example.stdout(&["12"], ""), stdout);
    assert!(example.stdout(&[], "").contains(" steps\n"));
}

/// 時間は実行するたびに変わるので、名前だけを確認する
#[test]
fn mandelbrot() {
    let stdout = Example::compile("mandelbrot").stdout(&[], "");
    let lines = stdout.lines().collect::<Vec<_>>();
    assert_eq!(lines.len(), 28 + 2);
    assert!(lines[..28].iter().all(|line| line.len() == 72));
    // 上下に対称な図形になる
    assert_eq!(lines[0], lines[27]);
    assert!(lines[14].contains("####"));
    assert!(lines[28].starts_with("one thread: "));
    assert!(lines[29].starts_with("28 threads: "));
}

/// 時間は実行するたびに変わるので、計算の結果だけを確認する
#[test]
fn benchmark() {
    let stdout = Example::compile("benchmark").stdout(&[], "");
    let results = stdout.lines().map(|line| line.split(" (").next().unwrap());
    assert_eq!(
        results.collect::<Vec<_>>(),
        [
            "for loop: 333333666666",
            "Iterator: 333333666666",
            "LINQ: 333333666666"
        ]
    );
}

#[test]
fn brainfuck() {
    let example = Example::compile("brainfuck");
    fs::write(example.dir.join("outside.bf"), "++++++++[>++++++++<-]>.<<.").unwrap();
    fs::write(example.dir.join("unclosed.bf"), "+.\n[").unwrap();
    assert_eq!(example.run(&["hello.bf"]), ok("Hello, Adelie!\n"));
    // エラーになる前に出力したものも表示する
    let message = "error: the pointer is out of the memory\n";
    let expect = (1, "@".to_string(), message.to_string());
    assert_eq!(example.run(&["outside.bf"]), expect);
    let expect = error(1, "error: `[` without `]` at 2:1\n");
    assert_eq!(example.run(&["unclosed.bf"]), expect);
    let expect = error(2, "usage: brainfuck [--compare] <file>\n");
    assert_eq!(example.run(&[]), expect);
    let stdout = example.stdout(&["--compare", "alphabet.bf"], "");
    let names = stdout.lines().map(|line| line.split(": ").next().unwrap());
    assert_eq!(names.collect::<Vec<_>>(), ["interpreter", "JIT compiler"]);
}

/// テストが失敗した場合も、最後に終了させる
struct Server(Child);

impl Drop for Server {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

#[test]
fn http_server() {
    let example = Example::compile("http_server");
    // 使われていない番号を使う
    let mut server = example
        .command(&["public", "0"])
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdout = BufReader::new(server.stdout.take().unwrap());
    let _server = Server(server);
    let mut line = String::new();
    stdout.read_line(&mut line).unwrap();
    let address = line.trim().strip_prefix("http://").unwrap().to_string();

    let request = |head: &str| {
        let mut stream = TcpStream::connect(&address).unwrap();
        stream.write_all(head.as_bytes()).unwrap();
        let mut response = String::new();
        stream.read_to_string(&mut response).unwrap();
        response
    };
    let get = |url: &str| request(&format!("GET {url} HTTP/1.1\r\nHost: {address}\r\n\r\n"));
    let results = [
        get("/"),
        get("/style.css"),
        get("/../adelie.toml"),
        get("/..\\adelie.toml"),
        get("/%2e%2e/adelie.toml"),
        request(&format!("POST / HTTP/1.1\r\nHost: {address}\r\n\r\n")),
        // 名前が`127.0.0.1`を指す、他のウェブサイトからの要求
        request("GET / HTTP/1.1\r\nHost: example.com\r\n\r\n"),
    ];

    let index = fs::read_to_string(example.dir.join("public/index.html")).unwrap();
    let (head, body) = results[0].split_once("\r\n\r\n").unwrap();
    assert!(head.starts_with("HTTP/1.1 200 OK\r\nContent-Type: text/html"));
    assert!(head.contains(&format!("\r\nContent-Length: {}\r\n", index.len())));
    assert_eq!(body, index);
    let statuses = results.map(|response| response[9..12].to_string());
    assert_eq!(statuses, ["200", "200", "404", "404", "404", "400", "403"]);
}

/// ウィンドウを表示し続けるので、コンパイルだけを確認する
#[test]
#[cfg_attr(not(windows), ignore = "Windows Forms is only available on Windows")]
fn counter() {
    let counter = Example::compile("counter").executable();
    // 起動した時に、コンソールを開かない
    assert_eq!(subsystem(&counter), 2);
    compile("console", "fn main() {}");
    assert_eq!(subsystem(&executable(&output_dir("console"), "console")), 3);
    assert!(file_contains(&counter, WINDOWS_DESKTOP) && !contains("console", WINDOWS_DESKTOP));
}

/// ウィンドウを表示し続けるので、コンパイルだけを確認する
#[test]
#[cfg_attr(not(windows), ignore = "std::webview is only available on Windows")]
fn todo() {
    Example::compile("todo");
}
