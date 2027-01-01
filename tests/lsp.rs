//! `adelie lsp`のテスト。エディタの代わりに、メッセージをやり取りする

// コンパイラのソースは、他のものに依存しないので、そのまま使える
#[allow(dead_code)]
#[path = "../src/json.rs"]
mod json;

use json::Json;
use std::collections::BTreeMap;
use std::fs;
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{Receiver, channel};
use std::thread;
use std::time::Duration;

/// 動かなくなった場合に、テストが終わらなくなるのを防ぐ
const TIMEOUT: Duration = Duration::from_secs(120);

struct Client {
    child: Child,
    input: Option<ChildStdin>,
    messages: Receiver<Json>,
    last_id: usize,
}

impl Client {
    /// `initialize`が終わるまで進める
    fn start() -> Self {
        let mut client = Self::spawn();
        let params = r#"{"processId":null,"capabilities":{"textDocument":{"hover":{"contentFormat":["markdown","plaintext"]}}}}"#;
        let result = client.request("initialize", Json::parse(params).unwrap());
        let capabilities = result
            .get("result")
            .and_then(|result| result.get("capabilities"));
        assert!(capabilities.is_some(), "{result}");
        client.notify("initialized", Json::object([]));
        client
    }

    fn spawn() -> Self {
        let cache = cache_dir();
        fs::create_dir_all(&cache).unwrap();
        let mut child = Command::new(env!("CARGO_BIN_EXE_adelie"))
            .arg("lsp")
            // 利用者の場所に書き込まないようにする
            .envs(["TMP", "XDG_CACHE_HOME"].map(|name| (name, &cache)))
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut output = BufReader::new(child.stdout.take().unwrap());
        let (sender, messages) = channel();
        thread::spawn(move || {
            while let Some(message) = read_message(&mut output) {
                if sender.send(message).is_err() {
                    break;
                }
            }
        });
        Client {
            input: child.stdin.take(),
            child,
            messages,
            last_id: 0,
        }
    }

    fn send_bytes(&mut self, bytes: &[u8]) {
        let input = self.input.as_mut().unwrap();
        input.write_all(bytes).unwrap();
        input.flush().unwrap();
    }

    fn send_text(&mut self, text: &str) {
        self.send_bytes(format!("Content-Length: {}\r\n\r\n{text}", text.len()).as_bytes());
    }

    fn notify(&mut self, method: &str, params: Json) {
        let message = [
            ("jsonrpc", "2.0".into()),
            ("method", method.into()),
            ("params", params),
        ];
        self.send_text(&Json::object(message).to_string());
    }

    #[track_caller]
    fn receive(&mut self) -> Json {
        self.messages.recv_timeout(TIMEOUT).unwrap()
    }

    /// 要求を送って、返事を受け取る。その前に届いた誤りは無視する
    #[track_caller]
    fn request(&mut self, method: &str, params: Json) -> Json {
        let id = self.send_request(method, params);
        self.receive_answer(&id)
    }

    fn send_request(&mut self, method: &str, params: Json) -> Json {
        self.last_id += 1;
        let id = Json::from(self.last_id);
        let message = [
            ("jsonrpc", "2.0".into()),
            ("id", id.clone()),
            ("method", method.into()),
            ("params", params),
        ];
        self.send_text(&Json::object(message).to_string());
        id
    }

    #[track_caller]
    fn receive_answer(&mut self, id: &Json) -> Json {
        loop {
            let message = self.receive();
            if message.get("id") == Some(id) {
                return message;
            }
        }
    }

    fn open(&mut self, path: &Path, text: &str) {
        let document = [
            ("uri", (&*uri(path)).into()),
            ("languageId", "adelie".into()),
            ("version", 1usize.into()),
            ("text", text.into()),
        ];
        let params = [("textDocument", Json::object(document))];
        self.notify("textDocument/didOpen", Json::object(params));
    }

    fn change(&mut self, path: &Path, version: usize, text: &str) {
        let document = [("uri", (&*uri(path)).into()), ("version", version.into())];
        let params = [
            ("textDocument", Json::object(document)),
            (
                "contentChanges",
                Json::Array(vec![Json::object([("text", text.into())])]),
            ),
        ];
        self.notify("textDocument/didChange", Json::object(params));
    }

    fn save(&mut self, path: &Path) {
        self.notify("textDocument/didSave", document(path));
    }

    fn close(&mut self, path: &Path) {
        self.notify("textDocument/didClose", document(path));
    }

    /// `text`の中の`place`に書いた`|`の位置にある名前の、表示する内容。その前に、名前の範囲を書く。
    /// 名前がない場合は、空になる
    #[track_caller]
    fn hover(&mut self, path: &Path, text: &str, place: &str) -> String {
        let answer = self.request("textDocument/hover", position_params(path, text, place));
        let result = answer.get("result").unwrap_or_else(|| panic!("{answer}"));
        let Some(contents) = result.get("contents") else {
            assert_eq!(result, &Json::Null);
            return String::new();
        };
        assert_eq!(contents.get("kind"), Some(&"markdown".into()));
        let value = contents.get("value").unwrap().as_str().unwrap();
        let value = value.strip_prefix("```adelie\n").unwrap();
        let (code, docs) = value.split_once("\n```").unwrap();
        format!("{} {code}{docs}", show_range(result))
    }

    /// 定義があるファイルの名前と、その範囲
    #[track_caller]
    fn definition(&mut self, path: &Path, text: &str, place: &str) -> String {
        let params = position_params(path, text, place);
        let answer = self.request("textDocument/definition", params);
        let result = answer.get("result").unwrap_or_else(|| panic!("{answer}"));
        let Some(uri) = result.get("uri") else {
            assert_eq!(result, &Json::Null);
            return String::new();
        };
        let name = uri.as_str().unwrap().rsplit('/').next().unwrap();
        format!("{name} {}", show_range(result))
    }

    /// 次に届く`count`個のファイルの誤り。キーはファイルの名前で、値は、行と列と番号とメッセージを並べたもの
    #[track_caller]
    fn diagnostics(&mut self, count: usize) -> BTreeMap<String, Vec<String>> {
        let mut files = BTreeMap::new();
        for _ in 0..count {
            let message = self.receive();
            let method = message.get("method").and_then(Json::as_str);
            assert_eq!(method, Some("textDocument/publishDiagnostics"), "{message}");
            let params = message.get("params").unwrap();
            let uri = params.get("uri").unwrap().as_str().unwrap();
            let name = uri.rsplit('/').next().unwrap().to_string();
            let diagnostics = params.get("diagnostics").unwrap().items();
            let old = files.insert(name, diagnostics.iter().map(show).collect());
            assert_eq!(old, None, "{uri}");
        }
        files
    }

    /// 次に届く、`path`の誤り
    #[track_caller]
    fn diagnostics_of(&mut self, path: &Path) -> Vec<String> {
        let name = path.file_name().unwrap().to_str().unwrap();
        let mut files = self.diagnostics(1);
        files.remove(name).unwrap_or_else(|| panic!("{files:?}"))
    }

    /// 終了するまで待って、終了コードと、標準エラー出力の内容を返す
    fn wait(mut self) -> (Option<i32>, String) {
        drop(self.input.take());
        let output = self.child.wait_with_output().unwrap();
        let errors = String::from_utf8(output.stderr).unwrap();
        (output.status.code(), errors)
    }

    #[track_caller]
    fn stop(mut self) {
        let result = self.request("shutdown", Json::Null);
        assert_eq!(result.get("result"), Some(&Json::Null));
        self.notify("exit", Json::Null);
        assert_eq!(self.wait(), (Some(0), String::new()));
    }
}

fn read_message(output: &mut impl BufRead) -> Option<Json> {
    let mut length = None;
    loop {
        let mut line = String::new();
        output.read_line(&mut line).ok()?;
        match line.strip_suffix("\r\n")? {
            "" => break,
            line => length = line.strip_prefix("Content-Length: ")?.parse().ok(),
        }
    }
    let mut content = vec![0; length?];
    output.read_exact(&mut content).ok()?;
    Json::parse(str::from_utf8(&content).unwrap())
}

fn document(path: &Path) -> Json {
    let document = Json::object([("uri", (&*uri(path)).into())]);
    Json::object([("textDocument", document)])
}

/// Vimの拡張機能と同じような書き方
fn uri(path: &Path) -> String {
    let path = path.to_str().unwrap().replace('\\', "/");
    let root = if path.starts_with('/') { "" } else { "/" };
    format!("file://{root}{}", path.replace(' ', "%20"))
}

/// e.g. `1:5-1:8 E0201 cannot find ..`
fn show(diagnostic: &Json) -> String {
    assert_eq!(diagnostic.get("source"), Some(&"adelie".into()));
    let text = |name: &str| diagnostic.get(name).and_then(Json::as_str);
    let kind = match text("code") {
        Some(code) => code.to_string(),
        None => format!("severity {}", diagnostic.get("severity").unwrap()),
    };
    let message = text("message").unwrap();
    format!("{} {kind} {message}", show_range(diagnostic))
}

/// `json`の`range`。e.g. `1:5-1:8`
fn show_range(json: &Json) -> String {
    let position = |name: &str| {
        let position = json.get("range").unwrap().get(name).unwrap();
        let [line, character] = ["line", "character"].map(|name| position.get(name).unwrap());
        format!("{line}:{character}")
    };
    format!("{}-{}", position("start"), position("end"))
}

/// 位置を指定する要求の引数。`place`は、`text`の中に1つだけある部分の、尋ねる位置に`|`を書いたもの
#[track_caller]
fn position_params(path: &Path, text: &str, place: &str) -> Json {
    let (before, after) = place.split_once('|').unwrap();
    let name = format!("{before}{after}");
    let found = text.match_indices(&name);
    let [start] = found.map(|(i, _)| i).collect::<Vec<_>>()[..] else {
        panic!("`{place}` must be written once");
    };
    let before = &text[..start + before.len()];
    let line = before.rsplit('\n').next().unwrap();
    let position = Json::object([
        ("line", before.matches('\n').count().into()),
        ("character", line.encode_utf16().count().into()),
    ]);
    let document = Json::object([("uri", (&*uri(path)).into())]);
    Json::object([("textDocument", document), ("position", position)])
}

/// 標準ライブラリのファイルを書き込む場所
fn cache_dir() -> PathBuf {
    Path::new(env!("CARGO_TARGET_TMPDIR")).join("lsp cache")
}

/// 空のディレクトリに、`files`を作る
fn create(name: &str, files: &[(&str, &str)]) -> PathBuf {
    // 空白を含むパスでも動くことを確かめる
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("lsp")
        .join(format!("{name} dir"));
    let _ = fs::remove_dir_all(&dir);
    for (path, text) in files {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    fs::canonicalize(&dir).unwrap();
    dir
}

const NO_ERRORS: &[String] = &[];

#[test]
fn lifecycle() {
    let mut client = Client::spawn();
    let error = |message: Json| {
        let error = message.get("error").unwrap();
        error.get("code").unwrap().to_string()
    };
    let before = client.request("textDocument/formatting", Json::Null);
    assert_eq!(error(before), "-32002");
    let result = client.request("initialize", Json::object([]));
    assert_eq!(
        result
            .get("result")
            .unwrap()
            .get("capabilities")
            .unwrap()
            .to_string(),
        r#"{"textDocumentSync":{"openClose":true,"change":1,"save":true},"hoverProvider":true,"definitionProvider":true,"documentFormattingProvider":true}"#
    );
    client.notify("initialized", Json::object([]));
    assert_eq!(error(client.request("initialize", Json::Null)), "-32600");
    assert_eq!(
        error(client.request("textDocument/unknown", Json::Null)),
        "-32601"
    );
    assert_eq!(
        error(client.request("textDocument/formatting", Json::Null)),
        "-32602"
    );
    // 対応していない通知や、誤りのある通知は無視する
    client.notify("$/cancelRequest", Json::object([("id", 1usize.into())]));
    client.notify("textDocument/didOpen", Json::Null);
    client.notify("textDocument/didChange", document(Path::new("/unknown.ad")));
    client.send_text("{");
    let message = client.receive();
    assert_eq!(message.get("id"), Some(&Json::Null));
    assert_eq!(error(message), "-32700");
    client.send_text("[]");
    assert_eq!(error(client.receive()), "-32600");
    // 文字列の番号も、そのまま返す
    client.send_text(r#"{"jsonrpc":"2.0","id":"a","method":"shutdown"}"#);
    let message = client.receive().to_string();
    assert_eq!(message, r#"{"jsonrpc":"2.0","id":"a","result":null}"#);
    assert_eq!(error(client.request("shutdown", Json::Null)), "-32600");
    client.notify("exit", Json::Null);
    assert_eq!(client.wait(), (Some(0), String::new()));
}

/// エディタが異常終了した場合などに、残り続けないようにする
#[test]
fn unexpected_end() {
    assert_eq!(Client::start().wait(), (Some(1), String::new()));
    let mut client = Client::start();
    client.notify("exit", Json::Null);
    assert_eq!(client.wait(), (Some(1), String::new()));
    let mut client = Client::start();
    client.send_bytes(b"Content-Length: a\r\n\r\n");
    let message = "the language server stopped: invalid `Content-Length`\n";
    assert_eq!(client.wait(), (Some(1), message.to_string()));
}

#[test]
fn errors() {
    let dir = create("errors", &[("main.ad", "fn main() { }\n")]);
    let main = dir.join("main.ad");
    let mut client = Client::start();
    // 保存していない内容を調べる。位置は、UTF-16で数える
    client.open(&main, "fn main() {\n    println!(\"あ🐧\", x);\n}\n");
    assert_eq!(
        client.diagnostics_of(&main),
        ["1:4-1:22 E0107 the format string has 0 placeholders but 1 argument was supplied"]
    );
    client.change(
        &main,
        2,
        "fn main() {\n    let x: i32 = \"🐧\"; let y = 1;\n}\n\nfn f() -> i32 { true }\n",
    );
    assert_eq!(
        client.diagnostics_of(&main),
        [
            "1:8-1:14 E0301 expected `i32`, found `string`\nhelp: convert the string with `x.parse::<i32>()`, which returns a `Result`",
            "4:16-4:20 E0301 expected `i32`, found `bool`"
        ]
    );
    // 同じ誤りでも、内容が変わった場合は、もう一度送る
    client.change(&main, 3, "fn main() {\n");
    let unclosed = ["0:10-0:11 E0102 this file contains an unclosed delimiter"];
    assert_eq!(client.diagnostics_of(&main), unclosed);
    client.change(&main, 4, "fn main() {\n\n");
    assert_eq!(client.diagnostics_of(&main), unclosed);
    // `adelie check`では調べない、テストの誤りも表示する
    client.change(
        &main,
        5,
        "fn main() { }\n\n#[test]\nfn t() {\n    let x: i32 = true;\n}\n",
    );
    assert_eq!(
        client.diagnostics_of(&main),
        ["4:8-4:14 E0301 expected `i32`, found `bool`"]
    );
    client.change(&main, 6, "fn f() { }\n");
    let [error] = &client.diagnostics_of(&main)[..] else {
        panic!();
    };
    assert!(
        error.starts_with("0:0-0:0 E0111 `main` function not found"),
        "{error}"
    );
    client.change(&main, 7, "fn main() { let (a, _b) = (1, 2); }\n");
    assert_eq!(
        client.diagnostics_of(&main),
        [
            "0:17-0:18 E0210 the value of the variable `a` is never used\nhelp: rename it to `_a` if this is intentional"
        ]
    );
    client.close(&main);
    assert_eq!(client.diagnostics_of(&main), NO_ERRORS);
    client.stop();
}

/// 続けて入力している間は、途中の内容の誤りを表示しない
#[test]
fn successive_changes() {
    let dir = create("changes", &[("main.ad", "fn main() { }\n")]);
    let main = dir.join("main.ad");
    let mut client = Client::start();
    client.open(&main, "fn main() { }\n");
    assert_eq!(client.diagnostics_of(&main), NO_ERRORS);
    for version in 2..100 {
        client.change(&main, version, "fn main() {\n");
    }
    client.change(&main, 100, "fn main() { }\n\nfn f() -> i32 { true }\n");
    // 遅い環境では、途中の内容を調べることもある
    let expect = ["2:16-2:20 E0301 expected `i32`, found `bool`"];
    while client.diagnostics_of(&main) != expect {}
    client.stop();
}

#[test]
fn modules() {
    let dir = create(
        "modules",
        &[
            ("adelie.toml", ""),
            (
                "src/main.ad",
                "mod shape;\n\nfn main() { println!(shape::area()); }\n",
            ),
            (
                "src/shape.ad",
                "mod square;\n\npub fn area() -> i32 { square::area() }\n",
            ),
            ("src/shape/square.ad", "pub fn area() -> i32 { 1 }\n"),
            ("src/other.ad", "pub fn f() -> i32 { true }\n"),
            ("src/tool.ad", "fn main() { let x: i32 = true; }\n"),
        ],
    );
    let [main, shape, square, other, tool] = ["main", "shape", "shape/square", "other", "tool"]
        .map(|name| dir.join(format!("src/{name}.ad")));
    let mut client = Client::start();
    // モジュールだけを開いても、プログラムの全体を調べる
    client.open(&square, "pub fn area() -> i32 { super::SIZE }\n");
    assert_eq!(
        client.diagnostics_of(&square),
        ["0:23-0:34 E0201 cannot find value `SIZE` in this scope"]
    );
    client.change(&square, 2, "pub fn area() -> string { \"\" }\n");
    let errors = client.diagnostics(2);
    assert_eq!(errors["square.ad"], NO_ERRORS);
    // 開いていないファイルの誤り
    assert_eq!(
        errors["shape.ad"],
        [
            "2:23-2:37 E0301 expected `i32`, found `string`\nhelp: convert the string with `x.parse::<i32>()`, which returns a `Result`"
        ]
    );
    // 開いても、ディスクの内容と同じなので、誤りは変わらない
    client.open(
        &shape,
        "mod square;\n\npub fn area() -> i32 { square::area() }\n",
    );
    assert_eq!(client.diagnostics(1)["shape.ad"].len(), 1);
    client.change(
        &shape,
        2,
        "mod square;\n\npub fn area() -> string { square::area() }\n",
    );
    assert_eq!(client.diagnostics_of(&shape), NO_ERRORS);
    // 最初のファイルに誤りがあって、途中までしか調べられない場合も、モジュールの場所は分かる
    client.open(&main, "mod shape;\n\nfn main() {\n");
    assert_eq!(client.diagnostics_of(&main).len(), 1);

    // `mod other;`を書いていないファイル
    client.open(&other, "pub fn f() -> i32 { true }\n");
    let unused = "0:0-0:0 severity 3 this file is not checked, because the program does not use it. To use it as a module, write `mod other;` in another file";
    assert_eq!(client.diagnostics_of(&other), [unused]);
    client.change(
        &main,
        2,
        "mod other;\nmod shape;\n\nfn main() { println!(shape::area(), other::f()); }\n",
    );
    let errors = client.diagnostics(2);
    assert_eq!(errors["main.ad"].len(), 1, "{errors:?}");
    assert_eq!(errors["other.ad"], NO_ERRORS);
    client.change(
        &main,
        3,
        "mod other;\nmod shape;\n\nfn main() { println!(\"{shape::area()}{other::f()}\"); }\n",
    );
    let errors = client.diagnostics(2);
    assert_eq!(errors["main.ad"], NO_ERRORS);
    assert_eq!(
        errors["other.ad"],
        ["0:20-0:24 E0301 expected `i32`, found `bool`"]
    );

    // `main`関数があるファイルは、別のプログラムとして調べる
    client.open(&tool, "fn main() { let _x: i32 = true; }\n");
    assert_eq!(
        client.diagnostics_of(&tool),
        ["0:16-0:23 E0301 expected `i32`, found `bool`"]
    );
    client.stop();
}

/// まだ保存していない、新しいファイル
#[test]
fn new_files() {
    let dir = create("new", &[("main.ad", "")]);
    let [main, shape] = ["main.ad", "shape.ad"].map(|name| dir.join(name));
    let mut client = Client::start();
    client.open(
        &main,
        "mod shape;\n\nfn main() { println!(shape::area()); }\n",
    );
    let errors = client.diagnostics_of(&main);
    assert!(
        errors[0].starts_with("0:4-0:9 E0208 file not found for module `shape`"),
        "{errors:?}"
    );
    client.open(&shape, "pub fn area() -> i32 { 1 }\n");
    assert_eq!(client.diagnostics(2).into_values().flatten().count(), 0);
    client.close(&shape);
    assert_eq!(client.diagnostics_of(&main), errors);
    client.stop();
}

/// `adelie.toml`も`main.ad`もない場合は、開いているファイルの中から、最初のファイルを探す
#[test]
fn files_without_project() {
    let dir = create(
        "files",
        &[("app/shape.ad", "pub fn area() -> i32 { crate::SIZE }\n")],
    );
    let [app, shape] = ["app.ad", "app/shape.ad"].map(|name| dir.join(name));
    let mut client = Client::start();
    client.open(&shape, "pub fn area() -> i32 { true }\n");
    let error = ["0:23-0:27 E0301 expected `i32`, found `bool`"];
    // 1つのファイルとして調べるが、`main`関数がないことは、誤りにしない
    assert_eq!(client.diagnostics_of(&shape), error);
    client.change(&shape, 2, "pub fn area() -> i32 { crate::SIZE }\n");
    assert_eq!(client.diagnostics_of(&shape).len(), 1);
    client.open(
        &app,
        "const SIZE: i32 = 1;\n\nmod inner { }\n\nfn main() { }\n",
    );
    assert_eq!(client.diagnostics_of(&app), NO_ERRORS);
    client.stop();
}

#[test]
fn libraries() {
    let library = "pub fn size() -> i32 { 1 }\n";
    let dir = create(
        "libraries",
        &[
            (
                "app/adelie.toml",
                "[dependencies]\n\"Sizes\" = { path = \"../sizes\" }\n",
            ),
            (
                "app/src/main.ad",
                "use Sizes::size;\n\nfn main() { let _n: i32 = size(); }\n",
            ),
            ("sizes/adelie.toml", ""),
            ("sizes/src/lib.ad", library),
        ],
    );
    let [main, lib] = ["app/src/main.ad", "sizes/src/lib.ad"].map(|name| dir.join(name));
    let mut client = Client::start();
    client.open(
        &main,
        "use Sizes::size;\n\nfn main() { let _n: i32 = size(); }\n",
    );
    assert_eq!(client.diagnostics_of(&main), NO_ERRORS);
    client.open(&lib, library);
    assert_eq!(client.diagnostics_of(&lib), NO_ERRORS);
    // 変えたライブラリを使っているプログラムも調べ直す
    client.change(&lib, 2, "pub fn size() -> bool { true }\n");
    let errors = client.diagnostics(2);
    assert_eq!(errors["lib.ad"], NO_ERRORS);
    assert_eq!(
        errors["main.ad"],
        ["2:16-2:23 E0301 expected `i32`, found `bool`"]
    );
    // ライブラリの誤りは、ライブラリと、それを使うプログラムの両方で見つかる
    client.change(&lib, 3, "pub fn size() -> i32 {\n");
    let errors = client.diagnostics(2);
    assert_eq!(
        errors["lib.ad"],
        ["0:21-0:22 E0102 this file contains an unclosed delimiter"]
    );
    assert_eq!(errors["main.ad"], NO_ERRORS);
    client.change(&lib, 4, library);
    assert_eq!(client.diagnostics_of(&lib), NO_ERRORS);

    // `adelie.toml`の誤りは、保存した時に調べ直す
    fs::write(dir.join("app/adelie.toml"), "[dependencies]\na\n").unwrap();
    client.save(&main);
    let errors = client.diagnostics_of(&dir.join("app/adelie.toml"));
    assert!(
        errors[0].starts_with("1:1-2:0 E0801 expected `=`"),
        "{errors:?}"
    );
    client.stop();
}

/// 型と説明の表示と、定義への移動
#[test]
fn names() {
    let text = r#"//! テスト
mod shapes;
use shapes::Point as P;

/// 図形の数
const COUNT: i32 = 2;

/// 2つの点の距離。
///
/// 負にはならない
fn distance(a: &P, b: &P) -> f64 {
    let dx = a.x - b.x;
    (dx * dx).sqrt()
}

fn main() {
    let (x, y) = (1.0, 2.0);
    let p = P { x, y };
    let mut total = Vec::from([1, 2]);
    total.push(COUNT);
    let doubled = total.iter().map(|n| n * 2);
    println!("あ🐧 {total:?} {}", distance(&p, &P::origin()));
    for (i, n) in doubled.enumerate() { println!("{i}{n}"); }
}
"#;
    let shapes = "/// 平面の上の点\n#[derive(Clone)]\npub struct Point {\n    /// 横の位置\n    pub x: f64,\n    pub y: f64,\n}\n\nimpl Point {\n    /// 原点\n    pub fn origin() -> Self { Self { x: 0.0, y: 0.0 } }\n    pub fn norm(&self) -> f64 { self.x }\n}\n\nenum Size { Big, Small }\n\nimpl Size {\n    fn is_big(&self) -> bool { matches!(self, Self::Big) }\n}\n";
    let dir = create("names", &[("main.ad", text), ("shapes.ad", shapes)]);
    let [main, module] = ["main.ad", "shapes.ad"].map(|name| dir.join(name));
    let mut client = Client::start();
    client.open(&main, text);
    for (place, hover, definition) in [
        // 変数、フィールド、関数、定数、型、モジュール
        ("let d|x", "11:8-11:10 let dx: f64", "main.ad 11:8-11:10"),
        ("(|dx * dx)", "12:5-12:7 let dx: f64", "main.ad 11:8-11:10"),
        // 名前の直後でもよい
        (
            "(dx * dx|)",
            "12:10-12:12 let dx: f64",
            "main.ad 11:8-11:10",
        ),
        (
            "a.|x",
            "11:15-11:16 shapes\npub struct Point\npub x: f64\n\n横の位置",
            "shapes.ad 4:8-4:9",
        ),
        (
            "distan|ce(&p",
            "21:33-21:41 fn distance(a: &P, b: &P) -> f64\n\n2つの点の距離。\n\n負にはならない",
            "main.ad 10:3-10:11",
        ),
        (
            "push(|COUNT",
            "19:15-19:20 const COUNT: i32 = 2;\n\n図形の数",
            "main.ad 5:6-5:11",
        ),
        (
            "= |P {",
            "17:12-17:13 shapes\npub struct Point {\n    pub x: f64,\n    pub y: f64,\n}\n\n平面の上の点",
            "shapes.ad 2:11-2:16",
        ),
        (
            "P::or|igin",
            "21:50-21:56 shapes\nimpl Point\npub fn origin() -> Self\n\n原点",
            "shapes.ad 10:11-10:17",
        ),
        ("mod sha|pes", "1:4-1:10 mod shapes", "shapes.ad 0:0-0:0"),
        // フィールドと変数の両方を表す
        ("P { |x", "17:16-17:17 let x: f64", "main.ad 16:9-16:10"),
        // 書式文字列の中。位置は、UTF-16で数える
        (
            "{tot|al:?}",
            "21:19-21:24 let mut total: Vec<i32>",
            "main.ad 18:12-18:17",
        ),
        // 推論した型
        (
            "let doub|led",
            "20:8-20:15 let doubled: Map<IntoIter<i32>, i32, i32>",
            "main.ad 20:8-20:15",
        ),
        (
            "for (i, |n)",
            "22:12-22:13 let n: i32",
            "main.ad 22:12-22:13",
        ),
        // 名前ではないもの
        ("(|1.0", "", ""),
        ("//! テ|スト", "", ""),
    ] {
        assert_eq!(client.hover(&main, text, place), hover, "{place}");
        assert_eq!(client.definition(&main, text, place), definition, "{place}");
    }
    // 開いているモジュールの中
    client.open(&module, shapes);
    for (place, hover, definition) in [
        (
            "-> Se|lf",
            "10:23-10:27 shapes\npub struct Point {\n    pub x: f64,\n    pub y: f64,\n}\n\n平面の上の点",
            "shapes.ad 2:11-2:16",
        ),
        (
            "{ |Self {",
            "10:30-10:34 shapes\npub struct Point {\n    pub x: f64,\n    pub y: f64,\n}\n\n平面の上の点",
            "shapes.ad 2:11-2:16",
        ),
        (
            "norm(&se|lf)",
            "11:17-11:21 self: &Point",
            "shapes.ad 11:17-11:21",
        ),
        (
            "|self.x",
            "11:32-11:36 self: &Point",
            "shapes.ad 11:17-11:21",
        ),
        (
            "S|elf::Big",
            "17:46-17:50 shapes\nenum Size {\n    Big,\n    Small,\n}",
            "shapes.ad 14:5-14:9",
        ),
        (
            "Self::|Big",
            "17:52-17:55 shapes\nenum Size\nBig",
            "shapes.ad 14:12-14:15",
        ),
    ] {
        assert_eq!(client.hover(&module, shapes, place), hover, "{place}");
        let found = client.definition(&module, shapes, place);
        assert_eq!(found, definition, "{place}");
    }
    client.stop();
}

/// 誤りがあるプログラムや、書きかけのプログラムでも、分かる部分は表示する
#[test]
fn names_in_broken_programs() {
    let dir = create("names_in_broken_programs", &[("main.ad", "")]);
    let main = dir.join("main.ad");
    let mut client = Client::start();
    client.open(&main, "");
    let text = "struct Point { x: i32 }

fn f(p: Point) -> string {
    let a = p.x;
    let b: bool = a;
    unknown(a);
    let c = [a, 1];
    let e = vec![a];
    c.
    let d = if b { 1.5 } else { 2.5
}

fn g() { f(Point { x: 1 }) }
";
    client.change(&main, 2, text);
    for (place, hover) in [
        ("let |a", "3:8-3:9 let a: i32"),
        ("p.|x", "3:14-3:15 struct Point\nx: i32"),
        ("= |a;", "4:18-4:19 let a: i32"),
        ("let |c", "6:8-6:9 let c: [i32; 2]"),
        ("let |e", "7:8-7:9 let e: _"),
        ("    |c.", "8:4-8:5 let c: [i32; 2]"),
        ("let |d", "9:8-9:9 let d: f64"),
        ("{ |f(", "12:9-12:10 fn f(p: Point) -> string"),
        ("unk|nown", ""),
    ] {
        assert_eq!(client.hover(&main, text, place), hover, "{place}");
    }
    client.stop();
}

#[test]
fn names_of_libraries() {
    let text = "use std::collections::HashMap;
use std::iter::Iterator;
use System::Math;
use Shapes::area;

struct Count { n: i32 }

impl Iterator for Count {
    type Item = i32;

    fn next(&mut self) -> Option<Self::Item> { Some(self.n) }
}

fn main() {
    let mut map = HashMap::new();
    map.insert(area(2), Math::Sqrt(4.0));
    println!(\"{}\", \"a\".len());
}
";
    let manifest = |rest: &str| format!("[dependencies]\n{rest}");
    let library = "/// 正方形の面積\npub fn area(n: i32) -> i32 { n * n }\n";
    let files = [
        (
            "app/adelie.toml",
            &*manifest("\"Shapes\" = { path = \"../shapes\" }\n"),
        ),
        ("app/src/main.ad", text),
        ("shapes/adelie.toml", ""),
        ("shapes/src/lib.ad", library),
    ];
    let dir = create("names_of_libraries", &files);
    let main = dir.join("app/src/main.ad");
    let mut client = Client::start();
    client.open(&main, text);
    let area = client.hover(&main, text, "insert(|area");
    assert!(
        area.ends_with("pub fn area(n: i32) -> i32\n\n正方形の面積"),
        "{area}"
    );
    assert_eq!(
        client.definition(&main, text, "insert(|area"),
        "lib.ad 1:7-1:11"
    );
    // .NETのものには、移動する場所がない
    assert_eq!(
        client.hover(&main, text, "Math::Sq|rt"),
        "15:30-15:34 System::Math\nfn Sqrt(d: f64) -> f64"
    );
    assert_eq!(client.definition(&main, text, "Math::Sq|rt"), "");

    // 標準ライブラリは、コンパイラに埋め込まれているものと同じファイルを、開けるようにする
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("library/std");
    for (place, file, declaration) in [
        ("map.in|sert", "collections.ad", "pub fn insert"),
        ("HashMap::ne|w", "collections.ad", "pub fn new"),
        ("Iterator for|", "", ""),
        ("for |Count", "main.ad", "struct Count"),
        ("|Iterator for", "iter.ad", "pub trait Iterator"),
        ("type It|em", "main.ad", "type Item"),
        ("Self::It|em", "main.ad", "type Item"),
        ("Opt|ion", "option.ad", "pub enum Option"),
        ("So|me", "option.ad", "Some"),
        ("prin|tln", "builtin.ad", "pub fn println"),
    ] {
        let found = client.definition(&main, text, place);
        let Some((name, range)) = found.split_once(' ') else {
            assert_eq!(declaration, "", "{place}");
            continue;
        };
        assert_eq!(name, file, "{place}");
        let source = match name {
            "main.ad" => text.to_string(),
            _ => {
                let copy = cache_dir().join("adelie/library/std").join(name);
                let copy = fs::read_to_string(copy).unwrap();
                assert_eq!(copy, fs::read_to_string(root.join(name)).unwrap());
                copy
            }
        };
        let (line, character) = range.split_once('-').unwrap().0.split_once(':').unwrap();
        let line = source.lines().nth(line.parse().unwrap()).unwrap();
        let (name_start, last) = (character.parse::<usize>().unwrap(), declaration.len());
        let before = &declaration[..declaration.rfind(' ').map_or(0, |i| i + 1)];
        let begin = name_start - before.len();
        assert_eq!(&line[begin..begin + last], declaration, "{place}");
    }

    // 書き込んだファイルを開いても、ライブラリの中だけで使える書き方を、誤りにしない
    let copy = cache_dir().join("adelie/library/std/builtin.ad");
    let source = fs::read_to_string(&copy).unwrap();
    client.open(&copy, &source);
    assert_eq!(client.hover(&copy, &source, "pub fn printl|n!"), "");
    client.change(&copy, 2, "'");
    assert_eq!(client.diagnostics_of(&copy).len(), 1);
    client.stop();
}

/// 変わった後の内容を調べ終わるまで、答えを待つ
#[test]
fn waiting_requests() {
    let text = |ty: &str| format!("fn main() {{ let a = f(); }}\nfn f() -> {ty} {{ f() }}\n");
    let dir = create("waiting_requests", &[("main.ad", &text("i32"))]);
    let main = dir.join("main.ad");
    let mut client = Client::start();
    client.open(&main, &text("i32"));
    for (version, ty) in (2..).zip(["bool", "string", "f64"]) {
        client.change(&main, version, &text(ty));
        let expect = format!("0:16-0:17 let a: {ty}");
        assert_eq!(client.hover(&main, &text(ty), "let |a"), expect);
    }
    // 尋ねた後に変わった場合と、取り消した場合
    client.change(&main, 5, &text("i32"));
    let params = position_params(&main, &text("i32"), "let |a");
    let old = client.send_request("textDocument/hover", params.clone());
    client.change(&main, 6, &text("u8"));
    let cancelled = client.send_request("textDocument/definition", params.clone());
    client.notify("$/cancelRequest", Json::object([("id", cancelled.clone())]));
    let code = |answer: Json| {
        answer
            .get("error")
            .unwrap()
            .get("code")
            .unwrap()
            .to_string()
    };
    assert_eq!(code(client.receive_answer(&cancelled)), "-32800");
    assert_eq!(client.receive_answer(&old).get("result"), Some(&Json::Null));

    let without_position = client.request("textDocument/hover", document(&main));
    assert_eq!(code(without_position), "-32602");
    let unknown = position_params(&dir.join("other.ad"), "a", "|a");
    assert_eq!(
        code(client.request("textDocument/hover", unknown)),
        "-32602"
    );

    client.change(&main, 7, &text("i32"));
    let waiting = client.send_request("textDocument/hover", params);
    client.notify("textDocument/didClose", document(&main));
    assert_eq!(
        client.receive_answer(&waiting).get("result"),
        Some(&Json::Null)
    );
    client.stop();
}

#[test]
fn formatting() {
    let dir = create("format", &[("main.ad", "")]);
    let path = dir.join("main.ad");
    let mut client = Client::start();
    let options = Json::object([("tabSize", 2usize.into()), ("insertSpaces", false.into())]);
    let Json::Object(mut params) = document(&path) else {
        panic!();
    };
    params.push(("options".to_string(), options));
    let params = Json::Object(params);
    client.open(&path, "fn main() {\nlet x=1;\n    println!(x);\n}\n");
    let result = client.request("textDocument/formatting", params.clone());
    assert_eq!(
        result.get("result").unwrap().to_string(),
        r#"[{"range":{"start":{"line":1,"character":0},"end":{"line":2,"character":0}},"newText":"    let x = 1;\u000a"}]"#
    );
    for (i, text) in ["fn main() {}\n", "fn main() {\n"].into_iter().enumerate() {
        client.change(&path, i + 2, text);
        let result = client.request("textDocument/formatting", params.clone());
        assert_eq!(result.get("result"), Some(&Json::Array(vec![])), "{text}");
    }
    client.stop();
}

/// リポジトリにあるプログラムを開いても、誤りは表示されない
#[test]
fn repository() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut client = Client::start();
    for path in [
        "examples/calculator/src/main.ad",
        "examples/modules/src/main.ad",
        "tests/modules/number.ad",
        // 普通のプログラムでは使えない書き方を含むので、字句解析だけを行う
        "library/std/vec.ad",
        "library/template/lib.ad",
    ] {
        let path = root.join(path);
        client.open(&path, &fs::read_to_string(&path).unwrap());
        assert_eq!(client.diagnostics_of(&path), NO_ERRORS, "{path:?}");
    }
    client.stop();
}
