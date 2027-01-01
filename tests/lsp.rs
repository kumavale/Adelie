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
    fn start() -> Self {
        Self::start_with(
            r#"{"workspaceEdit":{"documentChanges":true}}"#,
            r#"{"codeActionLiteralSupport":{"codeActionKind":{"valueSet":[""]}}}"#,
        )
    }

    /// `initialize`が終わるまで進める。引数は、ファイルの編集と直し方で、エディタが対応しているもの
    fn start_with(workspace: &str, code_action: &str) -> Self {
        let mut client = Self::spawn();
        let formats = r#"["markdown","plaintext"]"#;
        let params = [
            format!(r#""hover":{{"contentFormat":{formats}}}"#),
            format!(r#""completion":{{"completionItem":{{"documentationFormat":{formats}}}}}"#),
            r#""signatureHelp":{"signatureInformation":{"parameterInformation":{"labelOffsetSupport":true}}}"#
                .to_string(),
            r#""rename":{"prepareSupport":true}"#.to_string(),
            format!(r#""codeAction":{code_action}"#),
        ];
        let params = format!(
            r#"{{"processId":null,"capabilities":{{"workspace":{workspace},"textDocument":{{{}}}}}}}"#,
            params.join(",")
        );
        let result = client.request("initialize", Json::parse(&params).unwrap());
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
        let answer = self.request("textDocument/hover", position_params(path, text, place, []));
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
        let params = position_params(path, text, place, []);
        let answer = self.request("textDocument/definition", params);
        let result = answer.get("result").unwrap_or_else(|| panic!("{answer}"));
        if result == &Json::Null {
            return String::new();
        }
        format!("{} {}", file_name(result), show_range(result))
    }

    /// 同じものを指す名前がある、ファイルの名前と範囲
    #[track_caller]
    fn references(
        &mut self,
        path: &Path,
        text: &str,
        place: &str,
        has_declaration: bool,
    ) -> Vec<String> {
        let context = Json::object([("includeDeclaration", Json::Bool(has_declaration))]);
        let params = position_params(path, text, place, [("context", context)]);
        let answer = self.request("textDocument/references", params);
        let result = answer.get("result").unwrap_or_else(|| panic!("{answer}"));
        let show = |place| format!("{} {}", file_name(place), show_range(place));
        result.items().iter().map(show).collect()
    }

    /// 名前を変更した後の、変わったファイルの内容。変更できない場合は、その理由
    #[track_caller]
    fn rename(
        &mut self,
        files: &[(&Path, &str)],
        place: &str,
        new_name: &str,
    ) -> Result<Vec<String>, String> {
        let (path, text) = files[0];
        let params = position_params(path, text, place, [("newName", new_name.into())]);
        let answer = self.request("textDocument/rename", params);
        match answer.get("result") {
            Some(edit) => Ok(apply(edit, files)),
            None => Err(error_message(&answer)),
        }
    }

    /// `place`の誤りの、直し方の名前と編集
    #[track_caller]
    fn fixes(&mut self, path: &Path, text: &str, place: &str) -> Vec<(String, Json)> {
        let params = position_params(path, text, place, []);
        let position = params.get("position").unwrap();
        let range = [("start", position.clone()), ("end", position.clone())];
        let context = Json::object([("diagnostics", Json::Array(vec![]))]);
        let params = Json::object([
            ("textDocument", text_document(path)),
            ("range", Json::object(range)),
            ("context", context),
        ]);
        let answer = self.request("textDocument/codeAction", params);
        let actions = answer.get("result").unwrap().items().iter();
        let actions = actions.map(|action| {
            assert_eq!(action.get("kind"), Some(&"quickfix".into()));
            assert_eq!(action.get("diagnostics").unwrap().items().len(), 1);
            let title = action.get("title").unwrap().as_str().unwrap();
            (title.to_string(), action.get("edit").unwrap().clone())
        });
        actions.collect()
    }

    /// `text`に変えて、その中に書いた`$`の位置に書けるものを尋ねる。1つの候補は、`ラベル 宣言`になる。
    /// 何も表示しない場合は、空になる
    #[track_caller]
    fn complete(&mut self, path: &Path, text: &str) -> Vec<String> {
        let answer = self.ask_at_mark("textDocument/completion", path, text, []);
        let result = answer.get("result").unwrap_or_else(|| panic!("{answer}"));
        let items = result.items().iter().enumerate().map(|(i, item)| {
            let text = |key: &str| item.get(key).and_then(Json::as_str);
            assert_eq!(text("sortText"), Some(&*format!("{i:05}")), "{item}");
            let detail = text("detail").unwrap_or_default();
            format!("{} {detail}", text("label").unwrap())
                .trim_end()
                .to_string()
        });
        items.collect()
    }

    /// `text`に変えて、その中に書いた`$`の位置の、引数の表示を尋ねる。
    /// 選んだ関数の宣言で、書いている途中の仮引数を`[ ]`で囲む
    #[track_caller]
    fn signature(&mut self, path: &Path, text: &str) -> String {
        let answer = self.ask_at_mark("textDocument/signatureHelp", path, text, []);
        let result = answer.get("result").unwrap_or_else(|| panic!("{answer}"));
        let Some(signatures) = result.get("signatures") else {
            assert_eq!(result, &Json::Null);
            return String::new();
        };
        let index = |key: &str| result.get(key).and_then(Json::as_index);
        let signature = &signatures.items()[index("activeSignature").unwrap()];
        let label = signature.get("label").unwrap().as_str().unwrap();
        let Some(param) = index("activeParameter") else {
            return label.to_string();
        };
        let param = &signature.get("parameters").unwrap().items()[param];
        let range = param.get("label").unwrap().items().iter();
        let [start, end] = range.map(|end| end.as_index().unwrap()).collect::<Vec<_>>()[..] else {
            panic!("{param}");
        };
        let units = label.encode_utf16().collect::<Vec<_>>();
        let parts = [&units[..start], &units[start..end], &units[end..]];
        let [before, param, after] = parts.map(|part| String::from_utf16(part).unwrap());
        format!("{before}[{param}]{after}")
    }

    /// `text`に変えて、その中に1つだけ書いた`$`の位置について尋ねる
    #[track_caller]
    fn ask_at_mark<const N: usize>(
        &mut self,
        method: &str,
        path: &Path,
        text: &str,
        others: [(&str, Json); N],
    ) -> Json {
        let (before, after) = text.split_once('$').unwrap();
        let text = format!("{before}{after}");
        self.change(path, self.last_id + 2, &text);
        let position = [
            ("textDocument", text_document(path)),
            ("position", position_at(&text, before.len())),
        ];
        let params = position.into_iter().chain(others);
        self.request(method, Json::object(params))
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
    Json::object([("textDocument", text_document(path))])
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

/// `json`の`uri`のファイルの名前
fn file_name(json: &Json) -> &str {
    let uri = json.get("uri").unwrap().as_str().unwrap();
    uri.rsplit('/').next().unwrap()
}

#[track_caller]
fn error_message(answer: &Json) -> String {
    let error = answer.get("error").unwrap_or_else(|| panic!("{answer}"));
    assert_eq!(error.get("code").unwrap().to_string(), "-32803");
    error.get("message").unwrap().as_str().unwrap().to_string()
}

/// `WorkspaceEdit`の`edit`を適用した後の、変わったファイルの内容。`files`の順番に並べる
#[track_caller]
fn apply(edit: &Json, files: &[(&Path, &str)]) -> Vec<String> {
    let changes = edit.get("documentChanges").unwrap().items();
    let mut changed = vec![];
    for (path, text) in files {
        let is_same = |change: &&Json| {
            let document = change.get("textDocument").unwrap();
            document.get("uri") == Some(&(&*uri(path)).into())
        };
        let Some(change) = changes.iter().find(is_same) else {
            continue;
        };
        let mut text = text.to_string();
        // 後ろのものから適用して、前のものの位置がずれないようにする
        for edit in change.get("edits").unwrap().items().iter().rev() {
            let [start, end] = ["start", "end"].map(|end| {
                let position = edit.get("range").unwrap().get(end).unwrap();
                offset_of(&text, position)
            });
            text.replace_range(start..end, edit.get("newText").unwrap().as_str().unwrap());
        }
        changed.push(text);
    }
    assert_eq!(changed.len(), changes.len(), "{edit}");
    changed
}

/// `position_at`の逆
fn offset_of(text: &str, position: &Json) -> usize {
    let mut offsets = (0..=text.len()).filter(|offset| text.is_char_boundary(*offset));
    offsets
        .find(|offset| position_at(text, *offset) == *position)
        .unwrap()
}

/// 位置を指定する要求の引数。`place`は、`text`の中に1つだけある部分の、尋ねる位置に`|`を書いたもの
#[track_caller]
fn position_params<const N: usize>(
    path: &Path,
    text: &str,
    place: &str,
    others: [(&str, Json); N],
) -> Json {
    let (before, after) = place.split_once('|').unwrap();
    let name = format!("{before}{after}");
    let found = text.match_indices(&name);
    let [start] = found.map(|(i, _)| i).collect::<Vec<_>>()[..] else {
        panic!("`{place}` must be written once");
    };
    let position = [
        ("textDocument", text_document(path)),
        ("position", position_at(text, start + before.len())),
    ];
    Json::object(position.into_iter().chain(others))
}

fn text_document(path: &Path) -> Json {
    Json::object([("uri", (&*uri(path)).into())])
}

/// `text`の中の、バイト単位の位置`offset`
fn position_at(text: &str, offset: usize) -> Json {
    let before = &text[..offset];
    let line = before.rsplit('\n').next().unwrap();
    Json::object([
        ("line", before.matches('\n').count().into()),
        ("character", line.encode_utf16().count().into()),
    ])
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
        r#"{"textDocumentSync":{"openClose":true,"change":1,"save":true},"completionProvider":{"triggerCharacters":[".",":"]},"signatureHelpProvider":{"triggerCharacters":["(",","]},"hoverProvider":true,"definitionProvider":true,"referencesProvider":true,"renameProvider":true,"codeActionProvider":{"codeActionKinds":["quickfix"]},"documentFormattingProvider":true}"#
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
    let params = position_params(&main, &text("i32"), "let |a", []);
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
    let unknown = position_params(&dir.join("other.ad"), "a", "|a", []);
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

/// 書いている途中の場所に書けるもの
#[test]
fn completion() {
    let shapes = "/// 長方形
pub struct Rect { pub width: i32, height: i32 }

impl Rect {
    /// 正方形を作る。
    ///
    /// 大きさは変えられない
    pub fn square(size: i32) -> Rect { Rect { width: size, height: size } }
    pub fn area(&self) -> i32 { self.width * self.height }
    fn secret(&self) {}
}

pub enum Level { Low, High(i32) }

fn secret() {}
";
    let dir = create("completion", &[("main.ad", ""), ("shapes.ad", "")]);
    let main = dir.join("main.ad");
    let mut client = Client::start();
    client.open(&main, "");
    // まだ保存していないファイルの内容も使う
    client.open(&dir.join("shapes.ad"), shapes);
    let program = |body: &str| {
        format!(
            "mod shapes;
use shapes::{{Level, Rect}};

struct Local {{ id: i32, name: string }}

fn add(first: i32, second: i32) -> i32 {{ first + second }}

fn main() {{
    let rect = Rect::square(2);
    {body}
}}
"
        )
    };

    // 見えないものは含まない
    let low = ["High High(i32)", "Low Low"];
    for (body, expect) in [
        (
            "rect.$",
            &["width pub width: i32", "area pub fn area(&self) -> i32"][..],
        ),
        (
            "let n = rect.wi$dth + 1;",
            &["width pub width: i32", "area pub fn area(&self) -> i32"],
        ),
        // `self`を受け取るものは、後ろに並べる
        (
            "Rect::$",
            &[
                "square pub fn square(size: i32) -> Rect",
                "area pub fn area(&self) -> i32",
            ],
        ),
        (
            "shapes::$",
            &["Level pub enum Level", "Rect pub struct Rect"],
        ),
        ("let level = Level::$;", &low),
        ("match Level::Low { Level::$ }", &low),
        ("let a = Local { $ };", &["id id: i32", "name name: string"]),
        ("let a = Local { id: 1, $ };", &["name name: string"]),
        ("let Local { id, $ } = f();", &["name name: string"]),
        ("add(fi$: 1, second: 2);", &["first first: i32"]),
        ("println!(\"{$}\");", &["rect let rect: Rect"]),
        // 新しい名前と、コメントと、文字列
        ("let $", &[]),
        ("fn $", &[]),
        ("// rect.$", &[]),
        ("\"rect.$\";", &[]),
        ("rect.unknown.$", &[]),
    ] {
        assert_eq!(client.complete(&main, &program(body)), expect, "{body}");
    }

    // 近くにあるものから順番に並べて、最後に.NETのものを並べる
    let has_order = |found: &[String], names: &[&str]| {
        let found = found.iter().map(|item| item.split(' ').next().unwrap());
        let mut found = found.collect::<Vec<_>>();
        found.retain(|name| names.contains(name));
        found == names
    };
    for (body, order) in [
        (
            "let count = 1;\n    $",
            &[
                "count", "rect", "Level", "Local", "add", "main", "Option", "println!", "let",
                "match",
            ][..],
        ),
        (
            "let text = \"\";\n    text.$",
            &["len", "trim", "get_Length"],
        ),
        (
            "add(1, $)",
            &["rect", "second:", "add", "Some", "assert!", "if"],
        ),
        (
            "let v = Vec::from([1]);\n    v.$",
            &["first", "len", "push"],
        ),
        ("let a: $ = 1;", &["Level", "Local", "Option", "i32"]),
        ("use std::$", &["collections", "env", "json"]),
        ("use System::$", &["Console", "Math", "Text"]),
        ("let a = Vec::$", &["from", "new"]),
    ] {
        let found = client.complete(&main, &program(body));
        assert!(has_order(&found, order), "{body}: {found:#?}");
    }
    for (body, unknown) in [
        ("let a = $;", "let"),
        ("let a: $ = 1;", "add"),
        ("let a: $ = 1;", "rect"),
        ("add(1, $)", "first:"),
        ("$", "secret"),
        ("$\n    let later = 1;", "later"),
    ] {
        let found = client.complete(&main, &program(body));
        assert!(!found.is_empty(), "{body}");
        assert!(!has_order(&found, &[unknown]), "{body}: {found:#?}");
    }

    // 関数の外
    let derived = client.complete(&main, "#[derive($)]\nstruct A { n: i32 }\n");
    assert!(has_order(&derived, &["Clone", "Debug", "Eq"]));
    let items = client.complete(&main, "$\nfn main() {}\n");
    assert!(has_order(&items, &["fn", "struct", "use"]), "{items:#?}");
    let bound = "fn f<T: Display>(a: T) { a.$ }\nfn main() {}\n";
    let bound = client.complete(&main, bound);
    assert!(has_order(&bound, &["to_string"]), "{bound:#?}");
    let assoc = "fn f<I: Iterator>(a: I) -> I::$ {}\nfn main() {}\n";
    assert_eq!(client.complete(&main, assoc), ["Item type Item;"]);

    // 値が`Copy`の場合は、値を返す
    let text = "use std::collections::HashMap;
fn main() { let map = HashMap::new(); map.insert(\"a\", 1); map.$ }
";
    let found = client.complete(&main, text);
    for expect in [
        "get pub fn get(&self, key: &K) -> Option<V>",
        "keys pub fn keys(&self) -> IntoIter<K>",
    ] {
        assert!(found.iter().any(|item| item == expect), "{found:#?}");
    }

    // 説明と種類
    let answer = client.ask_at_mark("textDocument/completion", &main, &program("Rect::$"), []);
    let item = &answer.get("result").unwrap().items()[0];
    let docs = "正方形を作る。\n\n大きさは変えられない";
    let docs = Json::object([("kind", "markdown".into()), ("value", docs.into())]);
    assert_eq!(item.get("documentation"), Some(&docs));
    assert_eq!(item.get("kind"), Some(&3usize.into()));

    // 入力した直後に尋ねても、書けるものがない場所
    let typed = |client: &mut Client, trigger: &str, body: &str| {
        let context = [
            ("triggerKind", 2usize.into()),
            ("triggerCharacter", trigger.into()),
        ];
        let answer = client.ask_at_mark(
            "textDocument/completion",
            &main,
            &program(body),
            [("context", Json::object(context))],
        );
        !answer.get("result").unwrap().items().is_empty()
    };
    for (trigger, body, is_shown) in [
        (".", "rect.$", true),
        (":", "Rect::$", true),
        (":", "let a:$", false),
        (".", "let a = 1.$", false),
        (".", "for i in 0..$", false),
    ] {
        assert_eq!(typed(&mut client, trigger, body), is_shown, "{body}");
    }
    client.stop();
}

/// 書いている途中の、関数の引数の表示
#[test]
fn signatures() {
    let dir = create("signatures", &[("main.ad", "")]);
    let main = dir.join("main.ad");
    let mut client = Client::start();
    client.open(&main, "");
    let program = |body: &str| {
        format!(
            "use System::Math;

/// 面積
fn area(width: i32, height: i32) -> i32 {{ width * height }}

struct Rect {{ width: i32 }}
impl Rect {{ fn grow(&mut self, by: i32, times: i32 = 1) {{}} }}

enum Shape {{ Circle(f64) }}

fn main() {{
    let mut rect = Rect {{ width: 1 }};
    {body}
}}
"
        )
    };
    for (body, expect) in [
        ("area($)", "fn area([width: i32], height: i32) -> i32"),
        ("area($", "fn area([width: i32], height: i32) -> i32"),
        ("area(1$, 2)", "fn area([width: i32], height: i32) -> i32"),
        ("area(1, $2)", "fn area(width: i32, [height: i32]) -> i32"),
        ("area(1, 2, $)", "fn area(width: i32, [height: i32]) -> i32"),
        (
            "area(height: $)",
            "fn area(width: i32, [height: i32]) -> i32",
        ),
        (
            "area(height: 1, $)",
            "fn area([width: i32], height: i32) -> i32",
        ),
        (
            "area((1, $), 2)",
            "fn area([width: i32], height: i32) -> i32",
        ),
        (
            "area(area(1, 2), $)",
            "fn area(width: i32, [height: i32]) -> i32",
        ),
        (
            "rect.grow($)",
            "fn grow(&mut self, [by: i32], times: i32 = 1)",
        ),
        (
            "Rect::grow($)",
            "fn grow([&mut self], by: i32, times: i32 = 1)",
        ),
        ("Shape::Circle($)", "Circle([f64])"),
        ("let f = |a: i32| a;\n    f($)", "let f: fn([i32]) -> i32"),
        ("println!(\"{}\", $)", "pub fn println!([..])"),
        ("Math::Max(1.5, $)", "fn Max(val1: f64, [val2: f64]) -> f64"),
        // 既に書いた引数の型から選ぶ
        (
            "Math::Max(1.5, unknown$)",
            "fn Max(val1: f64, [val2: f64]) -> f64",
        ),
        ("area(1, 2)$", ""),
        ("area$(1, 2)", ""),
        ("unknown($)", ""),
        ("(1, $)", ""),
        ("area(1, { $ })", ""),
    ] {
        assert_eq!(client.signature(&main, &program(body)), expect, "{body}");
    }
    let help = client.ask_at_mark("textDocument/signatureHelp", &main, &program("area($)"), []);
    let signature = &help
        .get("result")
        .unwrap()
        .get("signatures")
        .unwrap()
        .items()[0];
    let docs = Json::object([("kind", "plaintext".into()), ("value", "面積".into())]);
    assert_eq!(signature.get("documentation"), Some(&docs));
    client.stop();
}

/// 続けて尋ねた場合は、最後のものだけに答える。取り消した場合と、閉じた場合も、残さない
#[test]
fn successive_completions() {
    let text = "struct A { n: i32 }\nfn f(a: A) { a. }\nfn main() {}\n";
    let dir = create("successive_completions", &[("main.ad", text)]);
    let main = dir.join("main.ad");
    let mut client = Client::start();
    client.open(&main, text);
    let params = position_params(&main, text, "a.|", []);
    let completion = "textDocument/completion";
    let ids = (0..20)
        .map(|_| client.send_request(completion, params.clone()))
        .collect::<Vec<_>>();
    let signature = client.send_request("textDocument/signatureHelp", params.clone());
    let mut answered = vec![];
    while answered.len() <= ids.len() {
        let message = client.receive();
        if let Some(id) = message.get("id") {
            let result = message.get("result").unwrap();
            answered.push((id.clone(), !result.items().is_empty()));
        }
    }
    answered.sort_by_key(|(id, _)| id.as_index());
    assert_eq!(answered.pop(), Some((signature, false)));
    assert_eq!(answered.pop(), Some((ids[19].clone(), true)));
    // 先に調べ始めたものには、答えることもある
    let (_, others) = answered.split_first().unwrap();
    assert!(others.iter().filter(|(_, is_shown)| *is_shown).count() <= 1);

    // 名前の続きを書いた場合は答えて、先に進んだ場合は答えない
    for (version, name, is_shown) in [(2, "n", true), (3, "n;", false)] {
        client.change(&main, version * 2, text);
        let id = client.send_request(completion, params.clone());
        let text = text.replace("a. ", &format!("a.{name} "));
        client.change(&main, version * 2 + 1, &text);
        let result = client.receive_answer(&id);
        let result = result.get("result").unwrap();
        assert_eq!(!result.items().is_empty(), is_shown, "{name}");
    }
    client.change(&main, 8, text);

    let second = client.send_request("textDocument/signatureHelp", params.clone());
    client.notify("$/cancelRequest", Json::object([("id", second.clone())]));
    let cancelled = client.receive_answer(&second);
    let code = cancelled.get("error").and_then(|error| error.get("code"));
    assert_eq!(code, Some(&Json::parse("-32800").unwrap()));
    client.close(&main);
    let after = client.request(completion, params);
    let code = after.get("error").and_then(|error| error.get("code"));
    assert_eq!(code, Some(&Json::parse("-32602").unwrap()));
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

/// 同じものを指す名前の一覧
#[test]
fn references() {
    let main = "\
mod shape;
use shape::{Area, Square as Tile};

struct Circle { r: f64 }
impl Area for Circle {
    fn area(&self) -> f64 { self.r * self.r * 3.0 }
}

fn twice<T: Area>(item: &T) -> f64 {
    item.area() * 2.0
}

fn main() {
    let r = 1.0;
    let circle = Circle { r };
    assert_eq!(circle.area(), 3.0);
    println!(\"{r} {}\", twice(&circle));
    println!(\"{}\", Tile { size: 2.0 }.area());
    let text = System::Text::StringBuilder {};
    text.Append(1);
    text.Append(2);
}
";
    let shape = "\
pub trait Area {
    fn area(&self) -> f64;
}

pub struct Square { pub size: f64 }
impl Area for Square {
    fn area(&self) -> f64 { self.size * self.size }
}
";
    let dir = create(
        "references",
        &[
            ("adelie.toml", ""),
            ("src/main.ad", main),
            ("src/shape.ad", shape),
        ],
    );
    let main_path = dir.join("src/main.ad");
    let mut client = Client::start();
    client.open(&main_path, main);
    assert_eq!(client.diagnostics_of(&main_path), NO_ERRORS);

    let mut find = |place: &str| client.references(&main_path, main, place, true);
    // 開いていないファイルの中のものも含む
    assert_eq!(
        find("use shape::{|Area"),
        [
            "main.ad 1:12-1:16",
            "main.ad 4:5-4:9",
            "main.ad 8:12-8:16",
            "shape.ad 0:10-0:14",
            "shape.ad 5:5-5:9",
        ]
    );
    // 別の名前で使っているものも含む
    assert_eq!(
        find("Square as |Tile"),
        [
            "main.ad 1:18-1:24",
            "main.ad 1:28-1:32",
            "main.ad 17:19-17:23",
            "shape.ad 4:11-4:17",
            "shape.ad 5:14-5:20",
        ]
    );
    // 変数とフィールドの両方を指す`r`からは、変数を探す
    assert_eq!(
        find("Circle { |r };"),
        [
            "main.ad 13:8-13:9",
            "main.ad 14:26-14:27",
            "main.ad 16:15-16:16"
        ]
    );
    assert_eq!(
        find("struct Circle { |r"),
        [
            "main.ad 3:16-3:17",
            "main.ad 5:33-5:34",
            "main.ad 5:42-5:43",
            "main.ad 14:26-14:27",
        ]
    );
    // .NETのもの
    assert_eq!(
        find("text.|Append(1)"),
        ["main.ad 19:9-19:15", "main.ad 20:9-20:15"]
    );
    // トレイトの関数からは、それを実装する全ての関数も探す
    let of_trait = [
        "main.ad 5:7-5:11",
        "main.ad 9:9-9:13",
        "main.ad 15:22-15:26",
        "main.ad 17:38-17:42",
        "shape.ad 1:7-1:11",
        "shape.ad 6:7-6:11",
    ];
    assert_eq!(find("item.|area()"), of_trait);
    // `impl`の関数からは、トレイトの関数と、それを呼び出している場所も探す
    assert_eq!(
        find("circle.|area()"),
        [of_trait[0], of_trait[1], of_trait[2], of_trait[4]]
    );
    assert_eq!(find("|fn main"), NO_ERRORS);

    let without_declaration = client.references(&main_path, main, "item.|area()", false);
    assert_eq!(without_declaration, [of_trait[1], of_trait[2], of_trait[3]]);
    client.stop();
}

/// 名前の変更
#[test]
fn renaming() {
    let main = "\
mod shape;
use shape::{Area, Square as Tile};

/// 円
struct Circle { r: f64, x: i32 }
impl Area for Circle {
    type Unit = f64;
    fn area(&self) -> f64 { self.r * self.r * 3.0 }
}

fn show(name: string, r: f64 = 1.0) { println!(\"{name}🐧: {r:.1}\"); }

fn main() {
    let (r, x) = (1.0, 2);
    let circle = Circle { r, x };
    let Circle { x: n, r: radius } = &circle;
    println!(\"{n} {radius}\");
    let y = x + 1;
    show(name: \"a\", r: circle.area());
    println!(\"{y}\");
    let _tile = Tile { size: 2.0 };
    let _text = System::Text::StringBuilder {};
}
";
    let shape = "\
pub trait Area {
    type Unit;
    fn area(&self) -> Self::Unit;
}

pub struct Square { pub size: f64 }
impl Area for Square {
    type Unit = f64;
    fn area(&self) -> Self::Unit { self.size * self.size }
}
";
    let dir = create(
        "renaming",
        &[
            ("adelie.toml", ""),
            ("src/main.ad", main),
            ("src/shape.ad", "// 保存した内容"),
        ],
    );
    let [main_path, shape_path] = ["src/main.ad", "src/shape.ad"].map(|name| dir.join(name));
    let mut client = Client::start();
    // 保存していない内容を変更する
    client.open(&shape_path, shape);
    client.open(&main_path, main);
    let errors = client.diagnostics(2);
    assert_eq!(errors["main.ad"], NO_ERRORS);
    assert_eq!(errors["shape.ad"], NO_ERRORS);
    let files = [(&*main_path, main), (&*shape_path, shape)];

    for (place, new_name, new) in [
        // 文字列の中と、`name:`を付けた引数
        (
            "show(|name: string",
            "title",
            vec![
                ("name: string", "title: string"),
                ("{name}", "{title}"),
                ("name: \"a", "title: \"a"),
            ],
        ),
        (
            "r|: f64 =",
            "value",
            vec![
                ("r: f64 =", "value: f64 ="),
                ("{r:", "{value:"),
                ("r: circle", "value: circle"),
            ],
        ),
        // 変数とフィールドの両方を指すもの
        (
            "let (r, |x)",
            "width",
            vec![
                ("(r, x)", "(r, width)"),
                ("{ r, x };", "{ r, x: width };"),
                ("= x +", "= width +"),
            ],
        ),
        (
            "f64, |x: i32",
            "width",
            vec![
                ("f64, x:", "f64, width:"),
                ("{ r, x };", "{ r, width: x };"),
                ("x: n,", "width: n,"),
            ],
        ),
        (
            "as |Tile",
            "Floor",
            vec![("as Tile", "as Floor"), ("Tile {", "Floor {")],
        ),
        (
            "|radius }",
            "r_",
            vec![("radius }", "r_ }"), ("{radius}", "{r_}")],
        ),
        // 名前の後ろの位置でもよい
        (
            "struct Circle| {",
            "Disc",
            vec![
                ("struct Circle", "struct Disc"),
                ("for Circle", "for Disc"),
                ("= Circle {", "= Disc {"),
                ("let Circle", "let Disc"),
            ],
        ),
    ] {
        let mut expect = main.to_string();
        for (old, new) in new {
            assert_eq!(expect.matches(old).count(), 1, "{old}");
            expect = expect.replace(old, new);
        }
        let params = position_params(&main_path, main, place, []);
        let prepared = client.request("textDocument/prepareRename", params);
        assert!(prepared.get("result").is_some(), "{prepared}");
        let changed = client.rename(&files, place, new_name);
        assert_eq!(changed.unwrap(), [expect], "{place}");
    }
    // トレイトの関数は、それを実装する全ての関数と一緒に変更する
    let replace = |old: &str, new: &str| [main, shape].map(|text| text.replace(old, new));
    for place in ["circle.|area()", "fn |area(&self)"] {
        let changed = client.rename(&files, place, "size_of");
        assert_eq!(changed.unwrap(), replace("area(", "size_of("));
    }
    let changed = client.rename(&files, "type |Unit", "Size").unwrap();
    assert_eq!(changed, replace("Unit", "Size"));
    assert_eq!(client.rename(&files, "let |y = x", "y").unwrap(), [""; 0]);

    for (place, new_name, reason) in [
        ("|fn main", "a", "there is no name that can be renamed here"),
        (
            "&|self) -> f64",
            "a",
            "`self` is a keyword, so it cannot be renamed",
        ),
        (
            "mod |shape;",
            "a",
            "the name of the module `shape` comes from `shape.ad`, so it cannot be renamed here",
        ),
        (
            "name: |string",
            "a",
            "there is no name that can be renamed here",
        ),
        (
            "|println!(\"{y}",
            "a",
            "`println` is declared in the standard library, so it cannot be renamed",
        ),
        (
            "Text::|StringBuilder",
            "a",
            "`StringBuilder` is declared in a .NET library, so it cannot be renamed",
        ),
        (
            "let |y = x",
            "",
            "`` is not a valid name. Use only ASCII letters, digits and `_`",
        ),
        (
            "let |y = x",
            "1y",
            "`1y` is not a valid name. Use only ASCII letters, digits and `_`",
        ),
        (
            "let |y = x",
            "a b",
            "`a b` is not a valid name. Use only ASCII letters, digits and `_`",
        ),
        (
            "let |y = x",
            "円",
            "`円` is not a valid name. Use only ASCII letters, digits and `_`",
        ),
        (
            "let |y = x",
            "match",
            "`match` is a keyword, so it cannot be used as a name",
        ),
        (
            "let |y = x",
            "_",
            "`_` is a keyword, so it cannot be used as a name",
        ),
        // 意味が変わるもの
        (
            "let |y = x",
            "circle",
            "renaming it to `circle` causes an error at main.ad:19: no method named `area` found for type `i32` in the current scope",
        ),
        (
            "let (r, |x)",
            "r",
            "renaming it to `r` causes an error at main.ad:14: the variable `r` is declared more than once in the same pattern",
        ),
        (
            "struct |Circle",
            "Area",
            "renaming it to `Area` causes an error at main.ad:2: the name `Area` is defined multiple times",
        ),
        (
            "fn |show(",
            "main",
            "renaming it to `main` causes an error at main.ad:11: `main` cannot take arguments",
        ),
        (
            "struct |Circle",
            "i32",
            "`i32` is a keyword, so it cannot be used as a name",
        ),
    ] {
        let changed = client.rename(&files, place, new_name);
        assert_eq!(changed.unwrap_err(), reason, "{place}");
    }
    client.stop();
}

/// 誤りのあるプログラムや、他のプログラムも使うものの名前の変更
#[test]
fn renaming_in_other_programs() {
    let library = "pub fn size() -> i32 { 1 }\n";
    let app = "use Sizes::size;\n\nfn main() { assert_eq!(size(), 1); }\n";
    let single = "\
fn main() {
    let (a, b) = (1, 2);
    assert_eq!(a, b - 1);
    let c: i32 = \"\";
    c.unknown(b);
}
extern { class Library { } }
";
    let dir = create(
        "renaming in other programs",
        &[
            (
                "app/adelie.toml",
                "[dependencies]\n\"Sizes\" = { path = \"../sizes\" }\n",
            ),
            ("app/src/main.ad", app),
            ("sizes/adelie.toml", ""),
            ("sizes/src/lib.ad", library),
            ("single.ad", single),
        ],
    );
    let [app_path, library_path, single_path] =
        ["app/src/main.ad", "sizes/src/lib.ad", "single.ad"].map(|name| dir.join(name));
    // ファイルのバージョンを付けられないエディタ
    let mut client = Client::start_with("{}", "{}");
    client.open(&library_path, library);
    client.open(&app_path, app);
    assert_eq!(client.diagnostics(2).len(), 2);
    let params = position_params(
        &library_path,
        library,
        "fn |size",
        [("newName", "len".into())],
    );
    let answer = client.request("textDocument/rename", params).to_string();
    let edit = |line: usize, start: usize| {
        format!(
            r#"{{"range":{{"start":{{"line":{line},"character":{start}}},"end":{{"line":{line},"character":{}}}}},"newText":"len"}}"#,
            start + 4
        )
    };
    let expect = format!(
        r#""result":{{"changes":{{"{}":[{},{}],"{}":[{}]}}}}"#,
        uri(&app_path),
        edit(0, 11),
        edit(2, 23),
        uri(&library_path),
        edit(0, 7),
    );
    assert!(answer.contains(&expect), "{answer}\n{expect}");
    client.stop();

    let mut client = Client::start();
    client.open(&single_path, single);
    assert_eq!(client.diagnostics_of(&single_path).len(), 1);
    let files = [(&*single_path, single)];
    for (place, new_name, expect) in [
        (
            "let (|a",
            "x",
            Ok(single.replace("(a,", "(x,").replace("!(a", "!(x")),
        ),
        // 誤りにはならないが、意味が変わる
        (
            "let |c",
            "b",
            Err("renaming it to `b` changes what the name at single.ad:5 refers to"),
        ),
        (
            "class |Library",
            "x",
            Err(
                "`Library` is declared in `extern` with the name in the .NET library, so it cannot be renamed",
            ),
        ),
    ] {
        let changed = client.rename(&files, place, new_name);
        let changed = changed.map(|files| files.concat());
        assert_eq!(changed, expect.map_err(str::to_string), "{place}");
    }
    // 調べている間に変わった場合は、変更しない
    let params = position_params(&single_path, single, "let (|a", [("newName", "x".into())]);
    let id = client.send_request("textDocument/rename", params.clone());
    client.change(&single_path, 2, "fn main() {}\n");
    assert_eq!(
        error_message(&client.receive_answer(&id)),
        "the files were changed. Try again"
    );
    client.change(&single_path, 3, single);
    let id = client.send_request("textDocument/rename", params);
    client.notify("$/cancelRequest", Json::object([("id", id.clone())]));
    let answer = client.receive_answer(&id).to_string();
    assert!(answer.contains("-32800"), "{answer}");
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

/// 誤りの直し方
#[test]
fn fixes() {
    let main = "\
mod shape;

fn copy(point: &shape::Point) -> shape::Point { *point }

fn main() {
    let name = \"🐧\"; println!(nane);
    let size = 1..10;
    for i in size { println!(\"{i}\"); }
}

fn other() { 1.unknown(); }
";
    let shape = "\
// 図形

pub struct Point { pub x: i32 }
";
    let dir = create(
        "fixes",
        &[
            ("adelie.toml", ""),
            ("src/main.ad", main),
            ("src/shape.ad", shape),
        ],
    );
    let [main_path, shape_path] = ["src/main.ad", "src/shape.ad"].map(|name| dir.join(name));
    let mut client = Client::start();
    client.open(&main_path, main);
    client.diagnostics(1);
    let files = [(&*main_path, main), (&*shape_path, shape)];
    // 範囲の書き方の誤りがあるので、名前はまだ調べられていない
    let found = client.fixes(&main_path, main, "1|..10");
    let found = found
        .iter()
        .map(|(title, edit)| (&**title, apply(edit, &files)));
    assert_eq!(
        found.collect::<Vec<_>>(),
        [
            (
                "Change `..` to `..<`",
                vec![main.replace("1..10", "1..<10")]
            ),
            (
                "Change `..` to `..<=`",
                vec![main.replace("1..10", "1..<=10")]
            ),
        ]
    );
    assert_eq!(client.fixes(&main_path, main, "|nane"), []);

    let fixed = main.replace("1..10", "1..<10");
    client.change(&main_path, 2, &fixed);
    let files = [(&*main_path, &*fixed), (&*shape_path, shape)];
    // 変えた後は、調べ直してから答える。誤りと同じ行の、他の場所でもよい
    for place in ["nane|)", "le|t name"] {
        let found = client.fixes(&main_path, &fixed, place);
        let [(title, edit)] = &found[..] else {
            panic!("{found:?}");
        };
        assert_eq!(title, "Change `nane` to `name`");
        assert_eq!(apply(edit, &files), [fixed.replace("nane", "name")]);
    }
    // 直し方が分からない誤り
    assert_eq!(client.fixes(&main_path, &fixed, "1.|unknown"), []);

    let fixed = fixed.replace("nane", "name").replace("1.unknown();", "");
    client.change(&main_path, 3, &fixed);
    // 他のファイルの編集
    let files = [(&*main_path, &*fixed), (&*shape_path, shape)];
    let found = client.fixes(&main_path, &fixed, "*|point }");
    let titles = found.iter().map(|(title, _)| &**title);
    assert_eq!(
        titles.collect::<Vec<_>>(),
        ["Add `#[derive(Copy)]` to `Point`"]
    );
    let expect = shape.replace("pub struct", "#[derive(Copy)]\npub struct");
    assert_eq!(apply(&found[0].1, &files), [expect]);
    client.stop();

    // コマンドとしてだけ受け取れるエディタ
    let mut client = Client::start_with("{}", "{}");
    client.open(&main_path, main);
    client.diagnostics(1);
    assert_eq!(client.fixes(&main_path, main, "1|..10"), []);
    client.stop();
}
