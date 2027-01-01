//! エディタに誤りを表示する、言語サーバー
//!
//! Language Server Protocolで、標準入出力を使ってエディタと通信する。
//! <https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/>
//!
//! - ファイルを開いただけで、他の人が書いたプログラムを調べることになるので、ネットワークの使用、
//!   ファイルへの書き込み、他のプログラムの起動をしない
//! - 変更するたびに、プログラムの全体を`worker`で調べ直す
//! - 構文や型などの一覧は持たず、全てコンパイラの結果を使う

mod message;
mod position;
mod project;
mod uri;
mod worker;

use crate::error::{Errors, print_line, printable};
use crate::formatter::files::format_text;
use crate::json::Json;
use crate::lsp::message::{
    INTERNAL_ERROR, INVALID_PARAMS, INVALID_REQUEST, METHOD_NOT_FOUND, PARSE_ERROR,
    SERVER_NOT_INITIALIZED,
};
use crate::lsp::project::OpenedFile;
use crate::lsp::worker::{Diagnostic, Request, Response};
use crate::network::check_links;
use crate::source::{EditedFiles, canonicalize};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::io::{self, IsTerminal, stdin, stdout};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::Arc;
use std::sync::mpsc::{Receiver, RecvTimeoutError, Sender, channel};
use std::thread;
use std::time::{Duration, Instant};

/// 入力が止まってから、調べ始めるまでの時間。文字を入力するたびに調べるのを防ぐ
const DELAY: Duration = Duration::from_millis(200);

/// エディタが、正しい手順で終了させなかった場合の終了コード
const FAILURE: i32 = 1;

enum Event {
    /// エディタからのメッセージ。JSONに誤りがある場合は`None`
    Message(Option<Json>),
    /// 入力が終わったか、読めなくなった
    Closed(io::Result<()>),
    Checked(Response),
}

/// エディタから`exit`が届くまで続けて、終了コードを返す
pub fn run() -> i32 {
    if stdin().is_terminal() {
        print_line("waiting for the messages of an editor: this command is started by editors");
    }
    let (sender, events) = channel();
    let respond = sender.clone();
    let worker = worker::start(move |response| drop(respond.send(Event::Checked(response))));
    let result = worker.and_then(|worker| {
        thread::Builder::new()
            .name("reader".to_string())
            .spawn(move || read_messages(&sender))?;
        Server::new(worker).run(&events)
    });
    result.unwrap_or_else(|e| {
        print_line(&printable(&format!("the language server stopped: {e}")));
        FAILURE
    })
}

fn read_messages(events: &Sender<Event>) {
    let mut input = stdin().lock();
    loop {
        let event = match message::read(&mut input) {
            Ok(Some(message)) => Event::Message(message),
            Ok(None) => Event::Closed(Ok(())),
            Err(e) => Event::Closed(Err(e)),
        };
        let is_closed = matches!(event, Event::Closed(_));
        if events.send(event).is_err() || is_closed {
            return;
        }
    }
}

/// 開いているファイル
struct Document {
    version: Json,
    text: Arc<str>,
    /// ディスクにあるファイルではない場合は`None`
    file: Option<OpenedFile>,
}

/// エディタに送った、1つのファイルの誤り
#[derive(PartialEq)]
struct Published {
    version: Option<Json>,
    diagnostics: Vec<Diagnostic>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum State {
    Started,
    Initialized,
    /// `shutdown`が届いた後
    ShutDown,
}

struct Server {
    worker: Sender<Request>,
    state: State,
    /// キーは、エディタが使っているURI
    documents: HashMap<String, Document>,
    /// 前回調べ始めてから、変わったか保存したファイル
    changed: HashSet<PathBuf>,
    /// 次に調べ始める時刻。変わっていない場合は`None`
    next_check: Option<Instant>,
    is_checking: bool,
    /// キーはURI
    published: HashMap<String, Published>,
}

/// 要求に答えられない理由
struct Failure(i32, String);

impl Server {
    fn new(worker: Sender<Request>) -> Self {
        Server {
            worker,
            state: State::Started,
            documents: HashMap::new(),
            changed: HashSet::new(),
            next_check: None,
            is_checking: false,
            published: HashMap::new(),
        }
    }

    fn run(&mut self, events: &Receiver<Event>) -> io::Result<i32> {
        loop {
            let next_check = self.next_check.filter(|_| !self.is_checking);
            let event = match next_check {
                // 届いているメッセージを先に処理して、最も新しい内容を調べる
                Some(time) => events.recv_timeout(time.saturating_duration_since(Instant::now())),
                None => events.recv().map_err(|_| RecvTimeoutError::Disconnected),
            };
            match event {
                Ok(Event::Message(Some(message))) => {
                    if let Some(status) = self.receive(&message)? {
                        return Ok(status);
                    }
                }
                Ok(Event::Message(None)) => {
                    let failure = Failure(PARSE_ERROR, "the message is not valid JSON".to_string());
                    answer(Json::Null, Err(failure))?;
                }
                Ok(Event::Closed(result)) => return result.map(|()| FAILURE),
                Ok(Event::Checked(response)) => {
                    self.is_checking = false;
                    self.publish(&response)?;
                }
                Err(RecvTimeoutError::Timeout) => self.start_check()?,
                Err(RecvTimeoutError::Disconnected) => return Ok(FAILURE),
            }
        }
    }

    /// メッセージを1つ処理する。終了する場合は、終了コードを返す
    fn receive(&mut self, message: &Json) -> io::Result<Option<i32>> {
        let id = message.get("id").filter(|id| **id != Json::Null);
        let Some(method) = message.get("method").and_then(Json::as_str) else {
            // このサーバーは要求を送らないので、返事が届くこともない
            let failure = Failure(INVALID_REQUEST, "`method` is not found".to_string());
            answer(id.cloned().unwrap_or(Json::Null), Err(failure))?;
            return Ok(None);
        };
        let params = message.get("params").unwrap_or(&Json::Null);
        if let Some(id) = id {
            answer(id.clone(), self.request(method, params))?;
            return Ok(None);
        }
        if method == "exit" {
            let is_expected = self.state == State::ShutDown;
            return Ok(Some(if is_expected { 0 } else { FAILURE }));
        }
        if self.state == State::Initialized {
            self.notify(method, params);
        }
        Ok(None)
    }

    /// 返事が必要なもの
    fn request(&mut self, method: &str, params: &Json) -> Result<Json, Failure> {
        match (self.state, method) {
            (State::Started, "initialize") => {
                self.state = State::Initialized;
                Ok(initialize())
            }
            (State::Started, _) => Err(Failure(
                SERVER_NOT_INITIALIZED,
                "`initialize` must be sent first".to_string(),
            )),
            (State::Initialized, "shutdown") => {
                self.state = State::ShutDown;
                Ok(Json::Null)
            }
            (State::Initialized, "textDocument/formatting") => self.format(params),
            (State::ShutDown, _) | (_, "initialize") => Err(Failure(
                INVALID_REQUEST,
                format!("`{method}` cannot be used now"),
            )),
            _ => Err(Failure(
                METHOD_NOT_FOUND,
                format!("`{method}` is not supported"),
            )),
        }
    }

    /// 返事が必要ないもの。対応していないものや、誤りがあるものは無視する
    fn notify(&mut self, method: &str, params: &Json) {
        let document = params.get("textDocument").unwrap_or(&Json::Null);
        let Some(uri) = document.get("uri").and_then(Json::as_str) else {
            return;
        };
        let version = || document.get("version").cloned().unwrap_or(Json::Null);
        match method {
            "textDocument/didOpen" => {
                let Some(text) = document.get("text").and_then(Json::as_str) else {
                    return;
                };
                let opened = Document {
                    version: version(),
                    text: text.into(),
                    file: find_file(uri),
                };
                self.documents.insert(uri.to_string(), opened);
                self.check_after(uri, Duration::ZERO);
            }
            "textDocument/didChange" => {
                // 内容の全体が届くように、`initialize`で指定している
                let changes = params.get("contentChanges").map(Json::items);
                let text = (changes.unwrap_or_default().last())
                    .and_then(|change| change.get("text")?.as_str());
                if let (Some(document), Some(text)) = (self.documents.get_mut(uri), text) {
                    document.version = version();
                    document.text = text.into();
                    self.check_after(uri, DELAY);
                }
            }
            // `adelie.toml`や、ライブラリなどが変わっていることもあるので、調べ直す
            "textDocument/didSave" => self.check_after(uri, Duration::ZERO),
            "textDocument/didClose" => {
                self.check_after(uri, Duration::ZERO);
                self.documents.remove(uri);
            }
            _ => (),
        }
    }

    /// `uri`のファイルを含むプログラムを、`delay`の後に調べる
    fn check_after(&mut self, uri: &str, delay: Duration) {
        let document = self.documents.get(uri);
        if let Some(file) = document.and_then(|document| document.file.as_ref()) {
            self.changed.insert(file.key.clone());
            self.next_check = Some(Instant::now() + delay);
        }
    }

    fn start_check(&mut self) -> io::Result<()> {
        self.next_check = None;
        self.is_checking = true;
        let files = self.documents.values().filter_map(|document| {
            let file = document.file.as_ref()?;
            Some((file, &document.text))
        });
        let mut opened = files
            .clone()
            .map(|(file, _)| file.clone())
            .collect::<Vec<_>>();
        opened.sort_by(|a, b| a.path.cmp(&b.path));
        let edited = files.map(|(file, text)| (file.key.clone(), Arc::clone(text)));
        let request = Request {
            opened,
            edited: EditedFiles(edited.collect()),
            changed: std::mem::take(&mut self.changed),
        };
        let result = self.worker.send(request);
        result.map_err(|_| io::Error::other("the thread that checks the programs stopped"))
    }

    /// 前回送ったものから変わった誤りを、エディタに送る
    fn publish(&mut self, response: &Response) -> io::Result<()> {
        let mut last = std::mem::take(&mut self.published);
        let mut opened = HashSet::new();
        let mut published = vec![];
        for (uri, document) in &self.documents {
            let Some(file) = &document.file else { continue };
            opened.insert(&file.key);
            if self.changed.contains(&file.key) {
                // 調べている間に変わったので、位置が合わない。調べ直した後に送る
                self.published.extend(last.remove_entry(uri));
                continue;
            }
            let of_document = Published {
                version: Some(document.version.clone()),
                diagnostics: response.get(&file.key).cloned().unwrap_or_default(),
            };
            published.push((uri.clone(), of_document));
        }
        for (path, diagnostics) in response {
            if !opened.contains(path) {
                let of_file = Published {
                    version: None,
                    diagnostics: diagnostics.clone(),
                };
                published.push((uri::from_path(path), of_file));
            }
        }
        for (uri, of_file) in published {
            if last.remove(&uri).as_ref() != Some(&of_file) {
                send_diagnostics(&uri, &of_file)?;
            }
            self.published.insert(uri, of_file);
        }
        // 誤りがなくなったファイルと、閉じたファイル
        for (uri, mut of_file) in last {
            if !of_file.diagnostics.is_empty() {
                of_file = Published {
                    version: None,
                    diagnostics: vec![],
                };
                send_diagnostics(&uri, &of_file)?;
            }
        }
        Ok(())
    }

    /// 整形するための編集。字句解析の誤りがある場合は、何もしない
    fn format(&self, params: &Json) -> Result<Json, Failure> {
        let uri = params
            .get("textDocument")
            .and_then(|document| document.get("uri")?.as_str());
        let document = uri.and_then(|uri| self.documents.get(uri));
        let document =
            document.ok_or_else(|| Failure(INVALID_PARAMS, "the file is not open".to_string()))?;
        let errors = Rc::new(RefCell::new(Errors::new()));
        let path = document.file.as_ref().map_or("", |file| &file.path);
        let text = document.text.to_string();
        match catch_unwind(AssertUnwindSafe(|| format_text(path, text, &errors))) {
            Ok(Ok(formatted)) => {
                let edit = formatted.and_then(|new| position::edit(&document.text, &new));
                Ok(Json::Array(edit.into_iter().collect()))
            }
            Ok(Err(failure)) => Err(Failure(INTERNAL_ERROR, printable(&failure.message))),
            Err(_) => Err(Failure(INTERNAL_ERROR, "the formatter crashed".to_string())),
        }
    }
}

/// `uri`が指す、ディスクにあるファイル
fn find_file(uri: &str) -> Option<OpenedFile> {
    let path = uri::to_path(uri)?;
    check_links(Path::new(&path)).ok()?;
    let key = canonicalize(&path);
    Some(OpenedFile { path, key })
}

/// 対応している機能
fn initialize() -> Json {
    let sync = Json::object([
        ("openClose", true.into()),
        // 変更するたびに、内容の全体を送る
        ("change", 1usize.into()),
        ("save", true.into()),
    ]);
    let capabilities = Json::object([
        ("textDocumentSync", sync),
        ("documentFormattingProvider", true.into()),
    ]);
    let info = Json::object([
        ("name", "adelie".into()),
        ("version", env!("ADELIE_VERSION").into()),
    ]);
    Json::object([("capabilities", capabilities), ("serverInfo", info)])
}

fn answer(id: Json, result: Result<Json, Failure>) -> io::Result<()> {
    let result = match result {
        Ok(result) => ("result", result),
        Err(Failure(code, message)) => {
            let code = f64::from(code).into();
            let error = Json::object([("code", code), ("message", (&*message).into())]);
            ("error", error)
        }
    };
    message::write(&mut stdout().lock(), Json::object([("id", id), result]))
}

fn send_diagnostics(uri: &str, published: &Published) -> io::Result<()> {
    let to_json = |diagnostic: &Diagnostic| {
        let mut entries = vec![
            ("range", position::range_to_json(diagnostic.range)),
            ("severity", (diagnostic.severity as usize).into()),
            ("source", "adelie".into()),
            ("message", (&*diagnostic.message).into()),
        ];
        if let Some(code) = diagnostic.code {
            entries.insert(2, ("code", (&*code.to_string()).into()));
        }
        Json::object(entries)
    };
    let diagnostics = published.diagnostics.iter().map(to_json).collect();
    let mut params = vec![
        ("uri", uri.into()),
        ("diagnostics", Json::Array(diagnostics)),
    ];
    if let Some(version @ Json::Number(_)) = &published.version {
        params.insert(1, ("version", version.clone()));
    }
    let message = Json::object([
        ("method", "textDocument/publishDiagnostics".into()),
        ("params", Json::object(params)),
    ]);
    message::write(&mut stdout().lock(), message)
}
