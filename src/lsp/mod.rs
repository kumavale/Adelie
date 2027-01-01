//! エディタに誤りを表示する、言語サーバー
//!
//! Language Server Protocolで、標準入出力を使ってエディタと通信する。
//! <https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/>
//!
//! - ファイルを開いただけで、他の人が書いたプログラムを調べることになるので、ネットワークの使用、
//!   ファイルへの書き込み、他のプログラムの起動をしない。標準ライブラリの定義に移動する時だけは、
//!   コンパイラに埋め込まれているファイルを、利用者ごとの決まった場所に書き込む
//! - 変更するたびに、プログラムの全体を`worker`で調べ直す
//! - 構文や型などの一覧は持たず、全てコンパイラの結果を使う

mod assistant;
mod completion;
mod declaration;
mod describe;
mod index;
mod message;
mod position;
mod project;
mod query;
mod signature;
mod uri;
mod worker;

use crate::error::{Errors, print_line, printable};
use crate::formatter::files::format_text;
use crate::json::Json;
use crate::lsp::assistant::Job;
use crate::lsp::declaration::FileName;
use crate::lsp::index::Index;
use crate::lsp::message::{
    INTERNAL_ERROR, INVALID_PARAMS, INVALID_REQUEST, METHOD_NOT_FOUND, PARSE_ERROR,
    REQUEST_CANCELLED, SERVER_NOT_INITIALIZED,
};
use crate::lsp::position::Position;
use crate::lsp::project::OpenedFile;
use crate::lsp::query::{Formats, Kind, Query};
use crate::lsp::worker::{Diagnostic, Request, Response};
use crate::network::check_links;
use crate::output;
use crate::program::names::CURSOR;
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
    /// `assistant`が答えた要求の番号と、その答え
    Answered(Json, Json),
}

/// エディタから`exit`が届くまで続けて、終了コードを返す
pub fn run() -> i32 {
    if stdin().is_terminal() {
        print_line("waiting for the messages of an editor: this command is started by editors");
    }
    let (sender, events) = channel();
    let respond = sender.clone();
    let worker = worker::start(move |response| drop(respond.send(Event::Checked(response))));
    let respond = sender.clone();
    let assistant =
        assistant::start(move |id, answer| drop(respond.send(Event::Answered(id, answer))));
    let result = worker.and_then(|worker| {
        let assistant = assistant?;
        thread::Builder::new()
            .name("reader".to_string())
            .spawn(move || read_messages(&sender))?;
        Server::new(worker, assistant).run(&events)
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
    assistant: Sender<Job>,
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
    /// 前回調べた、それぞれのプログラムに書いてある名前
    indexes: Vec<Arc<Index>>,
    /// まだ答えていない要求。届いた順番に並んでいる
    queries: Vec<Query>,
    /// `assistant`が答えを調べている要求の番号
    asking: Option<Json>,
    formats: Formats,
}

/// 要求に答えられない理由
struct Failure(i32, String);

impl Server {
    fn new(worker: Sender<Request>, assistant: Sender<Job>) -> Self {
        Server {
            worker,
            assistant,
            state: State::Started,
            documents: HashMap::new(),
            changed: HashSet::new(),
            next_check: None,
            is_checking: false,
            published: HashMap::new(),
            indexes: vec![],
            queries: vec![],
            asking: None,
            formats: Formats::default(),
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
                    self.publish(&response.diagnostics)?;
                    self.indexes = response.indexes;
                    self.answer_queries()?;
                }
                Ok(Event::Answered(id, result)) => {
                    self.asking = None;
                    // 取り消された要求には、既に答えている
                    let mut queries = self.queries.iter();
                    if let Some(index) = queries.position(|query| query.id == id) {
                        let query = self.queries.remove(index);
                        let is_current = self.is_current(&query);
                        answer(id, Ok(if is_current { result } else { Json::Null }))?;
                    }
                    self.ask()?;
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
            if let Some(kind) = Kind::of(method)
                && self.state == State::Initialized
            {
                match self.query(id, kind, params) {
                    Ok(query) => self.queries.push(query),
                    Err(failure) => answer(id.clone(), Err(failure))?,
                }
                self.ask()?;
                self.answer_queries()?;
                return Ok(None);
            }
            let result = self.request(method, params);
            if self.state == State::ShutDown {
                self.cancel(|_| true)?;
            }
            answer(id.clone(), result)?;
            return Ok(None);
        }
        if method == "exit" {
            let is_expected = self.state == State::ShutDown;
            return Ok(Some(if is_expected { 0 } else { FAILURE }));
        }
        if method == "$/cancelRequest" {
            self.cancel(|query| Some(&query.id) == params.get("id"))?;
        } else if self.state == State::Initialized {
            self.notify(method, params);
        }
        Ok(None)
    }

    /// まだ答えていない要求の中で、`is_cancelled`が`true`になるものをやめる
    fn cancel(&mut self, is_cancelled: impl Fn(&Query) -> bool) -> io::Result<()> {
        for query in self.queries.extract_if(.., |query| is_cancelled(query)) {
            let message = "the request was cancelled".to_string();
            answer(query.id, Err(Failure(REQUEST_CANCELLED, message)))?;
        }
        Ok(())
    }

    fn query(&self, id: &Json, kind: Kind, params: &Json) -> Result<Query, Failure> {
        let (uri, document) = self.document(params)?;
        let position = params.get("position").and_then(Position::from_json);
        let position = position
            .ok_or_else(|| Failure(INVALID_PARAMS, "`position` is not found".to_string()))?;
        let trigger = params.get("context").and_then(|context| {
            let trigger = context.get("triggerCharacter")?;
            trigger.as_str().map(str::to_string)
        });
        Ok(Query {
            id: id.clone(),
            kind,
            uri: uri.to_string(),
            position,
            text: Arc::clone(&document.text),
            trigger,
        })
    }

    /// 要求が届いた後にファイルが変わっていても、答えを使えるか
    fn is_current(&self, query: &Query) -> bool {
        let document = self.documents.get(&query.uri);
        document.is_some_and(|document| query.is_current(&document.text))
    }

    /// 書いている途中の場所についての要求を、1つずつ`assistant`に渡す
    fn ask(&mut self) -> io::Result<()> {
        if self.asking.is_some() {
            return Ok(());
        }
        // 調べている間に、続きを入力して、次の要求が届いていることもある。最後のもの以外は、もう使われない
        let mut latest = HashSet::new();
        let mut outdated = vec![];
        for query in self.queries.iter().rev() {
            if query.kind.is_asked() && !latest.insert((query.kind, &query.uri)) {
                outdated.push(query.id.clone());
            }
        }
        self.queries.retain(|query| !outdated.contains(&query.id));
        for id in outdated {
            answer(id, Ok(Json::Null))?;
        }
        let Some(query) = self.queries.iter().find(|query| query.kind.is_asked()) else {
            return Ok(());
        };
        let document = self.documents.get(&query.uri);
        let file = document.and_then(|document| document.file.clone());
        let is_needed = query.is_needed() && self.is_current(query);
        let Some(file) = file.filter(|_| is_needed) else {
            let id = query.id.clone();
            self.queries.retain(|query| query.id != id);
            answer(id, Ok(Json::Null))?;
            return self.ask();
        };
        let mut edited = self.edited_files();
        edited.0.insert(file.key.clone(), Arc::clone(&query.text));
        let job = Job {
            id: query.id.clone(),
            kind: query.kind,
            file,
            edited,
            position: query.position,
            formats: self.formats,
        };
        self.asking = Some(query.id.clone());
        let result = self.assistant.send(job);
        result.map_err(|_| io::Error::other("the thread that answers the editor stopped"))
    }

    /// 今の内容を調べ終わっていれば、要求に答える
    fn answer_queries(&mut self) -> io::Result<()> {
        let is_waiting = |query: &Query| !query.kind.is_asked();
        if !self.queries.iter().any(is_waiting) || self.is_checking {
            return Ok(());
        }
        if let Some(time) = &mut self.next_check {
            // 入力が止まるのを待たずに、調べ始める
            *time = Instant::now();
            return Ok(());
        }
        let waiting = self.queries.extract_if(.., |query| is_waiting(query));
        for query in waiting.collect::<Vec<_>>() {
            let result = match query.kind {
                Kind::Definition => self.definition(&query),
                _ => Ok(self.hover(&query)),
            };
            answer(query.id, result)?;
        }
        Ok(())
    }

    /// `query`のファイル。要求が届いた後に変わった場合は、位置が合わないので`None`
    fn file_of(&self, query: &Query) -> Option<&OpenedFile> {
        let document = self.documents.get(&query.uri)?;
        (document.file.as_ref()).filter(|_| Arc::ptr_eq(&document.text, &query.text))
    }

    /// 名前の型と説明
    fn hover(&self, query: &Query) -> Json {
        let found = self.file_of(query).and_then(|file| {
            let mut indexes = self.indexes.iter();
            indexes.find_map(|index| index.find(&file.key, query.position))
        });
        found.map_or(Json::Null, |(name, definition)| {
            query::hover(&definition.description, name.range, self.formats.hover)
        })
    }

    /// 名前を宣言した場所
    fn definition(&self, query: &Query) -> Result<Json, Failure> {
        let found = self.file_of(query).and_then(|file| {
            let mut indexes = self.indexes.iter();
            indexes.find_map(|index| index.find_definition(&file.key, query.position))
        });
        let Some((file, range)) = found else {
            return Ok(Json::Null);
        };
        let path = match file {
            FileName::Disk(path) => path.clone(),
            FileName::Std(name) => output::extract_std(name)
                .map(|path| canonicalize(&path.to_string_lossy()))
                .map_err(|failure| Failure(INTERNAL_ERROR, printable(&failure.message)))?,
        };
        // 同じファイルを2回開かないように、既に開いている場合は、エディタが使っているURIにする
        let is_same =
            |document: &Document| (document.file.as_ref()).is_some_and(|file| file.key == path);
        let opened = self.documents.iter();
        let opened = opened.filter(|(_, document)| is_same(document));
        let uri = (opened.map(|(uri, _)| uri))
            .min_by_key(|uri| (**uri != query.uri, *uri))
            .cloned();
        let uri = uri.unwrap_or_else(|| uri::from_path(&path));
        Ok(Json::object([
            ("uri", (&*uri).into()),
            ("range", position::range_to_json(*range)),
        ]))
    }

    /// 要求に書いてある、開いているファイル
    fn document<'s>(&'s self, params: &'s Json) -> Result<(&'s str, &'s Document), Failure> {
        let uri = params
            .get("textDocument")
            .and_then(|document| document.get("uri")?.as_str());
        uri.and_then(|uri| Some((uri, self.documents.get(uri)?)))
            .ok_or_else(|| Failure(INVALID_PARAMS, "the file is not open".to_string()))
    }

    /// 返事が必要なもの
    fn request(&mut self, method: &str, params: &Json) -> Result<Json, Failure> {
        match (self.state, method) {
            (State::Started, "initialize") => {
                self.state = State::Initialized;
                self.formats = Formats::of(params);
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

    fn edited_files(&self) -> EditedFiles {
        let files = self.documents.values().filter_map(|document| {
            let file = document.file.as_ref()?;
            Some((file.key.clone(), Arc::clone(&document.text)))
        });
        EditedFiles(files.collect())
    }

    fn start_check(&mut self) -> io::Result<()> {
        self.next_check = None;
        self.is_checking = true;
        let opened = self.documents.values();
        let opened = opened.filter_map(|document| document.file.clone());
        let mut opened = opened.collect::<Vec<_>>();
        opened.sort_by(|a, b| a.path.cmp(&b.path));
        let request = Request {
            opened,
            edited: self.edited_files(),
            changed: std::mem::take(&mut self.changed),
        };
        let result = self.worker.send(request);
        result.map_err(|_| io::Error::other("the thread that checks the programs stopped"))
    }

    /// 前回送ったものから変わった誤りを、エディタに送る
    fn publish(&mut self, found: &HashMap<PathBuf, Vec<Diagnostic>>) -> io::Result<()> {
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
                diagnostics: found.get(&file.key).cloned().unwrap_or_default(),
            };
            published.push((uri.clone(), of_document));
        }
        for (path, diagnostics) in found {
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
        let (_, document) = self.document(params)?;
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

/// 複数の行に分けて書いた宣言を、1行にする。制御文字は、見える文字にして、`CURSOR`は取り除く
fn one_line(declaration: &str) -> String {
    let mut line = String::new();
    for part in declaration.lines().map(str::trim) {
        let is_closing = part.starts_with([')', ']']);
        if is_closing && line.ends_with(',') {
            line.pop();
        }
        if !line.is_empty() && !line.ends_with(['(', '[']) && !is_closing {
            line.push(' ');
        }
        line.push_str(part);
    }
    printable(&line.replace(CURSOR, ""))
}

/// 対応している機能
fn initialize() -> Json {
    // この文字を入力した時も、エディタが尋ねる
    let triggers = |triggers: &[&str]| {
        let triggers = triggers.iter().map(|text| Json::from(*text));
        Json::object([("triggerCharacters", Json::Array(triggers.collect()))])
    };
    let sync = Json::object([
        ("openClose", true.into()),
        // 変更するたびに、内容の全体を送る
        ("change", 1usize.into()),
        ("save", true.into()),
    ]);
    let capabilities = Json::object([
        ("textDocumentSync", sync),
        ("completionProvider", triggers(&query::COMPLETION_TRIGGERS)),
        ("signatureHelpProvider", triggers(&["(", ","])),
        ("hoverProvider", true.into()),
        ("definitionProvider", true.into()),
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
