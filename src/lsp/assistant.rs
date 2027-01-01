//! 書いている途中の場所について、エディタが尋ねることに答えるスレッド
//!
//! 誤りを調べるのを待たずに答えられるように、`worker`とは分ける。入力が止まる前に届くので、カーソルの位置を含む
//! 関数だけを調べる

use crate::STACK_SIZE;
use crate::check::Sources;
use crate::error::Errors;
use crate::json::Json;
use crate::lsp::completion;
use crate::lsp::describe::Describer;
use crate::lsp::edit::Edits;
use crate::lsp::position::{Lines, Position};
use crate::lsp::project::{OpenedFile, Target, find_targets};
use crate::lsp::query::{Capabilities, Kind};
use crate::lsp::rename::{Rename, rename};
use crate::lsp::signature;
use crate::program::names::{CURSOR, Focus};
use crate::source::{self, EditedFiles, Source};
use std::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::rc::Rc;
use std::sync::mpsc::{Receiver, Sender, channel};
use std::{io, slice, thread};

/// 尋ねられたこと
pub enum Job {
    Question(Question),
    Rename(Rename),
}

/// 尋ねられたことの答え
pub enum Answer {
    Question(Option<Json>),
    /// 変更できない場合は、その理由
    Rename(Result<Edits, String>),
}

/// 書いている途中の場所についての要求
pub struct Question {
    pub kind: Kind,
    pub file: OpenedFile,
    /// 要求が届いた時の、ファイルの内容
    pub edited: EditedFiles,
    pub position: Position,
    pub capabilities: Capabilities,
}

/// 答えるスレッドを始める。要求の番号と一緒に受け取って、答えも、番号と一緒に`respond`に渡す
pub fn start(respond: impl Fn(Json, Answer) + Send + 'static) -> io::Result<Sender<(Json, Job)>> {
    let (sender, receiver) = channel();
    thread::Builder::new()
        .name("assistant".to_string())
        .stack_size(STACK_SIZE)
        .spawn(move || run(&receiver, respond))?;
    Ok(sender)
}

fn run(jobs: &Receiver<(Json, Job)>, respond: impl Fn(Json, Answer)) {
    let std_source = source::load_std(&Rc::new(RefCell::new(Errors::new())));
    for (id, job) in jobs {
        let answer = match job {
            // 壊れたプログラムで異常終了した場合は、何も表示しない
            Job::Question(question) => Answer::Question(
                catch_unwind(AssertUnwindSafe(|| answer(&question, &std_source)))
                    .unwrap_or_default(),
            ),
            Job::Rename(request) => Answer::Rename(
                catch_unwind(AssertUnwindSafe(|| rename(&request, &std_source)))
                    .unwrap_or_else(|_| Err("the compiler crashed".to_string())),
            ),
        };
        respond(id, answer);
    }
}

fn answer(question: &Question, std_source: &Source) -> Option<Json> {
    let text = question.edited.0.get(&question.file.key)?;
    let offset = Lines::new(text).offset(question.position);
    answer_at(
        question.kind,
        &question.file,
        offset,
        &question.edited,
        question.capabilities,
        std_source,
    )
}

/// `file`の`offset`の位置について、`kind`に答える
pub fn answer_at(
    kind: Kind,
    file: &OpenedFile,
    offset: usize,
    edited: &EditedFiles,
    capabilities: Capabilities,
    std_source: &Source,
) -> Option<Json> {
    match kind {
        Kind::Completion => {
            let (before, after) = edited.0.get(&file.key)?.split_at(offset);
            let text = format!("{before}{CURSOR}{after}");
            let mut edited = edited.clone();
            edited.0.insert(file.key.clone(), text.into());
            inspect_at(file, offset, &edited, std_source, |describer| {
                let items = completion::candidates(describer);
                (!items.is_empty()).then(|| completion::to_json(&items, capabilities.completion))
            })
        }
        Kind::Signature => inspect_at(file, offset, edited, std_source, |describer| {
            Some(signature::find(describer)?.to_json(&capabilities))
        }),
        // `worker`の結果から答える
        _ => None,
    }
}

/// `file`の`offset`の位置に関係するものだけを調べて、`inspect`に渡す
fn inspect_at<T>(
    file: &OpenedFile,
    offset: usize,
    edited: &EditedFiles,
    std_source: &Source,
    inspect: impl Fn(&Describer) -> Option<T>,
) -> Option<T> {
    let targets = find_targets(slice::from_ref(file), edited).into_iter();
    let mut mains = targets.map(|target| match target {
        Target::Program { main, .. } => main,
        // まだプログラムに含まれていないファイルも、それだけで調べる
        Target::Single { file, .. } => file.path,
    });
    mains.find_map(|main| {
        let sources = Sources::load_broken(&main, edited).ok()?;
        let mut all = [&sources.source].into_iter().chain(&sources.libraries);
        let source = all.find_map(|source| source.find(&file.key))?;
        let focus = Focus {
            path: source.file.path.clone(),
            offset,
        };
        let program = sources.inspect(std_source, Some(&focus))?;
        inspect(&Describer::new(&program, sources.roots_with(std_source)))
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lsp::declaration::FileName;
    use crate::lsp::index;
    use crate::source::canonicalize;
    use crate::syntax::keyword::Keyword;
    use crate::syntax::token::TokenKind;
    use std::fs;
    use std::num::NonZero;
    use std::path::Path;
    use std::sync::Mutex;

    /// いくつおきの名前を調べるか。全ての名前を調べる場合は、1にする
    const STEP: usize = 997;

    /// `CURSOR`に置き換えた名前
    struct Written {
        file: OpenedFile,
        offset: usize,
        name: String,
        edited: EditedFiles,
    }

    impl Written {
        /// `source`の`idx`番目のトークンの名前
        fn new(source: &Source, idx: usize, name: &str) -> Self {
            let path = source.file.path.clone();
            let bytes = &source.tokens[idx].bytes;
            let (before, after) = (
                &source.file.text[..bytes.start],
                &source.file.text[bytes.end..],
            );
            let file = OpenedFile {
                key: canonicalize(&path),
                path,
            };
            let text = format!("{before}{CURSOR}{after}");
            Written {
                edited: EditedFiles([(file.key.clone(), text.into())].into()),
                file,
                offset: bytes.start,
                name: name.to_string(),
            }
        }

        /// 元のプログラムで、この名前を宣言しているか。新しい名前は、候補にならない
        fn is_declaration(&self, std_source: &Source) -> bool {
            let sources = Sources::load_broken(&self.file.path, &EditedFiles::default()).unwrap();
            let program = sources.inspect(std_source, None).unwrap();
            let index = index::build(&program, sources.roots_with(std_source));
            let position = Lines::new(&sources.source.file.text).position(self.offset);
            let found = index.find_definition(&self.file.key, position);
            found.is_none_or(|(file, range)| {
                range[0] == position && *file == FileName::Disk(self.file.key.clone())
            })
        }
    }

    /// `tests`と`examples`に書いた名前は、その場所の候補に含まれる
    #[test]
    fn written_names() {
        let root = env!("CARGO_MANIFEST_DIR").replace('\\', "/") + "/";
        let list = |dir: &str| {
            let entries = fs::read_dir(format!("{root}{dir}")).unwrap();
            let mut names = entries
                .map(|entry| entry.unwrap().file_name().into_string().unwrap())
                .collect::<Vec<_>>();
            names.sort();
            names.into_iter()
        };
        let tests = list("tests").filter(|name| name.ends_with(".ad"));
        let tests = tests.map(|name| format!("{root}tests/{name}"));
        let examples = list("examples").map(|name| format!("{root}examples/{name}/src/main.ad"));
        let examples = examples.filter(|path| Path::new(path).exists());
        let mut cases = vec![];
        let mut count = 0;
        for path in tests.chain(examples) {
            let text = source::read_text(&path).unwrap();
            let errors = Rc::new(RefCell::new(Errors::new()));
            let source = source::tokenize(path, text, &errors);
            for (idx, token) in source.tokens.iter().enumerate() {
                // `mod a;`と`use b as c;`で付けた名前は、別の場所にあるものを指す
                let before = idx.checked_sub(1).map(|idx| &source.tokens[idx].kind);
                let is_alias =
                    matches!(before, Some(TokenKind::Keyword(Keyword::Mod | Keyword::As)));
                if let TokenKind::Identifier(name) = &token.kind
                    && !is_alias
                {
                    count += 1;
                    if count % STEP == 0 {
                        cases.push(Written::new(&source, idx, name));
                    }
                }
            }
        }
        let cases = Mutex::new(cases);
        let missing = Mutex::new(vec![]);
        let run = || {
            let std_source = source::load_std(&Rc::new(RefCell::new(Errors::new())));
            loop {
                let Some(written) = cases.lock().unwrap().pop() else {
                    return;
                };
                let Written {
                    file,
                    offset,
                    name,
                    edited,
                } = &written;
                let labels = inspect_at(file, *offset, edited, &std_source, |describer| {
                    let items = completion::candidates(describer).into_iter();
                    Some(items.map(|item| item.label).collect::<Vec<_>>())
                });
                let is_name = |label: &String| label.strip_suffix(':').unwrap_or(label) == name;
                if !labels.is_some_and(|labels| labels.iter().any(is_name))
                    && !written.is_declaration(&std_source)
                {
                    let path = file.path.strip_prefix(&root).unwrap();
                    let text = fs::read_to_string(&file.path).unwrap();
                    let line = Lines::new(&text).position(*offset).line + 1;
                    missing
                        .lock()
                        .unwrap()
                        .push(format!("{path}:{line}: {name}"));
                }
            }
        };
        thread::scope(|scope| {
            for _ in 0..thread::available_parallelism().map_or(1, NonZero::get) {
                let builder = thread::Builder::new().stack_size(STACK_SIZE);
                builder.spawn_scoped(scope, run).unwrap();
            }
        });
        assert_eq!(missing.into_inner().unwrap(), [""; 0]);
    }
}
