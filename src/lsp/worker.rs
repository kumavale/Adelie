//! 開いているプログラムを調べるスレッド。調べている間も、エディタからの要求に答えられるように、通信とは分ける

use crate::STACK_SIZE;
use crate::check::{Purpose, Sources, Stop};
use crate::error::{AdError, AdErrorKind, Code, Errors, Failure, printable};
use crate::lsp::edit::Edits;
use crate::lsp::fix::ErrorFiles;
use crate::lsp::index::{self, Index};
use crate::lsp::position::Position;
use crate::lsp::project::{OpenedFile, Target, find_targets};
use crate::program::Program;
use crate::source::{self, EditedFiles, Source};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::Arc;
use std::sync::mpsc::{Receiver, Sender, channel};
use std::{io, thread};

/// 1つのプログラムの誤りに付ける、直し方の数の上限。誤りが多すぎる場合に、時間がかからないようにする
const MAX_FIXES: usize = 300;

/// 調べるもの
pub struct Request {
    pub opened: Vec<OpenedFile>,
    pub edited: EditedFiles,
    /// 前回から変わったか、保存したファイルの、`canonicalize`したパス
    pub changed: HashSet<PathBuf>,
}

/// 調べた結果
pub struct Response {
    /// 見つけた誤り。キーは、それがあるファイルの、`canonicalize`したパス
    pub diagnostics: HashMap<PathBuf, Vec<Diagnostic>>,
    pub programs: Vec<Arc<Checked>>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Severity {
    Error = 1,
    Warning = 2,
    Information = 3,
}

impl Severity {
    fn of(kind: AdErrorKind) -> Self {
        match kind {
            AdErrorKind::Deny => Severity::Error,
            AdErrorKind::Warning => Severity::Warning,
        }
    }
}

/// エディタに表示する誤り
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnostic {
    pub range: [Position; 2],
    pub severity: Severity,
    pub code: Option<Code>,
    pub message: String,
    pub fixes: Vec<QuickFix>,
}

/// 誤りの直し方
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct QuickFix {
    pub title: String,
    pub edits: Edits,
}

/// 調べるスレッドを始める。結果は、`respond`に渡す
pub fn start(respond: impl Fn(Response) + Send + 'static) -> io::Result<Sender<Request>> {
    let (sender, receiver) = channel();
    thread::Builder::new()
        .name("worker".to_string())
        .stack_size(STACK_SIZE)
        .spawn(move || run(&receiver, respond))?;
    Ok(sender)
}

fn run(requests: &Receiver<Request>, respond: impl Fn(Response)) {
    let std_source = source::load_std(&Rc::new(RefCell::new(Errors::new())));
    let mut results: HashMap<PathBuf, Arc<Checked>> = HashMap::new();
    for request in requests {
        let Request {
            opened,
            edited,
            changed,
        } = &request;
        let mut last_results = std::mem::take(&mut results);
        // 1つずつ調べれば、異常終了する原因のファイルに、誤りを表示できる
        let targets = catch_unwind(AssertUnwindSafe(|| find_targets(opened, edited)))
            .unwrap_or_else(|_| opened.iter().map(Target::standalone).collect());
        for target in targets {
            let key = target.key();
            let checked = match last_results.remove(&key) {
                Some(last) if last.target == target && !last.uses(changed) => last,
                _ => Arc::new(check(&target, edited, &std_source)),
            };
            results.insert(key, checked);
        }
        let mut all: HashMap<_, Vec<_>> = HashMap::new();
        for checked in results.values() {
            for (path, diagnostic) in &checked.diagnostics {
                let diagnostics = all.entry(path.clone()).or_default();
                // 複数のプログラムが、同じファイルを使っていることもある
                if !diagnostics.contains(diagnostic) {
                    diagnostics.push(diagnostic.clone());
                }
            }
        }
        for diagnostics in all.values_mut() {
            diagnostics.sort_by_key(|diagnostic| diagnostic.range);
        }
        // 複数のプログラムが使っているファイルで、毎回同じ結果になるようにする
        let mut checked = results.iter().collect::<Vec<_>>();
        checked.sort_by_key(|(key, _)| *key);
        let programs = checked.iter().map(|(_, checked)| Arc::clone(checked));
        respond(Response {
            diagnostics: all,
            programs: programs.collect(),
        });
    }
}

/// 1つのプログラムを調べた結果
pub struct Checked {
    pub target: Target,
    /// 読み込んだファイル。途中までしか読み込めなかった場合は`None`
    files: Option<HashSet<PathBuf>>,
    pub diagnostics: Vec<(PathBuf, Diagnostic)>,
    /// プログラムに書いてある名前
    pub index: Index,
}

impl Checked {
    /// `changed`のファイルが変わると、結果も変わるか
    fn uses(&self, changed: &HashSet<PathBuf>) -> bool {
        (self.files.as_ref()).is_none_or(|files| !files.is_disjoint(changed))
    }

    /// 誤りがあるので、何を指すか分からない名前もあるか
    pub fn is_broken(&self) -> bool {
        let mut diagnostics = self.diagnostics.iter();
        diagnostics.any(|(_, diagnostic)| diagnostic.severity == Severity::Error)
    }
}

pub fn check(target: &Target, edited: &EditedFiles, std_source: &Source) -> Checked {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let mut files = None;
    let mut index = None;
    // 壊れたプログラムでコンパイラが異常終了しても、直した後に、また調べられるようにする
    let result = catch_unwind(AssertUnwindSafe(|| match target {
        Target::Program {
            main,
            main_function,
        } => {
            let sources = Sources::load(main, edited, &errors)?;
            let all = [&sources.source].into_iter().chain(&sources.libraries);
            files = Some(all.flat_map(Source::files).collect());
            let purpose = Purpose::Edit(*main_function);
            let (program, _) = sources.check(std_source, "main", purpose, &errors)?;
            index = Some(index_of(&program, &sources, std_source));
            Ok(())
        }
        Target::Single { file, .. } => {
            files = Some(HashSet::from([file.key.clone()]));
            if let Some(text) = edited.0.get(&file.key) {
                source::tokenize(file.path.clone(), text.to_string(), &errors);
            }
            Ok(())
        }
    }));
    let at_top = |severity, code, message: &str| {
        let diagnostic = Diagnostic {
            range: Default::default(),
            severity,
            code,
            message: printable(message),
            fixes: vec![],
        };
        (target.key(), diagnostic)
    };
    let mut diagnostics = find_diagnostics(&errors.borrow(), |error, message| {
        at_top(Severity::of(error.kind), Some(error.code), message)
    });
    match result {
        Ok(Ok(()) | Err(Stop::Reported)) => (),
        Ok(Err(Stop::Failed(Failure { code, message }))) => {
            diagnostics.push(at_top(Severity::Error, Some(code), &message));
        }
        Err(_) => {
            let message =
                "the compiler crashed while checking this program. This is a bug of the compiler";
            diagnostics.push(at_top(Severity::Error, Some(Code::CompilerBug), message));
        }
    }
    if let Target::Single { file, is_unused } = target
        && *is_unused
    {
        let name = Path::new(&file.path).file_stem().unwrap_or_default();
        let message = format!(
            "this file is not checked, because the program does not use it. To use it as a module, write `mod {};` in another file",
            name.display()
        );
        diagnostics.push(at_top(Severity::Information, None, &message));
    }
    // 誤りがある場合は、分かる部分だけを調べ直す。ここで異常終了しても、誤りの表示には影響しない
    if let Target::Program { main, .. } = target
        && index.is_none()
    {
        let inspected = catch_unwind(AssertUnwindSafe(|| inspect(main, edited, std_source)));
        index = inspected.unwrap_or_default();
    }
    Checked {
        target: target.clone(),
        files,
        diagnostics,
        index: index.unwrap_or_default(),
    }
}

/// 誤りのあるプログラムに書いてある名前
fn inspect(main: &str, edited: &EditedFiles, std_source: &Source) -> Option<Index> {
    let sources = Sources::load_broken(main, edited).ok()?;
    let program = sources.inspect(std_source, None)?;
    Some(index_of(&program, &sources, std_source))
}

fn index_of<'s>(program: &Program<'s>, sources: &'s Sources, std_source: &'s Source) -> Index {
    index::build(program, sources.roots_with(std_source))
}

/// `errors`と、それがあるファイル。ソースの中の場所がないものは、`at_top`で場所を決める
fn find_diagnostics(
    errors: &Errors,
    at_top: impl Fn(&AdError, &str) -> (PathBuf, Diagnostic),
) -> Vec<(PathBuf, Diagnostic)> {
    let mut files = ErrorFiles::default();
    let mut count = 0;
    let mut diagnostics = vec![];
    for error in errors.iter() {
        let message = match &error.help {
            Some(help) => format!("{}\nhelp: {help}", error.message),
            None => error.message.clone(),
        };
        let place = error.place.as_ref();
        let found = place.and_then(|place| {
            let file = files.get(place)?;
            let range = file.lines.visible_range(&place.bytes);
            Some((place, file.key.clone(), range))
        });
        let Some((place, key, range)) = found else {
            diagnostics.push(at_top(error, &message));
            continue;
        };
        let fixes = error.fixes.iter().take(MAX_FIXES - count);
        count += fixes.len();
        let convert = |fix| {
            let fix = catch_unwind(AssertUnwindSafe(|| files.convert(place, fix)));
            fix.unwrap_or_else(|reason| match cfg!(test) {
                true => resume_unwind(reason),
                // 直し方を作れない場合も、誤りは表示する
                false => None,
            })
        };
        let diagnostic = Diagnostic {
            range,
            severity: Severity::of(error.kind),
            code: Some(error.code),
            message,
            fixes: fixes.filter_map(convert).collect(),
        };
        diagnostics.push((key, diagnostic));
    }
    diagnostics
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lsp::assistant;
    use crate::lsp::query::{Capabilities, Kind};
    use crate::source::canonicalize;
    use crate::syntax::parser::MainFunction;
    use crate::syntax::token::{Token, TokenKind};
    use std::fs;
    use std::num::NonZero;
    use std::sync::Mutex;

    /// 元のプログラムの、いくつおきのトークンで壊すか。全てのトークンで調べる場合は、1にする
    const STEP: usize = 997;

    /// `tokens`の`i`番目で壊したプログラムと、その位置。書きかけのプログラムと同じようなものになる
    fn break_at(text: &str, tokens: &[Token], i: usize) -> [(String, usize); 3] {
        let bytes = tokens[i].bytes.clone();
        let (before, after) = (&text[..bytes.start], &text[bytes.end..]);
        let mut opened = vec![];
        for token in &tokens[..i] {
            match token.kind {
                TokenKind::OpenDelim(delimiter) => opened.push(TokenKind::CloseDelim(delimiter)),
                TokenKind::CloseDelim(_) => drop(opened.pop()),
                _ => (),
            }
        }
        let closing = opened
            .iter()
            .rev()
            .map(|kind| kind.to_string())
            .collect::<String>();
        [
            format!("{before}{after}"),
            format!("{before}{closing}"),
            format!("{before}x{after}"),
        ]
        .map(|text| (text, before.len()))
    }

    /// どのようなプログラムを調べても、異常終了しない
    #[test]
    fn broken_programs() {
        let root = env!("CARGO_MANIFEST_DIR").replace('\\', "/");
        let mut cases = vec![];
        for path in [
            "examples/calculator/src/main.ad",
            "examples/maze/src/main.ad",
            "examples/notes/src/main.ad",
            "tests/closure.ad",
            "tests/dyn_trait.ad",
            "tests/generics.ad",
            "tests/match.ad",
            "tests/traits.ad",
        ] {
            let path = format!("{root}/{path}");
            let text = fs::read_to_string(&path).unwrap();
            let errors = Rc::new(RefCell::new(Errors::new()));
            let source = source::tokenize(path.clone(), text, &errors);
            let count = source.tokens.len();
            let first = cases.len() * 29 % STEP;
            for i in (first..count).step_by(STEP) {
                for (text, offset) in break_at(&source.file.text, &source.tokens, i) {
                    cases.push((path.clone(), text, offset));
                }
            }
        }
        let cases = Mutex::new(cases);
        let run = || {
            let std_source = source::load_std(&Rc::new(RefCell::new(Errors::new())));
            loop {
                let Some((main, text, offset)) = cases.lock().unwrap().pop() else {
                    return;
                };
                let edited = [(canonicalize(&main), text.as_str().into())];
                let target = Target::Program {
                    main,
                    main_function: MainFunction::Optional,
                };
                let edited = EditedFiles(edited.into());
                // `check`は、`inspect`が異常終了しても報告しない
                if let Target::Program { main, .. } = &target {
                    inspect(main, &edited, &std_source);
                    let file = OpenedFile {
                        key: canonicalize(main),
                        path: main.clone(),
                    };
                    for kind in [Kind::Completion, Kind::Signature] {
                        let capabilities = Capabilities::default();
                        assistant::answer_at(
                            kind,
                            &file,
                            offset,
                            &edited,
                            capabilities,
                            &std_source,
                        );
                    }
                }
                let checked = check(&target, &edited, &std_source);
                for (_, diagnostic) in checked.diagnostics {
                    assert_ne!(diagnostic.code, Some(Code::CompilerBug), "{text}");
                }
            }
        };
        thread::scope(|scope| {
            for _ in 0..thread::available_parallelism().map_or(1, NonZero::get) {
                let builder = thread::Builder::new().stack_size(STACK_SIZE);
                builder.spawn_scoped(scope, run).unwrap();
            }
        });
    }
}
