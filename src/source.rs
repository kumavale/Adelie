//! ソースファイルの読み込み
//!
//! `mod foo;`と書くと、`foo.ad`か`foo/mod.ad`をモジュール`foo`の中身として読み込む。
//! ファイルを探す場所は、
//! - 最初のファイルと`mod.ad`では、そのファイルと同じディレクトリ
//! - それ以外の`foo.ad`では、`foo`ディレクトリ
//!
//! になる。`mod a { mod b; }`のように、別のモジュールの中に書いた場合は、さらに`a`ディレクトリの中を探す

use crate::error::{AdError, Code, Errors, Location, Place, module_file_not_found, report_error};
use crate::network::check_links;
use crate::package::layout::Layout;
use crate::standard;
use crate::syntax::keyword::Keyword;
use crate::syntax::lexer;
use crate::syntax::lexer::Lexer;
use crate::syntax::repair::close_delimiters;
use crate::syntax::token::{Delimiter, LiteralKind, Token, TokenKind};
use std::cell::{OnceCell, RefCell};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::Arc;
use std::{fs, io};

/// エディタで開いているファイルの内容。まだ保存していないものは、ディスクの内容とは違う。キーは、`canonicalize`したパス
#[derive(Clone, Debug, Default)]
pub struct EditedFiles(pub HashMap<PathBuf, Arc<str>>);

impl EditedFiles {
    /// `path`のファイルを開いている場合は、その内容。`path`は、`check_links`で確認したもの
    fn get(&self, path: &str) -> Option<&str> {
        if self.0.is_empty() {
            return None;
        }
        self.0.get(&canonicalize(path)).map(|text| &**text)
    }
}

/// 読み込んだファイル
#[derive(Debug, PartialEq, Eq)]
pub struct SourceFile {
    /// 開くためのパス。コンパイルする時の誤りにも表示する
    pub path: String,
    /// 出力するプログラムに入れるパス。`panic!`の位置などに表示される。
    /// 利用者の名前などが入らず、どこでコンパイルしても同じになるように、`Layout::recorded_dir`から始まるものにする
    pub recorded_path: String,
    pub text: String,
}

impl SourceFile {
    pub fn new(path: String, text: String) -> Self {
        SourceFile {
            recorded_path: path.clone(),
            path,
            text,
        }
    }
}

/// 字句解析をしたファイル
#[derive(Debug)]
pub struct Source {
    pub file: Rc<SourceFile>,
    pub tokens: Vec<Token>,
    /// `mod foo;`で読み込んだファイル。キーは、モジュール名のトークンの位置
    pub modules: HashMap<usize, Source>,
    /// `#[derive(..)]`から作ったソース。キーは、`derive`のトークンの位置。中身は、構文解析の時に作る
    pub derived: HashMap<usize, OnceCell<Source>>,
    /// 書式文字列の中に書いた、それぞれの式のトークン。キーは、文字列のトークンの位置。中身は、構文解析の時に作る
    pub embedded: HashMap<usize, OnceCell<Vec<Vec<Token>>>>,
}

impl Source {
    /// ファイルの始まり
    pub fn start(&self) -> Place {
        Place {
            file: Rc::clone(&self.file),
            bytes: 0..0,
        }
    }

    pub fn new(file: Rc<SourceFile>, tokens: Vec<Token>) -> Self {
        fn new_cells<T>(
            tokens: &[Token],
            has_cell: impl Fn(&TokenKind) -> bool,
        ) -> HashMap<usize, OnceCell<T>> {
            let tokens = tokens.iter().enumerate();
            let tokens = tokens.filter(|(_, token)| has_cell(&token.kind));
            tokens.map(|(i, _)| (i, OnceCell::new())).collect()
        }
        let derived = new_cells(
            &tokens,
            |kind| matches!(kind, TokenKind::Identifier(name) if name == "derive"),
        );
        let embedded = new_cells(
            &tokens,
            |kind| matches!(kind, TokenKind::Literal(LiteralKind::String(str)) if str.contains('{')),
        );
        Source {
            file,
            tokens,
            modules: HashMap::new(),
            derived,
            embedded,
        }
    }

    /// このファイルと、`mod foo;`で読み込んだ全てのファイルの中の、`canonicalize`したパスが`key`のもの
    pub fn find(&self, key: &Path) -> Option<&Source> {
        if canonicalize(&self.file.path) == key {
            return Some(self);
        }
        self.modules.values().find_map(|module| module.find(key))
    }

    /// このファイルと、`mod foo;`で読み込んだ全てのファイルの、`canonicalize`したパス
    pub fn files(&self) -> HashSet<PathBuf> {
        let mut files = HashSet::from([canonicalize(&self.file.path)]);
        for module in self.modules.values() {
            files.extend(module.files());
        }
        files
    }
}

/// 最初のファイルと、そこから`mod foo;`で読み込むファイルを、全て読み込む。
/// 最初のファイル以外を読み込めない場合は、`errors`に報告する
pub fn load(
    layout: &Layout,
    edited: &EditedFiles,
    errors: &Rc<RefCell<Errors>>,
) -> io::Result<Source> {
    let recorded_dir = Some(layout.recorded_dir.as_str());
    load_with(&layout.main, recorded_dir, edited, errors, Mode::Program)
}

/// `load`と同じように読み込む。ただし、`mod foo;`のファイルが見つからない場合は、報告せずに、読み込まない。
/// 最初のファイルがモジュールの場合は、その中の`mod foo;`のファイルを探す場所が分からない
pub fn load_existing(path: &str, errors: &Rc<RefCell<Errors>>) -> io::Result<Source> {
    load_with(path, None, &EditedFiles::default(), errors, Mode::Existing)
}

/// `load`と同じように読み込む。ただし、誤りがあっても報告せずに、読める部分だけを読み込む
pub fn load_broken(path: &str, edited: &EditedFiles) -> io::Result<Source> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    load_with(path, None, edited, &errors, Mode::Broken)
}

/// `load`で読み込むファイルを、誤りを報告せずに探して、`canonicalize`したパスを返す。
/// 書きかけのファイルに誤りがあっても、その中の`mod foo;`のファイルも含める
pub fn find_files(path: &str, edited: &EditedFiles) -> io::Result<HashSet<PathBuf>> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let source = load_with(path, None, edited, &errors, Mode::Files)?;
    Ok(source.files())
}

/// ファイルを読み込む目的
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Mode {
    /// プログラムの全体を読み込む
    Program,
    /// 見つからないファイルは、報告せずに、読み込まない
    Existing,
    /// `Existing`と同じ。ただし、字句解析で誤りが見つかったファイルでも、その中の`mod foo;`のファイルを読み込む
    Files,
    /// `Files`と同じ。さらに、閉じていない括弧などを補う
    Broken,
}

/// `recorded_dir`は、`path`のディレクトリの代わりに、`SourceFile::recorded_path`に使うもの
fn load_with(
    path: &str,
    recorded_dir: Option<&str>,
    edited: &EditedFiles,
    errors: &Rc<RefCell<Errors>>,
    mode: Mode,
) -> io::Result<Source> {
    check_links(Path::new(path))?;
    // OSによってエラーの表示が変わらないように、区切りには常に`/`を使う
    let dir = parent_dir(path);
    let mut loader = Loader {
        errors,
        files: Files::Disk(edited),
        mode,
        dir,
        recorded_dir: recorded_dir.unwrap_or(dir),
        opened: vec![],
    };
    let text = loader.read(path)?;
    Ok(loader.load(path.to_string(), text, dir))
}

/// 内容が`text`のファイル`path`の、字句解析をする。`mod foo;`のファイルは読み込まない
pub fn tokenize(path: String, text: String, errors: &Rc<RefCell<Errors>>) -> Source {
    tokenize_file(Rc::new(SourceFile::new(path, text)), errors)
}

fn tokenize_file(file: Rc<SourceFile>, errors: &Rc<RefCell<Errors>>) -> Source {
    let err_count = errors.borrow().err_count();
    let tokens = lexer::tokenize(&mut Lexer::new(&file, Rc::clone(errors)));
    if errors.borrow().err_count() == err_count {
        lexer::check_delimiters(&tokens, errors);
    }
    Source::new(file, tokens)
}

/// `tokenize`と同じ。ただし、誤りは報告せずに、閉じていない括弧などを補って、残りの部分を読めるようにする
pub fn tokenize_broken(file: Rc<SourceFile>) -> Source {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let mut tokens = lexer::tokenize(&mut Lexer::new(&file, Rc::clone(&errors)));
    let is_unclosed = |error: &AdError| error.code == Code::UnclosedDelimiter;
    if errors.borrow().iter().any(is_unclosed) {
        let mut lexer = Lexer::new(&file, Rc::clone(&errors)).end_strings_at_line();
        tokens = lexer::tokenize(&mut lexer);
    }
    let errors = RefCell::new(Errors::new());
    lexer::check_delimiters(&tokens, &errors);
    if errors.borrow().any_deny() {
        tokens = close_delimiters(tokens);
    }
    Source::new(file, tokens)
}

/// `path`のファイルがあるディレクトリ。空でなければ、区切りの文字で終わる
pub fn parent_dir(path: &str) -> &str {
    path.rfind(std::path::is_separator)
        .map_or("", |i| &path[..=i])
}

/// Windowsのエディタなどが先頭に付ける、BOMは取り除く
pub fn read_text(path: &str) -> io::Result<String> {
    check_links(Path::new(path))?;
    let text = fs::read_to_string(path)?;
    Ok(match remove_bom(&text) {
        rest if rest.len() < text.len() => rest.to_string(),
        _ => text,
    })
}

fn remove_bom(text: &str) -> &str {
    text.strip_prefix('\u{feff}').unwrap_or(text)
}

/// 標準ライブラリを読み込む
pub fn load_std(errors: &Rc<RefCell<Errors>>) -> Source {
    let (path, text) = standard::FILES[0];
    let dir = parent_dir(path);
    let mut loader = Loader {
        errors,
        files: Files::Embedded(standard::FILES),
        mode: Mode::Program,
        dir,
        recorded_dir: dir,
        opened: vec![],
    };
    loader.load(path.to_string(), text.to_string(), dir)
}

/// ファイルを読み込む場所
#[derive(Clone, Copy)]
enum Files<'e> {
    /// コンパイラに埋め込まれているファイルの、パスと内容
    Embedded(&'static [(&'static str, &'static str)]),
    Disk(&'e EditedFiles),
}

struct Loader<'e> {
    errors: &'e Rc<RefCell<Errors>>,
    files: Files<'e>,
    mode: Mode,
    /// 最初のファイルがあるディレクトリ
    dir: &'e str,
    recorded_dir: &'e str,
    /// 読み込んでいる途中のファイル
    opened: Vec<(PathBuf, String)>,
}

impl Loader<'_> {
    fn is_file(&self, path: &str) -> bool {
        match self.files {
            Files::Embedded(files) => files.iter().any(|(file, _)| *file == path),
            Files::Disk(edited) => edited.get(path).is_some() || Path::new(path).is_file(),
        }
    }

    fn read(&self, path: &str) -> io::Result<String> {
        match self.files {
            Files::Embedded(files) => files
                .iter()
                .find(|(file, _)| *file == path)
                .map(|(_, text)| text.to_string())
                .ok_or(io::ErrorKind::NotFound.into()),
            Files::Disk(edited) => match edited.get(path) {
                Some(text) => Ok(remove_bom(text).to_string()),
                None => read_text(path),
            },
        }
    }

    /// 同じファイルかどうかを比較するためのパス
    fn canonicalize(&self, path: &str) -> PathBuf {
        match self.files {
            Files::Embedded(_) => PathBuf::from(path),
            Files::Disk(_) => canonicalize(path),
        }
    }

    /// `dir`は、このファイルの中の`mod foo;`のファイルを探すディレクトリ。空でなければ、`/`で終わる
    fn load(&mut self, path: String, text: String, dir: &str) -> Source {
        self.opened.push((self.canonicalize(&path), path.clone()));
        let err_count = self.errors.borrow().err_count();
        let file = Rc::new(SourceFile {
            recorded_path: match path.strip_prefix(self.dir) {
                Some(rest) => format!("{}{rest}", self.recorded_dir),
                None => path.clone(),
            },
            path,
            text,
        });
        let mut source = match self.mode {
            Mode::Broken => tokenize_broken(file),
            _ => tokenize_file(file, self.errors),
        };
        if matches!(self.mode, Mode::Files | Mode::Broken)
            || self.errors.borrow().err_count() == err_count
        {
            source.modules = self.load_modules(&source.tokens, dir);
        }
        self.opened.pop();
        source
    }

    /// `tokens`の中にある`mod foo;`のファイルを読み込む
    fn load_modules(&mut self, tokens: &[Token], dir: &str) -> HashMap<usize, Source> {
        let mut modules = HashMap::new();
        // 同じモジュールを何度も宣言している場合は、構文解析でエラーになる
        let mut loaded = HashSet::new();
        // 外側にある`{`ごとの、`mod foo {`の`foo`
        let mut outer = vec![];
        for (i, token) in tokens.iter().enumerate() {
            let name = match tokens[..i] {
                [
                    ..,
                    Token {
                        kind: TokenKind::Keyword(Keyword::Mod),
                        ..
                    },
                    Token {
                        kind: TokenKind::Identifier(ref name),
                        ..
                    },
                ] => Some(name),
                _ => None,
            };
            match token.kind {
                TokenKind::OpenDelim(Delimiter::Brace) => outer.push(name),
                TokenKind::CloseDelim(Delimiter::Brace) => {
                    outer.pop();
                }
                TokenKind::Semi => {
                    if let Some(name) = name {
                        let dir = outer
                            .iter()
                            .flatten()
                            .fold(dir.to_string(), |dir, outer| format!("{dir}{outer}/"));
                        if !loaded.insert(format!("{dir}{name}")) {
                            continue;
                        }
                        let at = Location::new(self.errors, &tokens[i - 1..i]);
                        modules.extend(
                            self.load_module(at, name, &dir)
                                .map(|source| (i - 1, source)),
                        );
                    }
                }
                _ => (),
            }
        }
        modules
    }

    fn load_module(&mut self, at: Location, name: &str, dir: &str) -> Option<Source> {
        let candidates = [format!("{dir}{name}.ad"), format!("{dir}{name}/mod.ad")];
        if matches!(self.files, Files::Disk(_)) {
            for path in &candidates {
                if let Err(e) = check_links(Path::new(path)) {
                    report_error(
                        at,
                        Code::FileNotLoaded,
                        &format!("couldn't read `{path}`: {e}"),
                    );
                    return None;
                }
            }
        }
        let path = match candidates.each_ref().map(|path| self.is_file(path)) {
            [true, false] => &candidates[0],
            [false, true] => &candidates[1],
            [false, false] if self.mode != Mode::Program => return None,
            [false, false] => {
                module_file_not_found(at, name);
                at.help(&format!(
                    "to create the module `{name}`, create the file `{}` or `{}`",
                    candidates[0], candidates[1]
                ));
                return None;
            }
            [true, true] => {
                report_error(
                    at,
                    Code::FileNotLoaded,
                    &format!(
                        "file for module `{name}` found at both `{}` and `{}`",
                        candidates[0], candidates[1]
                    ),
                );
                return None;
            }
        };
        let canonical = self.canonicalize(path);
        if let Some(i) = self
            .opened
            .iter()
            .position(|(opened, _)| *opened == canonical)
        {
            let cycle = self.opened[i..]
                .iter()
                .map(|(_, path)| path)
                .chain([path])
                .map(|path| format!("`{path}`"))
                .collect::<Vec<_>>();
            report_error(
                at,
                Code::FileNotLoaded,
                &format!("circular modules: {}", cycle.join(" -> ")),
            );
            return None;
        }
        let text = self
            .read(path)
            .map_err(|e| {
                report_error(
                    at,
                    Code::FileNotLoaded,
                    &format!("couldn't read `{path}`: {e}"),
                )
            })
            .ok()?;
        Some(self.load(path.clone(), text, &format!("{dir}{name}/")))
    }
}

/// 同じファイルかどうかを比較するためのパス
pub fn canonicalize(path: &str) -> PathBuf {
    fs::canonicalize(path).unwrap_or_else(|_| {
        // まだないファイルは、それを置くディレクトリで比較する
        let (dir, name) = path.split_at(parent_dir(path).len());
        let dir = fs::canonicalize(if dir.is_empty() { "." } else { dir });
        dir.map_or_else(|_| PathBuf::from(path), |dir| dir.join(name))
    })
}
