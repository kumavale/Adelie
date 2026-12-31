//! ソースファイルの読み込み
//!
//! `mod foo;`と書くと、`foo.ad`か`foo/mod.ad`をモジュール`foo`の中身として読み込む。
//! ファイルを探す場所は、
//! - 最初のファイルと`mod.ad`では、そのファイルと同じディレクトリ
//! - それ以外の`foo.ad`では、`foo`ディレクトリ
//!
//! になる。`mod a { mod b; }`のように、別のモジュールの中に書いた場合は、さらに`a`ディレクトリの中を探す

use crate::error::{Code, Errors, Location, module_file_not_found, report_error};
use crate::network::check_links;
use crate::standard;
use crate::syntax::keyword::Keyword;
use crate::syntax::lexer;
use crate::syntax::lexer::Lexer;
use crate::syntax::token::{Delimiter, LiteralKind, Token, TokenKind};
use std::cell::{OnceCell, RefCell};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::{fs, io};

/// 読み込んだファイル
#[derive(Debug, PartialEq, Eq)]
pub struct SourceFile {
    pub path: String,
    pub text: String,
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
}

/// 最初のファイルと、そこから`mod foo;`で読み込むファイルを、全て読み込む。
/// 最初のファイル以外を読み込めない場合は、`errors`に報告する
pub fn load(path: &str, errors: &Rc<RefCell<Errors>>) -> io::Result<Source> {
    load_with(path, errors, false)
}

/// `load`と同じように読み込む。ただし、`mod foo;`のファイルが見つからない場合は、報告せずに、読み込まない。
/// 最初のファイルがモジュールの場合は、その中の`mod foo;`のファイルを探す場所が分からない
pub fn load_existing(path: &str, errors: &Rc<RefCell<Errors>>) -> io::Result<Source> {
    load_with(path, errors, true)
}

fn load_with(
    path: &str,
    errors: &Rc<RefCell<Errors>>,
    ignores_missing: bool,
) -> io::Result<Source> {
    let text = read_text(path)?;
    // OSによってエラーの表示が変わらないように、区切りには常に`/`を使う
    let dir = parent_dir(path);
    let mut loader = Loader {
        errors,
        embedded: None,
        ignores_missing,
        opened: vec![],
    };
    Ok(loader.load(path.to_string(), text, dir))
}

/// 内容が`text`のファイル`path`の、字句解析をする。`mod foo;`のファイルは読み込まない
pub fn tokenize(path: String, text: String, errors: &Rc<RefCell<Errors>>) -> Source {
    let file = Rc::new(SourceFile { path, text });
    let err_count = errors.borrow().err_count();
    let tokens = lexer::tokenize(&mut Lexer::new(&file, Rc::clone(errors)));
    if errors.borrow().err_count() == err_count {
        lexer::check_delimiters(&tokens, errors);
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
    Ok(match text.strip_prefix('\u{feff}') {
        Some(text) => text.to_string(),
        None => text,
    })
}

/// 標準ライブラリを読み込む
pub fn load_std(errors: &Rc<RefCell<Errors>>) -> Source {
    let (path, text) = standard::FILES[0];
    let mut loader = Loader {
        errors,
        embedded: Some(standard::FILES),
        ignores_missing: false,
        opened: vec![],
    };
    loader.load(path.to_string(), text.to_string(), "std/")
}

struct Loader<'e> {
    errors: &'e Rc<RefCell<Errors>>,
    /// 埋め込まれているファイルから読み込む場合は、そのパスと内容
    embedded: Option<&'static [(&'static str, &'static str)]>,
    /// 見つからないモジュールを、報告しないか
    ignores_missing: bool,
    /// 読み込んでいる途中のファイル
    opened: Vec<(PathBuf, String)>,
}

impl Loader<'_> {
    fn is_file(&self, path: &str) -> bool {
        match self.embedded {
            Some(files) => files.iter().any(|(file, _)| *file == path),
            None => Path::new(path).is_file(),
        }
    }

    fn read(&self, path: &str) -> io::Result<String> {
        match self.embedded {
            Some(files) => files
                .iter()
                .find(|(file, _)| *file == path)
                .map(|(_, text)| text.to_string())
                .ok_or(io::ErrorKind::NotFound.into()),
            None => read_text(path),
        }
    }

    /// 同じファイルかどうかを比較するためのパス
    fn canonicalize(&self, path: &str) -> PathBuf {
        match self.embedded {
            Some(_) => PathBuf::from(path),
            None => canonicalize(path),
        }
    }

    /// `dir`は、このファイルの中の`mod foo;`のファイルを探すディレクトリ。空でなければ、`/`で終わる
    fn load(&mut self, path: String, text: String, dir: &str) -> Source {
        self.opened.push((self.canonicalize(&path), path.clone()));
        let err_count = self.errors.borrow().err_count();
        let mut source = tokenize(path, text, self.errors);
        if self.errors.borrow().err_count() == err_count {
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
        if self.embedded.is_none() {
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
            [false, false] if self.ignores_missing => return None,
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
    fs::canonicalize(path).unwrap_or_else(|_| PathBuf::from(path))
}
