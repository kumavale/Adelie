//! 開いているファイルが、どのプログラムに含まれるか
//!
//! `mod foo;`で読み込むファイルだけを開いても、`adelie check`と同じ誤りを表示できるように、最初のファイルを探す。
//! 見つけた最初のファイルから、実際に読み込まれる場合だけ、そのプログラムに含まれることにする

use crate::error::Errors;
use crate::package::layout::{SOURCE_DIR, has_manifest};
use crate::package::manifest::{DEFAULT_MAIN, LIBRARY_MAIN, Manifest};
use crate::source::{self, EditedFiles, canonicalize, parent_dir};
use crate::standard;
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::MainFunction;
use crate::syntax::token::{Delimiter, TokenKind};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::path::{PathBuf, is_separator};
use std::rc::Rc;

/// 開いているファイル
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OpenedFile {
    /// 絶対パス
    pub path: String,
    /// `canonicalize`したパス
    pub key: PathBuf,
}

/// 1回で調べるもの
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Target {
    Program {
        /// 最初のファイル
        main: String,
        main_function: MainFunction,
    },
    /// プログラムに含まれないファイル。字句解析だけを行う
    Single {
        file: OpenedFile,
        /// `adelie.toml`のプログラムのものなのに、`mod foo;`が書かれていないか
        is_unused: bool,
    },
}

impl Target {
    /// `file`だけで、1つのプログラムになるもの。モジュールかもしれないので、`main`関数がなくてもよい
    pub fn standalone(file: &OpenedFile) -> Self {
        Target::Program {
            main: file.path.clone(),
            main_function: MainFunction::Optional,
        }
    }

    /// 調べた結果を区別するための、ファイル
    pub fn key(&self) -> PathBuf {
        match self {
            Target::Program { main, .. } => canonicalize(main),
            Target::Single { file, .. } => file.key.clone(),
        }
    }
}

/// `opened`の誤りを全て表示するために、調べる必要があるもの
pub fn find_targets(opened: &[OpenedFile], edited: &EditedFiles) -> Vec<Target> {
    let mut finder = Finder {
        edited,
        files: HashMap::new(),
    };
    let mut targets = vec![];
    let mut others = vec![];
    for file in opened {
        match finder.find(file) {
            Found::Target(target) => targets.push(target),
            Found::Unknown => others.push(file),
        }
    }
    // `adelie.toml`がなく、最初のファイルの名前も分からない場合は、開いているものの中から探す
    for file in &others {
        let is_module = others
            .iter()
            .any(|other| finder.contains(&other.path, file) && !finder.contains(&file.path, other));
        if !is_module {
            targets.push(Target::standalone(file));
        }
    }
    let mut keys = HashSet::new();
    targets.retain(|target| keys.insert(target.key()));
    targets
}

enum Found {
    Target(Target),
    /// 最初のファイルかもしれない
    Unknown,
}

struct Finder<'a> {
    edited: &'a EditedFiles,
    /// 最初のファイルのパスと、そこから読み込むファイル
    files: HashMap<String, HashSet<PathBuf>>,
}

impl Finder<'_> {
    /// `main`が最初のファイルになるプログラムに、`file`が含まれるか
    fn contains(&mut self, main: &str, file: &OpenedFile) -> bool {
        let files = self.files.entry(main.to_string()).or_insert_with(|| {
            // 読み込めないファイルは、プログラムではない
            source::find_files(main, self.edited).unwrap_or_default()
        });
        files.contains(&file.key)
    }

    fn find(&mut self, file: &OpenedFile) -> Found {
        if standard::is_source(&file.path) {
            return Found::Target(Target::Single {
                file: file.clone(),
                is_unused: false,
            });
        }
        let program = |main: String, main_function| {
            Found::Target(Target::Program {
                main,
                main_function,
            })
        };
        let mut dir = parent_dir(&file.path);
        loop {
            let manifest = match has_manifest(dir) {
                Ok(true) => Some(load_mains(dir)),
                _ => None,
            };
            let has_manifest = manifest.is_some();
            let names = [DEFAULT_MAIN, LIBRARY_MAIN].map(|name| format!("{dir}{name}"));
            for main in manifest.into_iter().flatten().chain(names) {
                if self.contains(&main, file) {
                    return program(main, MainFunction::RequiredInProgram);
                }
            }
            if has_manifest {
                break;
            }
            let parent = parent_dir(dir.trim_end_matches(is_separator));
            if parent.is_empty() || parent.len() >= dir.len() {
                return Found::Unknown;
            }
            dir = parent;
        }
        // 別のプログラムが、同じ`adelie.toml`を使っていることもある
        if self.has_main(file) {
            return program(file.path.clone(), MainFunction::RequiredInProgram);
        }
        Found::Target(Target::Single {
            file: file.clone(),
            is_unused: true,
        })
    }

    /// `file`に、`main`関数があるか
    fn has_main(&self, file: &OpenedFile) -> bool {
        let errors = Rc::new(RefCell::new(Errors::new()));
        let Some(text) = self.edited.0.get(&file.key) else {
            return false;
        };
        let tokens = source::tokenize(file.path.clone(), text.to_string(), &errors).tokens;
        let mut depth = 0usize;
        let mut is_after_fn = false;
        tokens.iter().any(|token| {
            match &token.kind {
                TokenKind::OpenDelim(Delimiter::Brace) => depth += 1,
                TokenKind::CloseDelim(Delimiter::Brace) => depth = depth.saturating_sub(1),
                TokenKind::Identifier(name) if name == "main" && is_after_fn && depth == 0 => {
                    return true;
                }
                _ => (),
            }
            is_after_fn = token.kind == TokenKind::Keyword(Keyword::Fn);
            false
        })
    }
}

/// `dir`の`adelie.toml`の、最初のファイルになるもの
fn load_mains(dir: &str) -> Vec<String> {
    let errors = RefCell::new(Errors::new());
    match Manifest::load(dir, &errors) {
        Ok(Some(manifest)) => {
            let main = manifest.main_path().ok();
            main.into_iter().chain([manifest.library_path()]).collect()
        }
        // 誤りは、プログラムを調べる時に報告する
        _ => [DEFAULT_MAIN, LIBRARY_MAIN]
            .map(|name| format!("{dir}{SOURCE_DIR}/{name}"))
            .into(),
    }
}
