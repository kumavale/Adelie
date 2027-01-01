//! `include_str!`などで、プログラムに埋め込むファイル
//!
//! 全てのファイルを1つのリソースにまとめて、先頭からの位置で取り出す。取り出す関数は、`library/std/rt.ad`の`embed`にある。
//!
//! 他の人が書いたプログラムをコンパイルしただけで、関係のないファイルが入らないように、
//! `adelie.toml`があるディレクトリの中にあるものだけを読み込む。`adelie.toml`がない場合は、最初のファイルがあるディレクトリになる

use crate::package::layout::Layout;
use crate::source::parent_dir;
use std::collections::HashMap;
use std::fs::{self, Metadata};
use std::io;
use std::path::PathBuf;
use std::rc::Rc;

/// 埋め込むファイルの、大きさの合計の上限
const MAX_SIZE: usize = 256 * 1024 * 1024;
/// 文字列リテラルとして出力する、ファイルの大きさの合計の上限。超えた分は、リソースに入れる。
/// 文字列リテラルの合計が約16MBを超えると、ilasmが失敗する
const MAX_LITERALS: usize = 1024 * 1024;

type Result<T> = std::result::Result<T, IncludeError>;

/// ファイルを埋め込めない理由と、直し方
#[derive(Debug)]
pub struct IncludeError {
    pub message: String,
    pub help: Option<String>,
}

impl IncludeError {
    fn new(message: String) -> Self {
        IncludeError {
            message,
            help: None,
        }
    }

    fn with_help(message: String, help: &str) -> Self {
        IncludeError {
            message,
            help: Some(help.to_string()),
        }
    }
}

/// `include_str!`の結果
pub enum Text {
    Literal(String),
    /// リソースの中の位置
    Resource(i32),
}

/// プログラムに埋め込むリソース
#[derive(Debug, Default)]
pub struct Resource {
    /// 何も埋め込まない場合は空になる
    pub data: Rc<Vec<u8>>,
    /// 読み込んだファイル。文字列リテラルとして出力するものも含む
    pub files: Vec<PathBuf>,
}

/// 埋め込んだものの種類
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Kind {
    Text,
    Bytes,
    Dir,
}

/// ファイルを読み込んで、`Resource`を作る。
/// ファイルの場所は、`root`からの相対パスを、名前ごとに分けたもので表す
#[derive(Debug)]
pub struct Embedder {
    root: Root,
    /// それぞれのファイルは、内容の長さと、内容になる。
    /// ディレクトリは、ファイルの数と、それぞれのファイルのパスの長さ、パス、位置になる
    data: Vec<u8>,
    files: Vec<PathBuf>,
    /// 文字列リテラルとして出力した、ファイルの大きさの合計
    literals: usize,
}

/// 埋め込むファイルを探すディレクトリ。プログラムと、それぞれのライブラリで違う
#[derive(Debug)]
pub struct Root {
    layout: Layout,
    /// `layout.dir()`の絶対パス
    path: Option<PathBuf>,
    /// 既に埋め込んだものの位置
    starts: HashMap<(Kind, Vec<String>), i32>,
}

impl Root {
    fn new(layout: &Layout) -> Self {
        Root {
            layout: layout.clone(),
            path: None,
            starts: HashMap::new(),
        }
    }
}

impl Embedder {
    pub fn new(layout: &Layout) -> Self {
        Embedder {
            root: Root::new(layout),
            data: vec![],
            files: vec![],
            literals: 0,
        }
    }

    /// ライブラリの解析を始める。それまでのディレクトリを返す
    pub fn enter(&mut self, library: &Layout) -> Root {
        std::mem::replace(&mut self.root, Root::new(library))
    }

    /// `enter`で始めた、ライブラリの解析を終える
    pub fn leave(&mut self, outer: Root) {
        self.root = outer;
    }

    pub fn finish(&mut self) -> Resource {
        Resource {
            data: Rc::new(std::mem::take(&mut self.data)),
            files: std::mem::take(&mut self.files),
        }
    }

    /// ソースファイル`source`に書いた、`include_str!(path)`
    pub fn text(&mut self, source: &str, path: &str) -> Result<Text> {
        let names = self.resolve(source, path)?;
        let key = (Kind::Text, names);
        if let Some(start) = self.root.starts.get(&key) {
            return Ok(Text::Resource(*start));
        }
        let text = String::from_utf8(self.read(&key.1)?).map_err(|_| {
            IncludeError::with_help(
                format!("`{}` is not valid UTF-8", self.show(&key.1)),
                "use `include_bytes!` to embed a file that is not text",
            )
        })?;
        // 実行時にファイルを読み込む`std::fs`と同じように、BOMは取り除く
        let text = text.strip_prefix('\u{feff}').unwrap_or(&text);
        if self.literals + text.len() <= MAX_LITERALS {
            self.literals += text.len();
            return Ok(Text::Literal(text.to_string()));
        }
        let start = self.push_block(text.as_bytes())?;
        self.root.starts.insert(key, start);
        Ok(Text::Resource(start))
    }

    /// `include_bytes!(path)`の、リソースの中の位置
    pub fn bytes(&mut self, source: &str, path: &str) -> Result<i32> {
        let names = self.resolve(source, path)?;
        self.push_file(names)
    }

    /// `include_dir!(path)`の、リソースの中の位置
    pub fn dir(&mut self, source: &str, path: &str) -> Result<i32> {
        let names = self.resolve(source, path)?;
        // ホームディレクトリなどに置いたプログラムが、関係のないファイルを全て含むのを防ぐ
        if names.is_empty() {
            return Err(IncludeError::with_help(
                "the whole directory of the program cannot be embedded".to_string(),
                "put the files in a directory in it, such as `include_dir!(\"assets\")`",
            ));
        }
        let key = (Kind::Dir, names);
        if let Some(start) = self.root.starts.get(&key) {
            return Ok(*start);
        }
        let mut entries = vec![];
        for (path, names) in self.files_in(&key.1)? {
            entries.push((path, self.push_file(names)?));
        }
        let start = self.position()?;
        self.push(&(entries.len() as u32).to_le_bytes())?;
        for (path, file) in entries {
            self.push_block(path.as_bytes())?;
            self.push(&file.to_le_bytes())?;
        }
        self.root.starts.insert(key, start);
        Ok(start)
    }

    /// エラーに表示するパス
    fn show(&self, names: &[String]) -> String {
        format!("{}{}", self.root.layout.dir(), names.join("/"))
    }

    /// `source`から見た相対パス`path`の場所
    fn resolve(&self, source: &str, path: &str) -> Result<Vec<String>> {
        // Windowsでは、`C:a.txt`や`a.txt:stream`のように、`:`に特別な意味がある
        if path.is_empty() || path.starts_with('/') || path.contains(['\\', ':']) {
            return Err(IncludeError::with_help(
                format!("`{path}` cannot be used as the path of a file to embed"),
                "write a relative path separated by `/`, such as `assets/logo.png`",
            ));
        }
        let layout = &self.root.layout;
        // `mod foo;`で読み込んだファイルのパスは、最初のファイルのディレクトリの後ろに、`/`で区切ったモジュールの名前を付けたもの
        let source_dir = parent_dir(&layout.main);
        let source = source.strip_prefix(source_dir).unwrap_or(source);
        let names = (layout.source_dir().into_iter()).chain(source.split('/'));
        let mut names = names.map(str::to_string).collect::<Vec<_>>();
        names.pop();
        for name in path.split('/') {
            match name {
                "" | "." => (),
                ".." if names.pop().is_none() => {
                    return Err(IncludeError::with_help(
                        format!("`{path}` is outside the directory of the program"),
                        &format!(
                            "only the files in the directory of `{}` can be embedded",
                            layout.landmark()
                        ),
                    ));
                }
                ".." => (),
                _ => names.push(name.to_string()),
            }
        }
        Ok(names)
    }

    /// `names`の絶対パス。
    /// シンボリックリンクは、`dir`の外やネットワークの先を指していることがあるので、たどらずにエラーにする
    fn find(&mut self, names: &[String]) -> Result<(PathBuf, Metadata)> {
        let mut path = match &self.root.path {
            Some(root) => root.clone(),
            None => {
                let dir = match self.root.layout.dir() {
                    "" => ".",
                    dir => dir,
                };
                // Windowsでは`\\?\`で始まるパスになり、`CON`や`a.txt.`のような名前も、特別な意味を持たなくなる
                let root = fs::canonicalize(dir).map_err(|e| read_error(dir, &e))?;
                self.root.path.insert(root).clone()
            }
        };
        let mut metadata =
            fs::symlink_metadata(&path).map_err(|e| read_error(self.root.layout.dir(), &e))?;
        for (i, name) in names.iter().enumerate() {
            path.push(name);
            let shown = self.show(&names[..=i]);
            metadata = fs::symlink_metadata(&path).map_err(|e| match e.kind() {
                io::ErrorKind::NotFound => IncludeError::with_help(
                    format!("`{shown}` does not exist"),
                    "write the path relative to the directory of this source file",
                ),
                _ => read_error(&shown, &e),
            })?;
            if metadata.is_symlink() {
                return Err(symlink_error(&shown));
            }
        }
        Ok((path, metadata))
    }

    fn read(&mut self, names: &[String]) -> Result<Vec<u8>> {
        let (path, metadata) = self.find(names)?;
        let shown = self.show(names);
        if metadata.is_dir() {
            return Err(IncludeError::with_help(
                format!("`{shown}` is a directory"),
                "use `include_dir!` to embed the files in a directory",
            ));
        }
        if !metadata.is_file() {
            return Err(special_file_error(&shown));
        }
        self.check_size(usize::try_from(metadata.len()).unwrap_or(usize::MAX))?;
        let content = fs::read(&path).map_err(|e| read_error(&shown, &e))?;
        self.files.push(path);
        Ok(content)
    }

    /// ディレクトリの中にある全てのファイルの、ディレクトリからのパスと場所。パスの順に並べる。
    /// `.git`や`.env`のように、`.`で始まるものは含まない
    fn files_in(&mut self, names: &[String]) -> Result<Vec<(String, Vec<String>)>> {
        let (root, metadata) = self.find(names)?;
        if !metadata.is_dir() {
            return Err(IncludeError::with_help(
                format!("`{}` is not a directory", self.show(names)),
                "use `include_str!` or `include_bytes!` to embed a file",
            ));
        }
        let mut files = vec![];
        // ディレクトリの入れ子は深いことがあるので、再帰はしない
        let mut dirs = vec![(root, names.to_vec())];
        while let Some((path, dir)) = dirs.pop() {
            let shown = self.show(&dir);
            for entry in fs::read_dir(path).map_err(|e| read_error(&shown, &e))? {
                let entry = entry.map_err(|e| read_error(&shown, &e))?;
                let name = entry.file_name();
                if name.to_string_lossy().starts_with('.') {
                    continue;
                }
                let name = name.into_string().map_err(|name| {
                    IncludeError::new(format!(
                        "the name of `{shown}/{}` is not valid Unicode",
                        name.to_string_lossy()
                    ))
                })?;
                let file = [&dir[..], &[name]].concat();
                let shown = self.show(&file);
                let file_type = entry.file_type().map_err(|e| read_error(&shown, &e))?;
                if file_type.is_symlink() {
                    return Err(symlink_error(&shown));
                } else if file_type.is_dir() {
                    dirs.push((entry.path(), file));
                } else if file_type.is_file() {
                    files.push((file[names.len()..].join("/"), file));
                } else {
                    return Err(special_file_error(&shown));
                }
            }
        }
        files.sort();
        Ok(files)
    }

    fn push_file(&mut self, names: Vec<String>) -> Result<i32> {
        let key = (Kind::Bytes, names);
        if let Some(start) = self.root.starts.get(&key) {
            return Ok(*start);
        }
        let content = self.read(&key.1)?;
        let start = self.push_block(&content)?;
        self.root.starts.insert(key, start);
        Ok(start)
    }

    /// 次に加えるものの位置
    fn position(&self) -> Result<i32> {
        i32::try_from(self.data.len()).map_err(|_| size_error())
    }

    /// 長さと内容を加えて、その位置を返す
    fn push_block(&mut self, content: &[u8]) -> Result<i32> {
        let start = self.position()?;
        let len = u32::try_from(content.len()).map_err(|_| size_error())?;
        self.push(&len.to_le_bytes())?;
        self.push(content)?;
        Ok(start)
    }

    fn push(&mut self, bytes: &[u8]) -> Result<()> {
        self.check_size(bytes.len())?;
        self.data.extend(bytes);
        Ok(())
    }

    /// あと`size`バイトを加えられるか
    fn check_size(&self, size: usize) -> Result<()> {
        if size <= MAX_SIZE.saturating_sub(self.data.len()) {
            Ok(())
        } else {
            Err(size_error())
        }
    }
}

fn read_error(shown: &str, e: &io::Error) -> IncludeError {
    IncludeError::new(format!("couldn't read `{shown}`: {e}"))
}

fn symlink_error(shown: &str) -> IncludeError {
    IncludeError::with_help(
        format!("`{shown}` is a symbolic link"),
        "copy the file, as a link can point outside the directory of the program",
    )
}

/// 名前付きパイプなど。読み込もうとすると、終わらないことがある
fn special_file_error(shown: &str) -> IncludeError {
    IncludeError::new(format!("`{shown}` is not a regular file"))
}

fn size_error() -> IncludeError {
    IncludeError::with_help(
        "the embedded files are too large".to_string(),
        &format!(
            "the limit is {} MiB in total: distribute the large files separately",
            MAX_SIZE / 1024 / 1024
        ),
    )
}
