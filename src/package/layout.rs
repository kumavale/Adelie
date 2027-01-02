//! プログラムとライブラリの、ファイルの配置
//!
//! `adelie.toml`がある場合は、ソースをその隣の`src`に、出力するものを`.target`に置く。
//! ない場合は、最初のファイルと同じディレクトリにあるものだけを使う

use crate::error::Failure;
use crate::network::check_links;
use crate::package::manifest::MANIFEST;
use crate::source::parent_dir;
use std::io::ErrorKind;
use std::path::{Path, is_separator};
use std::{env, fs};

/// ソースを置くディレクトリ
pub const SOURCE_DIR: &str = "src";

/// 1つのプログラムかライブラリの場所
#[derive(Clone, Debug)]
pub struct Layout {
    /// 最初のファイル
    pub main: String,
    /// `adelie.toml`があるディレクトリ。空でなければ、区切りの文字で終わる。ない場合は`None`
    pub project: Option<String>,
    /// 出力するプログラムに入れる、`main`があるディレクトリ。プログラムの`adelie.toml`か、
    /// ない場合は最初のファイルから見たもの。空でなければ、区切りの文字で終わる。e.g. `src/`、`../my_utils/src/`
    pub recorded_dir: String,
}

impl Layout {
    /// `main`が最初のファイルになるプログラム
    pub fn find(main: &str) -> Result<Self, Failure> {
        Ok(Self::new(main, find_project(parent_dir(main))?))
    }

    fn new(main: &str, project: Option<String>) -> Self {
        let mut layout = Layout {
            main: main.to_string(),
            project,
            recorded_dir: String::new(),
        };
        if let Some(sources) = layout.source_dir() {
            layout.recorded_dir = format!("{sources}/");
        }
        layout
    }

    /// `adelie.toml`を使わないもの
    #[cfg(test)]
    pub fn of_file(main: &str) -> Self {
        Self::new(main, None)
    }

    /// 全てのファイルを置くディレクトリ。空でなければ、区切りの文字で終わる
    pub fn dir(&self) -> &str {
        (self.project.as_deref()).unwrap_or_else(|| parent_dir(&self.main))
    }

    /// `dir`から見た、最初のファイルがあるディレクトリ。`dir`と同じ場合は`None`
    pub fn source_dir(&self) -> Option<&'static str> {
        (self.dir() != parent_dir(&self.main)).then_some(SOURCE_DIR)
    }

    /// `dir`がどこなのかを、エラーに表示するためのファイル
    pub fn landmark(&self) -> String {
        match &self.project {
            Some(dir) => format!("{dir}{MANIFEST}"),
            None => self.main.clone(),
        }
    }
}

/// コマンドでファイルを指定しない場合に使う、`adelie.toml`があるディレクトリ。
/// 現在のディレクトリにない場合は、それを含む一番近い`src`の、1つ上を調べる。
/// `src`に関係なく上を探すと、`find_project`と同じ理由で安全ではない
pub fn find_current_project() -> Result<Option<String>, Failure> {
    if has_manifest("")? {
        return Ok(Some(String::new()));
    }
    let current = env::current_dir().unwrap_or_default();
    let Some(depth) = current.ancestors().position(is_source_dir) else {
        return Ok(None);
    };
    let parent = "../".repeat(depth + 1);
    Ok(has_manifest(&parent)?.then_some(parent))
}

fn is_source_dir(path: &Path) -> bool {
    path.file_name().is_some_and(|name| {
        // Windowsでは、`cd SRC`で移動すると、入力したとおりの名前になることがある
        name == SOURCE_DIR || cfg!(windows) && name.eq_ignore_ascii_case(SOURCE_DIR)
    })
}

/// `dir`にあるソースのための`adelie.toml`があるディレクトリ。`dir`が`src`の場合は、1つ上も調べる。
/// それより上も探すと、他の人が置いたファイルで、別の`.dll`を使わせることができてしまう
pub fn find_project(dir: &str) -> Result<Option<String>, Failure> {
    if has_manifest(dir)? {
        return Ok(Some(dir.to_string()));
    }
    match parent_of_sources(dir) {
        Some(parent) if has_manifest(&parent)? => Ok(Some(parent)),
        _ => Ok(None),
    }
}

pub fn has_manifest(dir: &str) -> Result<bool, Failure> {
    let path = format!("{dir}{MANIFEST}");
    check_links(Path::new(&path)).map_err(|e| Failure::file(&path, &e))?;
    // 他の理由で調べられない場合は、読み込む時にエラーになる
    Ok(!fs::metadata(&path).is_err_and(|e| e.kind() == ErrorKind::NotFound))
}

/// `dir`が`src`の場合は、1つ上のディレクトリ
fn parent_of_sources(dir: &str) -> Option<String> {
    let path = dir.trim_end_matches(is_separator);
    match path.rsplit(is_separator).next()? {
        SOURCE_DIR => Some(path[..path.len() - SOURCE_DIR.len()].to_string()),
        // `src`の中で実行した場合など、名前が書かれていない場合
        "" | "." | ".." => {
            let path = Path::new(if dir.is_empty() { "." } else { dir });
            check_links(path).ok()?;
            let path = fs::canonicalize(path).ok()?;
            (path.file_name()? == SOURCE_DIR).then(|| format!("{dir}../"))
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parents_of_sources() {
        for (dir, expect) in [
            ("src/", Some("")),
            ("src//", Some("")),
            ("./src/", Some("./")),
            ("a/src/", Some("a/")),
            ("/src/", Some("/")),
            ("../src/src/", Some("../src/")),
            ("a/", None),
            ("mysrc/", None),
            ("src/a/", None),
            // テストは、`Cargo.toml`があるディレクトリで実行される
            ("", None),
            ("./", None),
            ("src/../", None),
            ("src/package/../", Some("src/package/../../")),
            ("src/./", Some("src/./../")),
            ("/", None),
        ] {
            assert_eq!(parent_of_sources(dir).as_deref(), expect, "{dir}");
        }
    }

    #[test]
    fn directories() {
        let layout =
            |main: &str, project: Option<&str>| Layout::new(main, project.map(str::to_string));
        for (layout, dir, source_dir, landmark) in [
            (layout("main.ad", None), "", None, "main.ad"),
            (layout("src/main.ad", None), "src/", None, "src/main.ad"),
            (layout("a/app.ad", Some("a/")), "a/", None, "a/adelie.toml"),
            (
                layout("src/main.ad", Some("")),
                "",
                Some("src"),
                "adelie.toml",
            ),
            (
                layout("main.ad", Some("../")),
                "../",
                Some("src"),
                "../adelie.toml",
            ),
        ] {
            assert_eq!(layout.dir(), dir, "{layout:?}");
            assert_eq!(layout.source_dir(), source_dir, "{layout:?}");
            assert_eq!(layout.landmark(), landmark, "{layout:?}");
            let recorded_dir = source_dir.map_or("", |_| "src/");
            assert_eq!(layout.recorded_dir, recorded_dir, "{layout:?}");
        }
    }
}
