//! `adelie.toml`の読み込み

use crate::dotnet::write_if_changed;
use crate::error::{Errors, Location, e0000};
use crate::package::is_valid_name;
use crate::package::toml::{self, Table, Value, Word};
use crate::package::version::normalize_version;
use crate::source::{SourceFile, parent_dir, read_text};
use std::cell::RefCell;
use std::io::ErrorKind;
use std::path::Path;
use std::rc::Rc;

pub const MANIFEST: &str = "adelie.toml";
/// `main`を省略した場合の、最初のファイル
const DEFAULT_MAIN: &str = "main.ad";

/// 使うパッケージ
#[derive(Debug)]
pub struct Dependency {
    pub name: Word,
    /// `adelie.toml`に書いてあるとおりのもの
    pub version: Word,
}

#[derive(Debug)]
pub struct Manifest {
    pub file: Rc<SourceFile>,
    /// `adelie.toml`があるディレクトリ。空でなければ、区切りの文字で終わる
    pub dir: String,
    /// 最初のファイルの名前
    main: String,
    pub dependencies: Vec<Dependency>,
}

impl Manifest {
    /// `file`と同じディレクトリにある`adelie.toml`。ない場合は`None`。
    /// 誤りがある場合は、`errors`に報告して、`None`を返す
    pub fn find(file: &str, errors: &RefCell<Errors>) -> Result<Option<Self>, String> {
        let dir = parent_dir(file).to_string();
        let path = format!("{dir}{MANIFEST}");
        let text = match read_text(&path) {
            Ok(text) => text,
            Err(e) if e.kind() == ErrorKind::NotFound => return Ok(None),
            Err(e) => return Err(format!("{path}: {e}")),
        };
        let file = Rc::new(SourceFile { path, text });
        Ok(Self::parse(dir, &file, errors).ok())
    }

    /// 現在のディレクトリに新しく作る、空の`adelie.toml`
    pub fn empty() -> Self {
        let file = Rc::new(SourceFile {
            path: MANIFEST.to_string(),
            text: String::new(),
        });
        Self::new(String::new(), file)
    }

    fn new(dir: String, file: Rc<SourceFile>) -> Self {
        Manifest {
            file,
            dir,
            main: DEFAULT_MAIN.to_string(),
            dependencies: vec![],
        }
    }

    pub fn parse(dir: String, file: &Rc<SourceFile>, errors: &RefCell<Errors>) -> Result<Self, ()> {
        let tables = toml::parse(file, errors)?;
        let mut manifest = Self::new(dir, Rc::clone(file));
        for table in &tables {
            match table.name.text.as_str() {
                "package" if !table.is_array => manifest.read_package(table, errors),
                "dependencies" if !table.is_array => manifest.read_dependencies(table, errors),
                name => {
                    let at = at(&table.name, errors);
                    e0000(at, &format!("unknown table `{name}`"));
                    at.help("write `[package]` or `[dependencies]`");
                }
            }
        }
        if errors.borrow().any_deny() {
            return Err(());
        }
        Ok(manifest)
    }

    fn read_package(&mut self, table: &Table, errors: &RefCell<Errors>) {
        for (key, value) in &table.pairs {
            let key_at = at(key, errors);
            match (key.text.as_str(), value) {
                ("main", Value::String(main)) => {
                    // `adelie.toml`は、最初のファイルと同じディレクトリにあるものだけを使う
                    if main.text.is_empty() || main.text.contains(['/', '\\', ':']) {
                        let at = at(main, errors);
                        e0000(at, "`main` must be the name of a file");
                        at.help(&format!("it is in the same directory as `{MANIFEST}`"));
                    }
                    self.main = main.text.clone();
                }
                ("main", _) => e0000(key_at, "expected a string"),
                (name, _) => {
                    e0000(key_at, &format!("unknown name `{name}` in `[package]`"));
                    key_at.help("only `main` can be specified");
                }
            }
        }
    }

    fn read_dependencies(&mut self, table: &Table, errors: &RefCell<Errors>) {
        for (name, value) in &table.pairs {
            let name_at = at(name, errors);
            if !is_valid_name(&name.text) {
                e0000(name_at, &format!("invalid package name `{}`", name.text));
                continue;
            }
            // NuGetは、名前の大文字と小文字を区別しない
            let is_same = |other: &&Dependency| other.name.text.eq_ignore_ascii_case(&name.text);
            if let Some(other) = self.dependencies.iter().find(is_same) {
                let other = &other.name.text;
                e0000(
                    name_at,
                    &format!("`{}` is the same package as `{other}`", name.text),
                );
                continue;
            }
            let Value::String(version) = value else {
                e0000(name_at, "the version of the package must be a string");
                name_at.help(&format!("write it as `\"{}\" = \"1.0.0\"`", name.text));
                continue;
            };
            if normalize_version(&version.text).is_none() {
                let at = at(version, errors);
                e0000(at, &format!("invalid version `{}`", version.text));
                at.help("write the exact version, such as `1.2.3`");
                continue;
            }
            self.dependencies.push(Dependency {
                name: name.clone(),
                version: version.clone(),
            });
        }
    }

    /// `[dependencies]`に書いてある、パッケージ`name`のバージョン
    pub fn version(&self, name: &str) -> Option<&str> {
        let mut dependencies = self.dependencies.iter();
        dependencies
            .find(|dependency| dependency.name.text.eq_ignore_ascii_case(name))
            .map(|dependency| dependency.version.text.as_str())
    }

    /// 変更した内容を書き込む
    pub fn save(&self) -> Result<(), String> {
        write_if_changed(Path::new(&self.file.path), self.file.text.as_bytes())
    }

    /// 最初のファイルのパス
    pub fn main_path(&self) -> String {
        format!("{}{}", self.dir, self.main)
    }
}

pub fn at<'a>(word: &'a Word, errors: &'a RefCell<Errors>) -> Location<'a> {
    Location::new(errors, std::slice::from_ref(&word.token))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// 報告したエラーの数を`Err`で返す
    fn parse(text: &str) -> Result<Manifest, usize> {
        let file = Rc::new(SourceFile {
            path: "a/adelie.toml".to_string(),
            text: text.to_string(),
        });
        let errors = RefCell::new(Errors::new());
        Manifest::parse("a/".to_string(), &file, &errors).map_err(|()| errors.borrow().err_count())
    }

    #[test]
    fn valid() {
        let manifest = parse("[dependencies]\n\"A.B\" = \"1.0\"\nc = '2.0.0-rc.1'").unwrap();
        assert_eq!(manifest.main_path(), "a/main.ad");
        let dependencies = manifest.dependencies.iter();
        let dependencies = dependencies
            .map(|Dependency { name, version }| (name.text.as_str(), version.text.as_str()))
            .collect::<Vec<_>>();
        assert_eq!(dependencies, [("A.B", "1.0"), ("c", "2.0.0-rc.1")]);

        let manifest = parse("[package]\nmain = \"app.ad\"").unwrap();
        assert_eq!(manifest.main_path(), "a/app.ad");
        assert!(manifest.dependencies.is_empty());
        assert_eq!(parse("").unwrap().main_path(), "a/main.ad");
    }

    #[test]
    fn invalid() {
        for (text, count) in [
            ("[packages]", 1),
            ("[[package]]", 1),
            ("[[dependencies]]", 1),
            ("[package]\nname = 'a'", 1),
            ("[package]\nmain = ['a.ad']", 1),
            ("[package]\nmain = 'src/main.ad'", 1),
            ("[package]\nmain = '..\\main.ad'", 1),
            ("[package]\nmain = 'C:main.ad'", 1),
            ("[package]\nmain = ''", 1),
            ("[dependencies]\n'../a' = '1.0'\n'b' = '*'", 2),
            ("[dependencies]\na = '1.0'\nA = '1.0'", 1),
            ("[dependencies]\na = { path = '../a' }\nb = '*'", 1),
            ("[dependencies]\na = ['1.0']", 1),
            ("[dependencies]\na = '[1.0,2.0)'\n[b]", 2),
        ] {
            assert_eq!(parse(text).err(), Some(count), "{text}");
        }
    }
}
