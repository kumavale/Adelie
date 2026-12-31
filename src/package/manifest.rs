//! `adelie.toml`の読み込み

use crate::dotnet::write_if_changed;
use crate::error::{Code, Errors, Failure, Location, report_error};
use crate::network::check_links;
use crate::package::is_valid_name;
use crate::package::toml::{self, InlineTable, Table, Value, Word};
use crate::package::version::normalize_version;
use crate::source::{SourceFile, parent_dir, read_text};
use crate::syntax::lexer::is_variable_name;
use std::cell::RefCell;
use std::io::ErrorKind;
use std::path::Path;
use std::rc::Rc;

pub const MANIFEST: &str = "adelie.toml";
/// `main`を省略した場合の、最初のファイル
pub const DEFAULT_MAIN: &str = "main.ad";
/// ライブラリの、最初のファイル
pub const LIBRARY_MAIN: &str = "lib.ad";

/// 使うパッケージ
#[derive(Clone, Debug)]
pub struct Dependency {
    pub name: Word,
    /// `adelie.toml`に書いてあるとおりのもの
    pub version: Word,
}

/// `"MyUtils" = { path = "../my_utils" }`と書いた、手元のライブラリ
#[derive(Debug)]
pub struct LocalLibrary {
    /// プログラムで使う名前。識別子を`.`で区切ったもの
    pub name: Word,
    /// `adelie.toml`から見た、`lib.ad`があるディレクトリ。`/`で区切った相対パス
    pub path: Word,
}

#[derive(Debug)]
pub struct Manifest {
    pub file: Rc<SourceFile>,
    /// `adelie.toml`があるディレクトリ。空でなければ、区切りの文字で終わる
    pub dir: String,
    /// 最初のファイルの名前。省略した場合は`None`
    main: Option<String>,
    pub dependencies: Vec<Dependency>,
    pub libraries: Vec<LocalLibrary>,
}

impl Manifest {
    /// `file`と同じディレクトリにある`adelie.toml`。ない場合は`None`。
    /// 誤りがある場合は、`errors`に報告して、`None`を返す
    pub fn find(file: &str, errors: &RefCell<Errors>) -> Result<Option<Self>, Failure> {
        let dir = parent_dir(file).to_string();
        let path = format!("{dir}{MANIFEST}");
        let text = match read_text(&path) {
            Ok(text) => text,
            Err(e) if e.kind() == ErrorKind::NotFound => return Ok(None),
            Err(e) => return Err(Failure::file(&path, &e)),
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
            main: None,
            dependencies: vec![],
            libraries: vec![],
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
                    report_error(
                        at,
                        Code::InvalidManifest,
                        &format!("unknown table `{name}`"),
                    );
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
                        report_error(
                            at,
                            Code::InvalidManifest,
                            "`main` must be the name of a file",
                        );
                        at.help(&format!("it is in the same directory as `{MANIFEST}`"));
                    }
                    self.main = Some(main.text.clone());
                }
                ("main", _) => report_error(key_at, Code::InvalidManifest, "expected a string"),
                (name, _) => {
                    report_error(
                        key_at,
                        Code::InvalidManifest,
                        &format!("unknown name `{name}` in `[package]`"),
                    );
                    key_at.help("only `main` can be specified");
                }
            }
        }
    }

    fn read_dependencies(&mut self, table: &Table, errors: &RefCell<Errors>) {
        for (name, value) in &table.pairs {
            let name_at = at(name, errors);
            if !is_valid_name(&name.text) {
                report_error(
                    name_at,
                    Code::InvalidManifest,
                    &format!("invalid package name `{}`", name.text),
                );
                continue;
            }
            // NuGetは、名前の大文字と小文字を区別しない
            let is_same = |other: &&Word| other.text.eq_ignore_ascii_case(&name.text);
            let packages = self.dependencies.iter().map(|dependency| &dependency.name);
            let mut others = packages.chain(self.libraries.iter().map(|library| &library.name));
            if let Some(other) = others.find(is_same) {
                let other = &other.text;
                report_error(
                    name_at,
                    Code::InvalidManifest,
                    &format!("`{}` is the same package as `{other}`", name.text),
                );
                continue;
            }
            let version = match value {
                Value::String(version) => version,
                Value::Table(table) => {
                    let library = read_library(name, table, errors);
                    self.libraries.extend(library);
                    continue;
                }
                Value::Array(_) => {
                    report_error(
                        name_at,
                        Code::InvalidManifest,
                        "the version of the package must be a string",
                    );
                    name_at.help(&format!("write it as `\"{}\" = \"1.0.0\"`", name.text));
                    continue;
                }
            };
            if normalize_version(&version.text).is_none() {
                let at = at(version, errors);
                report_error(
                    at,
                    Code::InvalidManifest,
                    &format!("invalid version `{}`", version.text),
                );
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
    pub fn save(&self) -> Result<(), Failure> {
        write_if_changed(Path::new(&self.file.path), self.file.text.as_bytes())
    }

    /// 最初のファイルのパス。指定していない場合は、`main.ad`になる。`lib.ad`だけがある場合は、`lib.ad`になる
    pub fn main_path(&self) -> String {
        let path = |name: &str| format!("{}{name}", self.dir);
        if let Some(main) = &self.main {
            return path(main);
        }
        let is_file =
            |path: &str| check_links(Path::new(path)).is_ok() && Path::new(path).is_file();
        let [main, library] = [DEFAULT_MAIN, LIBRARY_MAIN].map(path);
        if !is_file(&main) && is_file(&library) {
            library
        } else {
            main
        }
    }
}

/// `path`が、ライブラリの最初のファイルか
pub fn is_library_main(path: &str) -> bool {
    &path[parent_dir(path).len()..] == LIBRARY_MAIN
}

/// `{ path = "../my_utils" }`。誤りがある場合は、`errors`に報告する
fn read_library(
    name: &Word,
    table: &InlineTable,
    errors: &RefCell<Errors>,
) -> Option<LocalLibrary> {
    let name_at = at(name, errors);
    let mut path = None;
    for (key, value) in &table.pairs {
        if key.text == "path" {
            path = Some(value);
            continue;
        }
        let key_at = at(key, errors);
        report_error(
            key_at,
            Code::InvalidManifest,
            &format!("unknown name `{}` of a library", key.text),
        );
        key_at.help("only `path` can be specified");
        return None;
    }
    let Some(path) = path else {
        report_error(
            name_at,
            Code::InvalidManifest,
            "specify the directory of the library",
        );
        name_at.help(&format!(
            "write it as `\"{}\" = {{ path = \"../directory\" }}`",
            name.text
        ));
        return None;
    };
    // Windowsでは、`C:a`や`\\server\share`のように、`:`と`\`に特別な意味がある
    if path.text.is_empty() || path.text.starts_with('/') || path.text.contains(['\\', ':']) {
        let at = at(path, errors);
        report_error(
            at,
            Code::InvalidManifest,
            &format!("`{}` cannot be used as the path of a library", path.text),
        );
        at.help("write a relative path separated by `/`, such as `../my_utils`");
        return None;
    }
    let is_identifier = |part: &str| is_variable_name(part) && !matches!(part, "self" | "_");
    let (message, example) = match name.text.split('.').next() {
        _ if !name.text.split('.').all(is_identifier) => (
            format!("`{}` cannot be used as a name in a program", name.text),
            name.text.replace('-', "_"),
        ),
        Some(root @ "std") => (
            format!("the name `{root}` is used by the standard library"),
            "my_std".to_string(),
        ),
        Some(root @ "System") => (
            format!("names that start with `{root}` are used by .NET"),
            "MySystem".to_string(),
        ),
        _ => {
            return Some(LocalLibrary {
                name: name.clone(),
                path: path.clone(),
            });
        }
    };
    report_error(name_at, Code::InvalidManifest, &message);
    let example = if example.split('.').all(is_identifier) {
        example
    } else {
        "my_library".to_string()
    };
    name_at.help(&format!(
        "write the name to use in the program before `=`, such as `\"{example}\" = {{ path = \"{}\" }}`",
        path.text
    ));
    None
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

        let manifest = parse(
            "[dependencies]\n\"Taro.Markdown\" = { path = \"../markdown\" }\nMyUtils = { path = '.' }\nA = '1.0'",
        )
        .unwrap();
        let libraries = manifest.libraries.iter();
        let libraries = libraries
            .map(|LocalLibrary { name, path }| (name.text.as_str(), path.text.as_str()))
            .collect::<Vec<_>>();
        assert_eq!(
            libraries,
            [("Taro.Markdown", "../markdown"), ("MyUtils", ".")]
        );
        assert_eq!(manifest.dependencies.len(), 1);
    }

    #[test]
    fn library_main() {
        for (path, expect) in [
            ("lib.ad", true),
            ("../a/lib.ad", true),
            ("mylib.ad", false),
            ("lib.ad/main.ad", false),
        ] {
            assert_eq!(is_library_main(path), expect, "{path}");
        }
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
            ("[dependencies]\na = { path = '../a' }\nA = '1.0'", 1),
            ("[dependencies]\na = '1.0'\nA = { path = '../a' }", 1),
            ("[dependencies]\na = {}", 1),
            ("[dependencies]\na = { version = '1.0' }", 1),
            ("[dependencies]\na = { path = '../a', version = '1.0' }", 1),
            ("[dependencies]\na = { path = '' }", 1),
            ("[dependencies]\na = { path = '/a' }", 1),
            ("[dependencies]\na = { path = 'C:/a' }", 1),
            ("[dependencies]\na = { path = '\\\\server\\share' }", 1),
            ("[dependencies]\na = { path = '//server/share' }", 1),
            ("[dependencies]\na-b = { path = '../a' }", 1),
            ("[dependencies]\n'a.1' = { path = '../a' }", 1),
            ("[dependencies]\nfn = { path = '../a' }", 1),
            ("[dependencies]\ni32 = { path = '../a' }", 1),
            ("[dependencies]\nself = { path = '../a' }", 1),
            ("[dependencies]\n_ = { path = '../a' }", 1),
            ("[dependencies]\nstd = { path = '../a' }", 1),
            ("[dependencies]\n'std.a' = { path = '../a' }", 1),
            ("[dependencies]\n'System.Text' = { path = '../a' }", 1),
            ("[dependencies]\na = ['1.0']", 1),
            ("[dependencies]\na = '[1.0,2.0)'\n[b]", 2),
        ] {
            assert_eq!(parse(text).err(), Some(count), "{text}");
        }
    }
}
