//! `adelie.toml`の`path`で指定した、Adelieのライブラリ
//!
//! ```toml
//! [dependencies]
//! "MyUtils" = { path = "../my_utils" }
//! ```
//!
//! `../my_utils/lib.ad`が、ライブラリの最初のファイルになる。ライブラリも、自分の`adelie.toml`で、他のライブラリを使える。
//! 同じディレクトリは、複数の場所から違う名前で使っていても、1つのライブラリになる

use crate::error::{Code, Errors, Failure, report_error};
use crate::network::check_links;
use crate::package::manifest::{Dependency, LIBRARY_MAIN, LocalLibrary, MANIFEST, Manifest, at};
use crate::package::toml::Word;
use crate::package::version::{compare, normalize_version};
use crate::program::krate::library_root;
use crate::source::{self, Source, canonicalize, parent_dir};
use std::cell::RefCell;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;

/// プログラムが使うライブラリ
#[derive(Debug)]
pub struct Library {
    /// 最初のファイル
    pub path: String,
    /// 最も外側のモジュールの名前
    pub root: String,
    /// 使っているライブラリの、このライブラリの中での名前
    pub names: Vec<LibraryName>,
    packages: Vec<Dependency>,
}

/// `[dependencies]`に書いた名前と、それが指すライブラリの、`Workspace::libraries`での番号
#[derive(Debug)]
pub struct LibraryName {
    pub name: Word,
    pub index: usize,
}

/// プログラムと、それが使う全てのライブラリ
#[derive(Debug, Default)]
pub struct Workspace {
    /// プログラムが使っているライブラリの、プログラムでの名前
    pub names: Vec<LibraryName>,
    /// 全てのライブラリ。他のライブラリが使っているものを、先に並べる
    pub libraries: Vec<Library>,
    /// プログラムと、全てのライブラリが使う、.NETのパッケージ
    pub packages: Vec<Dependency>,
}

impl Workspace {
    /// `manifest`は、プログラムの`adelie.toml`。誤りは、`errors`に報告する
    pub fn load(manifest: Option<&Manifest>, errors: &RefCell<Errors>) -> Self {
        let Some(manifest) = manifest else {
            return Self::default();
        };
        let mut finder = Finder {
            errors,
            libraries: vec![],
            found: HashMap::new(),
            opened: vec![],
        };
        let names = finder.find_all(manifest);
        let mut workspace = Workspace {
            names,
            libraries: finder.libraries,
            packages: vec![],
        };
        workspace.name_roots();
        workspace.packages = workspace.merge_packages(&manifest.dependencies, errors);
        workspace
    }

    /// 全てのライブラリを、字句解析まで行う。`libraries`と同じ順番に並べる
    pub fn load_sources(&self, errors: &Rc<RefCell<Errors>>) -> Result<Vec<Source>, Failure> {
        let load = |library: &Library| {
            source::load(&library.path, errors).map_err(|e| Failure::file(&library.path, &e))
        };
        self.libraries.iter().map(load).collect()
    }

    /// 最も外側のモジュールに、`adelie.toml`に書いた名前を付ける。
    /// 複数の名前がある場合は、プログラムに書いたものを優先する。違うライブラリが同じ名前の場合は、番号で区別する
    fn name_roots(&mut self) {
        let of_libraries = self.libraries.iter().rev();
        let names = (self.names.iter())
            .chain(of_libraries.flat_map(|library| &library.names))
            .map(|LibraryName { name, index }| (name.text.clone(), *index))
            .collect::<Vec<_>>();
        let mut counts: HashMap<String, usize> = HashMap::new();
        for (name, index) in names {
            let root = &mut self.libraries[index].root;
            if root.is_empty() {
                let count = counts.entry(name.clone()).or_default();
                *count += 1;
                *root = library_root(&name, *count);
            }
        }
    }

    /// 全ての.NETのパッケージ。`own`は、プログラムの`adelie.toml`に書いたもの。
    /// 複数のライブラリが、違うバージョンを使っている場合は、最も新しいものだけを使う
    fn merge_packages(&self, own: &[Dependency], errors: &RefCell<Errors>) -> Vec<Dependency> {
        let normalized = |dependency: &Dependency| {
            normalize_version(&dependency.version.text).unwrap_or_default()
        };
        let mut packages = own.to_vec();
        for library in &self.libraries {
            for package in &library.packages {
                let is_same =
                    |other: &Dependency| other.name.text.eq_ignore_ascii_case(&package.name.text);
                let Some(i) = packages.iter().position(is_same) else {
                    packages.push(package.clone());
                    continue;
                };
                if compare(&normalized(package), &normalized(&packages[i])).is_le() {
                    continue;
                }
                // 書いてあるものとは違うバージョンを使うことになるので、プログラムに書いたものは変えない
                if let Some(own) = own.get(i) {
                    let Dependency { name, version } = own;
                    let at = at(version, errors);
                    report_error(
                        at,
                        Code::InvalidLibrary,
                        &format!(
                            "`{}` {} is older than the version that a library uses",
                            name.text, version.text
                        ),
                    );
                    at.help(&format!(
                        "`{}` uses `{}`, so write it or a later one",
                        package.version.token.file.path, package.version.text
                    ));
                    continue;
                }
                packages[i] = package.clone();
            }
        }
        packages
    }
}

/// ライブラリが使うライブラリを、再帰で調べる深さの上限
const MAX_DEPTH: usize = 100;

struct Finder<'e> {
    errors: &'e RefCell<Errors>,
    libraries: Vec<Library>,
    /// 既に見つけたライブラリの、ディレクトリと番号
    found: HashMap<PathBuf, usize>,
    /// 調べている途中のライブラリの、ディレクトリと名前
    opened: Vec<(PathBuf, String)>,
}

impl Finder<'_> {
    /// `manifest`に書いた、全てのライブラリ
    fn find_all(&mut self, manifest: &Manifest) -> Vec<LibraryName> {
        let find = |library: &LocalLibrary| {
            Some(LibraryName {
                name: library.name.clone(),
                index: self.find(&manifest.dir, library)?,
            })
        };
        manifest.libraries.iter().filter_map(find).collect()
    }

    /// `dir`の`adelie.toml`に書いたライブラリの番号。誤りがある場合は、報告して`None`を返す
    fn find(&mut self, dir: &str, library: &LocalLibrary) -> Option<usize> {
        let LocalLibrary { name, path } = library;
        let at = at(path, self.errors);
        let main = format!("{dir}{}/{LIBRARY_MAIN}", path.text.trim_end_matches('/'));
        if let Err(e) = check_links(Path::new(&main)) {
            report_error(
                at,
                Code::InvalidLibrary,
                &format!("couldn't read `{main}`: {e}"),
            );
            return None;
        }
        if !Path::new(&main).is_file() {
            report_error(
                at,
                Code::InvalidLibrary,
                &format!("the library `{main}` is not found"),
            );
            at.help(&format!(
                "the path is relative to the directory of `{MANIFEST}`, and the first file of a library is `{LIBRARY_MAIN}`"
            ));
            return None;
        }
        let key = canonicalize(parent_dir(&main));
        if let Some(begin) = self.opened.iter().position(|(opened, _)| *opened == key) {
            let names = self.opened[begin..].iter().map(|(_, name)| name);
            let names = names.chain([&name.text]).map(|name| format!("`{name}`"));
            let cycle = names.collect::<Vec<_>>().join(" -> ");
            report_error(
                at,
                Code::InvalidLibrary,
                &format!("the library uses itself: {cycle}"),
            );
            return None;
        }
        if let Some(index) = self.found.get(&key) {
            return Some(*index);
        }
        if self.opened.len() == MAX_DEPTH {
            report_error(
                at,
                Code::InvalidLibrary,
                "the libraries are nested too deeply",
            );
            return None;
        }
        let manifest = match Manifest::find(&main, self.errors) {
            Ok(manifest) => manifest,
            Err(failure) => {
                failure.report(at);
                return None;
            }
        };
        self.opened.push((key.clone(), name.text.clone()));
        let names = manifest.as_ref().map(|manifest| self.find_all(manifest));
        self.opened.pop();
        self.libraries.push(Library {
            path: main,
            root: String::new(),
            names: names.unwrap_or_default(),
            packages: manifest.map_or(vec![], |manifest| manifest.dependencies),
        });
        let index = self.libraries.len() - 1;
        self.found.insert(key, index);
        Some(index)
    }
}
