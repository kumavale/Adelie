//! `adelie.lock`の読み書き。使うパッケージの、正確なバージョンと内容を記録する
//!
//! プログラムと一緒に配布されるので、他の人が書き換えたものかもしれない。パスとして使う前に、全ての値を確認する

use crate::dotnet::write_if_changed;
use crate::error::{Errors, e0000};
use crate::package::manifest::at;
use crate::package::toml::{self, Table, Value, Word, quote};
use crate::package::{is_valid_name, normalize_version};
use crate::source::{SourceFile, read_text};
use std::cell::RefCell;
use std::io::ErrorKind;
use std::path::Path;
use std::rc::Rc;

pub const LOCK: &str = "adelie.lock";
/// 書き方を変えた時に、古い`adelie`で読むとエラーになるように、番号を増やす
const VERSION: &str = "1";
/// .NETのパッケージ
const DOTNET: &str = "dotnet";

/// 使うパッケージ
#[derive(Clone, Debug, PartialEq)]
pub struct LockedPackage {
    pub name: String,
    /// `normalize_version`で変換したもの
    pub version: String,
    /// `adelie.toml`に書いてあるバージョン。別のパッケージが使っているだけの場合は`None`
    pub requested: Option<String>,
    /// NuGetが計算した、内容のハッシュ
    pub hash: String,
    pub license: Option<String>,
    /// 使う`.dll`の、パッケージの中のパス
    pub files: Vec<String>,
}

/// パッケージの中の、`.dll`のパスとして使えるか。パッケージの外を指すものは使えない
pub fn is_valid_file(path: &str) -> bool {
    let is_name = |name: &str| {
        !matches!(name, "" | "." | "..")
            && !name.contains(|c: char| c.is_control() || matches!(c, '\\' | ':'))
    };
    path.starts_with("lib/") && path.ends_with(".dll") && path.split('/').all(is_name)
}

fn is_valid_hash(hash: &str) -> bool {
    let is_base64 = |b: u8| b.is_ascii_alphanumeric() || matches!(b, b'+' | b'/' | b'=');
    !hash.is_empty() && hash.bytes().all(is_base64)
}

/// `dir`にある`adelie.lock`。ない場合は`None`。誤りがある場合は、`errors`に報告して、空の一覧を返す
pub fn load(dir: &str, errors: &RefCell<Errors>) -> Result<Option<Vec<LockedPackage>>, String> {
    let path = format!("{dir}{LOCK}");
    let text = match read_text(&path) {
        Ok(text) => text,
        Err(e) if e.kind() == ErrorKind::NotFound => return Ok(None),
        Err(e) => return Err(format!("{path}: {e}")),
    };
    let file = Rc::new(SourceFile { path, text });
    Ok(Some(parse(&file, errors).unwrap_or_default()))
}

fn parse(file: &Rc<SourceFile>, errors: &RefCell<Errors>) -> Result<Vec<LockedPackage>, ()> {
    let mut packages: Vec<LockedPackage> = vec![];
    let report = |word: &Word, message: &str| {
        let at = at(word, errors);
        e0000(at, message);
        at.help(&format!(
            "delete `{LOCK}`, and run `adelie fetch` to create it again"
        ));
        Err(())
    };
    let tables = toml::parse(file, errors)?;
    let Some((lock, tables)) = tables.split_first() else {
        return Ok(packages);
    };
    let version = lock.find_string("version");
    if lock.name.text != "lock" || version.is_none_or(|version| version.text != VERSION) {
        return report(
            version.unwrap_or(&lock.name),
            "this file was written by a different version of `adelie`",
        );
    }
    for table in tables {
        if table.name.text != "package" || !table.is_array {
            return report(&table.name, "expected `[[package]]`");
        }
        match read_package(table) {
            Ok(package) => {
                let is_same =
                    |other: &LockedPackage| other.name.eq_ignore_ascii_case(&package.name);
                if packages.iter().any(is_same) {
                    let message = format!("`{}` is written multiple times", package.name);
                    return report(&table.name, &message);
                }
                packages.push(package);
            }
            Err(key) => return report(&table.name, &format!("missing or invalid `{key}`")),
        }
    }
    Ok(packages)
}

/// 正しくない場合は、そのキーを返す
fn read_package(table: &Table) -> Result<LockedPackage, &'static str> {
    let optional = |key| table.find_string(key).map(|word| word.text.clone());
    let required = |key, is_valid: fn(&str) -> bool| {
        let value = optional(key).filter(|value| is_valid(value));
        value.ok_or(key)
    };
    required("kind", |kind| kind == DOTNET)?;
    let files = match table.find("files") {
        Some(Value::Array(files)) => files.iter().map(|file| file.text.clone()).collect(),
        _ => vec![],
    };
    if !files.iter().all(|file: &String| is_valid_file(file)) {
        return Err("files");
    }
    Ok(LockedPackage {
        name: required("name", is_valid_name)?,
        version: required("version", |version| {
            normalize_version(version).is_some_and(|normalized| normalized == version)
        })?,
        requested: optional("requested"),
        hash: required("hash", is_valid_hash)?,
        license: optional("license"),
        files,
    })
}

pub fn save(dir: &str, packages: &[LockedPackage]) -> Result<(), String> {
    write_if_changed(
        Path::new(&format!("{dir}{LOCK}")),
        to_text(packages).as_bytes(),
    )
}

fn to_text(packages: &[LockedPackage]) -> String {
    let mut text = format!(
        "# This file is written by `adelie fetch`. Do not edit it, and commit it with the program.\n\n[lock]\nversion = {}\n",
        quote(VERSION)
    );
    for package in packages {
        let mut push = |key: &str, value: &str| text += &format!("{key} = {}\n", quote(value));
        push("\n[[package]]\nname", &package.name);
        push("version", &package.version);
        if let Some(requested) = &package.requested {
            push("requested", requested);
        }
        push("kind", DOTNET);
        push("hash", &package.hash);
        if let Some(license) = &package.license {
            push("license", license);
        }
        if !package.files.is_empty() {
            let files = package.files.iter().map(|file| quote(file));
            let files = files.collect::<Vec<_>>().join(", ");
            text += &format!("files = [{files}]\n");
        }
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    /// 報告したエラーの数を`Err`で返す
    fn parse(text: &str) -> Result<Vec<LockedPackage>, usize> {
        let file = Rc::new(SourceFile {
            path: LOCK.to_string(),
            text: text.to_string(),
        });
        let errors = RefCell::new(Errors::new());
        super::parse(&file, &errors).map_err(|()| errors.borrow().err_count())
    }

    fn package(name: &str) -> LockedPackage {
        LockedPackage {
            name: name.to_string(),
            version: "1.0.0-beta".to_string(),
            requested: Some("1.0-Beta".to_string()),
            hash: "aB1+/=".to_string(),
            license: Some("\"MIT\"\n\\".to_string()),
            files: vec!["lib/net8.0/A.dll".to_string(), "lib/B C.dll".to_string()],
        }
    }

    #[test]
    fn saved_packages() {
        let transitive = LockedPackage {
            requested: None,
            license: None,
            files: vec![],
            ..package("B.C")
        };
        let packages = vec![package("A"), transitive];
        assert_eq!(parse(&to_text(&packages)).unwrap(), packages);
        assert_eq!(parse(&to_text(&[])).unwrap(), []);
        assert!(!to_text(&packages).contains('\r'));
    }

    #[test]
    fn invalid() {
        let valid = to_text(&[package("A")]);
        assert!(parse(&valid).is_ok());
        for (from, to) in [
            ("version = \"1\"", "version = \"2\""),
            ("[lock]", "[a]"),
            ("[[package]]", "[package]"),
            ("[[package]]", "[[a]]"),
            ("name = \"A\"", ""),
            ("name = \"A\"", "name = \"../A\""),
            ("1.0.0-beta", "1.0"),
            ("1.0.0-beta", "../1"),
            ("\"dotnet\"", "\"adelie\""),
            ("aB1+/=", ""),
            ("aB1+/=", "あ"),
            ("lib/net8.0/A.dll", "lib/../../A.dll"),
            ("lib/net8.0/A.dll", "/lib/A.dll"),
            ("lib/net8.0/A.dll", "lib//A.dll"),
            ("lib/net8.0/A.dll", "lib/C:/A.dll"),
            ("lib/net8.0/A.dll", "lib/..\\\\A.dll"),
            ("lib/net8.0/A.dll", "tools/A.dll"),
            ("lib/net8.0/A.dll", "lib/A.exe"),
        ] {
            assert!(valid.contains(from), "{from}");
            let text = valid.replace(from, to);
            assert_eq!(parse(&text).err(), Some(1), "{text}");
        }
        // 同じパッケージ
        let twice = to_text(&[package("A"), package("a")]);
        assert_eq!(parse(&twice).err(), Some(1));
    }
}
