//! `adelie.toml`に書いた、NuGetのパッケージ
//!
//! - `adelie fetch`(`fetch.rs`)が、`dotnet restore`でパッケージを取得して、`adelie.lock`に、使うものを記録する。
//!   ネットワークを使うのは、この時だけになる
//! - プログラムをコンパイルする時(`installed.rs`)は、`adelie.lock`と、取得済みのパッケージだけを使う
//!
//! `adelie.toml`は、最初のファイルと同じディレクトリにあるものだけを使う。
//! 親のディレクトリも探すと、他の人が置いたファイルで、別の`.dll`を使わせることができてしまう

pub mod asset;
pub mod fetch;
pub mod installed;
mod json;
pub mod licenses;
mod lock;
pub mod manifest;
mod nuspec;
mod toml;

use crate::package::json::Json;
use std::fs;
use std::path::{Path, PathBuf};

/// パッケージの名前として使えるか。パスとXMLにそのまま書ける
fn is_valid_name(name: &str) -> bool {
    let is_word = |part: &str| {
        !part.is_empty() && part.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
    };
    name.len() <= 100 && name.split(['.', '-']).all(is_word)
}

/// NuGetのバージョンを、パッケージのディレクトリの名前と同じ形にする。`1.*`や`[1.0,2.0)`のような範囲は、使えない。
/// e.g. `1.0` -> `1.0.0`、`1.2.3.0-Beta+abc` -> `1.2.3-beta`
fn normalize_version(version: &str) -> Option<String> {
    let is_word = |part: &str| {
        !part.is_empty() && part.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'-')
    };
    let are_words = |text: &str| text.split('.').all(is_word);
    let (version, build) = version.split_once('+').unwrap_or((version, "0"));
    let (numbers, label) = match version.split_once('-') {
        Some((numbers, label)) => (numbers, Some(label)),
        None => (version, None),
    };
    if !are_words(build) || !label.is_none_or(are_words) {
        return None;
    }
    let mut numbers = numbers
        .split('.')
        .map(|part| {
            let is_number = part.bytes().all(|b| b.is_ascii_digit());
            part.parse::<i32>().ok().filter(|_| is_number)
        })
        .collect::<Option<Vec<_>>>()?;
    if numbers.len() > 4 {
        return None;
    }
    if numbers.len() == 4 && numbers[3] == 0 {
        numbers.pop();
    }
    numbers.resize(numbers.len().max(3), 0);
    let numbers = numbers.iter().map(i32::to_string).collect::<Vec<_>>();
    let label = label.map_or(String::new(), |label| format!("-{label}"));
    Some((numbers.join(".") + &label).to_ascii_lowercase())
}

/// パッケージがインストールされているディレクトリ。`version`は、`normalize_version`で変換したもの
fn package_dir(packages: &Path, name: &str, version: &str) -> PathBuf {
    packages.join(name.to_ascii_lowercase()).join(version)
}

/// インストールされているパッケージの、内容のハッシュ。NuGetが、インストールを終えた時に書き込む
fn installed_hash(dir: &Path) -> Option<String> {
    let metadata = fs::read_to_string(dir.join(".nupkg.metadata")).ok()?;
    let hash = Json::parse(&metadata)?
        .get("contentHash")?
        .as_str()?
        .to_string();
    Some(hash)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names() {
        for name in ["A", "Newtonsoft.Json", "a-b_c.1", &"a".repeat(100)] {
            assert!(is_valid_name(name), "{name}");
        }
        for name in [
            "",
            ".",
            "..",
            "a.",
            "-a",
            "a..b",
            "a/b",
            "a\\b",
            "a b",
            "あ",
            "a\"",
            &"a".repeat(101),
        ] {
            assert!(!is_valid_name(name), "{name}");
        }
    }

    #[test]
    fn versions() {
        for (version, expect) in [
            ("1", "1.0.0"),
            ("1.0", "1.0.0"),
            ("13.0.3", "13.0.3"),
            ("1.02.3.0", "1.2.3"),
            ("1.2.3.4", "1.2.3.4"),
            ("1.0.0-Beta.1-x+Abc.1", "1.0.0-beta.1-x"),
        ] {
            assert_eq!(normalize_version(version).as_deref(), Some(expect));
        }
        for version in [
            "",
            "1.",
            "1.*",
            "*",
            "[1.0]",
            "(1.0,2.0)",
            "1.0-",
            "1.0-*",
            "1.0+",
            "1.0-a..b",
            "+1",
            "-1",
            "1.2.3.4.5",
            "99999999999",
            "1.0.0/..",
            "v1.0",
        ] {
            assert_eq!(normalize_version(version), None, "{version}");
        }
    }
}
