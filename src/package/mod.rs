//! `adelie.toml`に書いた、NuGetのパッケージ
//!
//! - `adelie fetch`(`fetch.rs`)が、`dotnet restore`でパッケージを取得して、`adelie.lock`に、使うものを記録する
//! - `adelie add`と`adelie update`(`edit.rs`)が、最新のバージョンを調べて(`search.rs`)、`adelie.toml`を書き換える。
//!   ネットワークを使うのは、これらの3つのコマンドだけになる
//! - プログラムをコンパイルする時(`installed.rs`)は、`adelie.lock`と、取得済みのパッケージだけを使う
//!
//! `adelie.toml`は、最初のファイルと同じディレクトリにあるものだけを使う。
//! 親のディレクトリも探すと、他の人が置いたファイルで、別の`.dll`を使わせることができてしまう
//!
//! `adelie new`(`create.rs`)が、最初の`adelie.toml`を作る
//!
//! `path`で場所を指定した、Adelieのライブラリは、`workspace.rs`が探す

pub mod asset;
pub mod create;
pub mod edit;
pub mod fetch;
pub mod installed;
mod json;
pub mod licenses;
pub mod lock;
pub mod manifest;
mod nuspec;
mod project;
mod search;
mod toml;
mod version;
pub mod workspace;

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
}
