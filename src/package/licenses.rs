//! `adelie build`が、実行ファイルの隣に出力する、パッケージのライセンスの一覧
//!
//! 多くのライセンスは、配布する時に、著作権とライセンスの文章を付けることを求めている。
//! 利用者が気付かずに違反しないように、パッケージを使うプログラムには、いつも出力する

use crate::error::Failure;
use crate::package::installed::Package;
use crate::package::nuspec::{License, Nuspec};
use std::fs;
use std::path::Path;

const HEADER: &str = "\
This program uses the following packages. When you distribute the program, include this file, and
follow their licenses. If the text of a license is not included here, see the page of the license.
";

/// ライセンスの文章が入っているファイルの、拡張子を除いた名前
const FILES: [&str; 7] = [
    "license",
    "licence",
    "copying",
    "notice",
    "third-party-notices",
    "thirdpartynotices",
    "third_party_notices",
];

/// `packages`のライセンスの一覧
pub fn to_text(packages: &[Package]) -> Result<String, Failure> {
    let mut text = HEADER.to_string();
    for package in packages {
        let (name, version) = (&package.locked.name, &package.locked.version);
        let path = package.dir.join(name.to_ascii_lowercase() + ".nuspec");
        let nuspec = Nuspec::load(&path).map_err(|e| Failure::file(path.display(), &e))?;
        text += &format!("\n{}\n{name} {version}\n", "-".repeat(80));
        let license = match &nuspec.license {
            Some(License::Expression(license)) => format!("{license} ({})", license_url(license)),
            Some(License::File(name)) => format!("see {name} below"),
            Some(License::Url(url)) => url.clone(),
            None => "not specified".to_string(),
        };
        for (title, value) in [
            ("License", Some(license)),
            ("Authors", nuspec.authors),
            ("Copyright", nuspec.copyright),
            ("Project", nuspec.project_url),
        ] {
            if let Some(value) = value {
                text += &format!("{title}: {value}\n");
            }
        }
        for name in license_files(&package.dir, nuspec.license.as_ref()) {
            // 説明に書いてあるファイルが、入っていないこともある
            if let Ok(content) = fs::read(package.dir.join(&name)) {
                let content = String::from_utf8_lossy(&content).replace("\r\n", "\n");
                let content = content.trim_start_matches('\u{feff}').trim();
                text += &format!("\n{name}:\n\n{content}\n");
            }
        }
    }
    Ok(text)
}

/// SPDXの書き方のライセンスの、文章があるページ
fn license_url(license: &str) -> String {
    let encode = |b: u8| match b {
        b if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'.' | b'(' | b')') => {
            char::from(b).to_string()
        }
        b => format!("%{b:02X}"),
    };
    let license = license.bytes().map(encode).collect::<String>();
    format!("https://licenses.nuget.org/{license}")
}

/// `dir`のパッケージの、ライセンスの文章が入っているファイル
fn license_files(dir: &Path, license: Option<&License>) -> Vec<String> {
    let mut files = vec![];
    if let Some(License::File(path)) = license {
        let path = path.replace('\\', "/");
        // パッケージの外にある、利用者のファイルを、出力しないようにする
        let is_inside = |name: &str| !matches!(name, "" | "." | "..") && !name.contains(':');
        if path.split('/').all(is_inside) {
            files.push(path);
        }
    }
    let entries = fs::read_dir(dir).into_iter().flatten();
    let mut others = entries
        .filter_map(|entry| {
            let entry = entry
                .ok()
                .filter(|e| e.file_type().is_ok_and(|t| t.is_file()))?;
            let name = entry.file_name().into_string().ok()?;
            let lower = name.to_ascii_lowercase();
            let (stem, extension) = lower.rsplit_once('.').unwrap_or((&lower, "txt"));
            (FILES.contains(&stem) && matches!(extension, "txt" | "md")).then_some(name)
        })
        .filter(|name| !files.contains(name))
        .collect::<Vec<_>>();
    others.sort();
    files.extend(others);
    files
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn urls() {
        assert_eq!(
            license_url("MIT OR GPL-2.0+"),
            "https://licenses.nuget.org/MIT%20OR%20GPL-2.0%2B"
        );
    }

    /// パッケージの外のファイルは、書いてあっても読まない
    #[test]
    fn files() {
        let files = |path: &str| {
            let license = License::File(path.to_string());
            license_files(Path::new("no-such-directory"), Some(&license))
        };
        assert_eq!(files("docs\\LICENSE.txt"), ["docs/LICENSE.txt"]);
        for outside in [
            "../a",
            "a/../../b",
            "/etc/passwd",
            "\\\\server\\a",
            "C:\\a",
            "C:a",
        ] {
            assert!(files(outside).is_empty(), "{outside}");
        }
    }
}
