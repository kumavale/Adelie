//! 最新のバージョンの検索
//!
//! `dotnet restore`で`*`を指定すると、作者が取り下げたバージョンも選ばれるので、
//! それらを含まない`dotnet package search`の結果から選ぶ

use crate::error::{Code, Failure};
use crate::package::json::Json;
use crate::package::project::Project;
use crate::package::version::{compare, is_prerelease, normalize_version};
use std::{panic, thread};

/// 同時に実行する`dotnet`コマンドの数
const MAX_PROCESSES: usize = 4;

/// 見つかったパッケージ
#[derive(Clone, Debug, PartialEq)]
pub struct Found {
    /// 作者が付けたとおりの、大文字と小文字の名前
    pub name: String,
    pub version: String,
}

/// `names`のパッケージの、全てのバージョン。見つからないものは空になる
pub fn search(names: &[&str]) -> Result<Vec<Vec<Found>>, Failure> {
    let project = Project::new(&[])?;
    let search = |name: &str| {
        let args = [name, "--exact-match", "--prerelease", "--format", "json"];
        let output = project.run("package search", &args)?;
        let text = String::from_utf8_lossy(&output.stdout);
        let failed = |message: &str| {
            let message = format!("failed to search for the package `{name}`\n{message}");
            Failure::new(Code::NuGetProblem, message)
        };
        let Some(json) = Json::parse(&text).filter(|_| output.status.success()) else {
            // 設定が正しくない場合などは、標準出力には使い方が書かれる
            let error = String::from_utf8_lossy(&output.stderr);
            let messages = [error.trim(), text.trim()];
            let message = messages.iter().find(|message| !message.is_empty());
            return Err(failed(message.unwrap_or(&"no result is returned")));
        };
        read(&json, name).map_err(|message| failed(&message))
    };
    let mut results = vec![];
    for names in names.chunks(MAX_PROCESSES) {
        thread::scope(|scope| {
            let threads = names.iter().map(|name| scope.spawn(|| search(name)));
            for thread in threads.collect::<Vec<_>>() {
                results.push(thread.join().unwrap_or_else(|e| panic::resume_unwind(e))?);
            }
            Ok::<_, Failure>(())
        })?;
    }
    Ok(results)
}

/// 使えない配布元があった場合は、そのエラーを返す。使えるものだけから選ぶと、古いバージョンになるかもしれない
fn read(json: &Json, name: &str) -> Result<Vec<Found>, String> {
    fn items<'a>(json: &'a Json, key: &str) -> &'a [Json] {
        json.get(key).map_or(&[], Json::items)
    }
    fn text<'a>(json: &'a Json, key: &str) -> Option<&'a str> {
        json.get(key)?.as_str()
    }
    let mut found = vec![];
    for source in [json].into_iter().chain(items(json, "searchResult")) {
        let error = items(source, "problems").iter().find(|problem| {
            text(problem, "problemType").is_none_or(|kind| kind.eq_ignore_ascii_case("error"))
        });
        if let Some(error) = error {
            return Err(text(error, "text").unwrap_or_default().to_string());
        }
        for package in items(source, "packages") {
            if let (Some(id), Some(version)) = (text(package, "id"), text(package, "version"))
                && id.eq_ignore_ascii_case(name)
                && normalize_version(version).is_some()
            {
                found.push(Found {
                    name: id.to_string(),
                    version: version.split('+').next().unwrap_or_default().to_string(),
                });
            }
        }
    }
    Ok(found)
}

/// `found`のうち、最も新しいもの。`allows_prerelease`でなければ、`-beta`などが付いたものは選ばない
pub fn latest(found: &[Found], allows_prerelease: bool) -> Option<&Found> {
    let normalized = |found: &Found| normalize_version(&found.version).unwrap_or_default();
    found
        .iter()
        .filter(|found| allows_prerelease || !is_prerelease(&found.version))
        .max_by(|a, b| compare(&normalized(a), &normalized(b)))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(text: &str) -> Result<Vec<Found>, String> {
        read(&Json::parse(text).unwrap(), "a.b")
    }

    #[test]
    fn versions() {
        let found = parse(
            r#"{ "version": 2, "problems": [], "searchResult": [
                { "sourceName": "x", "packages": [{ "id": "A.B", "version": "1.10.0" }, { "id": "A.B.C", "version": "9.0.0" }] },
                { "sourceName": "y", "problems": [{ "text": "slow", "problemType": "Warning" }], "packages": [
                    { "id": "A.B", "version": "1.9.0" }, { "id": "A.B", "version": "2.0.0-RC.1+abc" }, { "id": "A.B", "version": "../3" }
                ] }
            ] }"#,
        )
        .unwrap();
        let versions = found.iter().map(|found| found.version.as_str());
        assert_eq!(
            versions.collect::<Vec<_>>(),
            ["1.10.0", "1.9.0", "2.0.0-RC.1"]
        );
        assert_eq!(latest(&found, false), Some(&found[0]));
        assert_eq!(latest(&found, true), Some(&found[2]));
        assert_eq!(latest(&found[2..], false), None);
        assert_eq!(parse("{}"), Ok(vec![]));
    }

    #[test]
    fn errors() {
        for text in [
            r#"{ "problems": [{ "text": "closed", "problemType": "Error" }] }"#,
            r#"{ "searchResult": [
                { "packages": [{ "id": "A.B", "version": "1.0.0" }] },
                { "problems": [{ "text": "closed", "problemType": "Error" }], "packages": [] }
            ] }"#,
        ] {
            assert_eq!(parse(text), Err("closed".to_string()));
        }
    }
}
