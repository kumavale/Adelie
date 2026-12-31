//! `adelie add`と`adelie update`。`adelie.toml`の`[dependencies]`を書き換える。
//! 利用者が書いたコメントや空白は、そのまま残す

use crate::error::{Code, Errors, Failure};
use crate::package::is_valid_name;
use crate::package::lock::LockedPackage;
use crate::package::manifest::{MANIFEST, Manifest};
use crate::package::search::{Found, latest, search};
use crate::package::toml::{self, Table, Value, quote};
use crate::package::version::{compare, is_prerelease, normalize_version};
use crate::source::SourceFile;
use std::cell::RefCell;
use std::rc::Rc;

const DEPENDENCIES: &str = "dependencies";

/// `[dependencies]`の1行の変更。バージョンが同じ場合もある
#[derive(Debug, PartialEq)]
pub struct Change {
    pub name: String,
    /// 書いてあったバージョン。新しく加える場合は`None`
    pub old: Option<String>,
    pub new: String,
}

impl Change {
    pub fn is_same(&self) -> bool {
        self.old.as_ref() == Some(&self.new)
    }
}

/// `args`のパッケージを加える変更。`Newtonsoft.Json@13.0.3`のようにバージョンを書いていないものは、最新のものを調べる
pub fn add(manifest: &Manifest, args: &[String]) -> Result<Vec<Change>, Failure> {
    let mut specs: Vec<(&str, Option<&str>)> = vec![];
    for arg in args {
        let (name, version) = match arg.split_once('@') {
            Some((name, version)) => (name, Some(version)),
            None => (arg.as_str(), None),
        };
        check_name(name, &specs, manifest)?;
        if let Some(version) = version.filter(|version| normalize_version(version).is_none()) {
            return Err(Failure::new(
                Code::InvalidCommand,
                format!(
                    "invalid version `{version}`: write the exact version, such as `{name}@1.2.3`"
                ),
            ));
        }
        specs.push((name, version));
    }
    let names = specs.iter().filter(|(_, version)| version.is_none());
    let names = names.map(|(name, _)| *name).collect::<Vec<_>>();
    let mut results = search(&names)?.into_iter();
    let change = |(name, version): &(&str, Option<&str>)| {
        let old = manifest.version(name);
        let found = match version {
            Some(version) => Found {
                name: name.to_string(),
                version: version.to_string(),
            },
            None => choose(name, &results.next().unwrap_or_default(), old)?,
        };
        Ok(Change {
            name: found.name,
            old: old.map(str::to_string),
            new: found.version,
        })
    };
    specs.iter().map(change).collect()
}

/// `args`のパッケージを、最新のものにする変更。`args`が空の場合は、`adelie.toml`に書いてある全てのものになる
pub fn update(manifest: &Manifest, args: &[String]) -> Result<Vec<Change>, Failure> {
    let mut specs = vec![];
    for name in args {
        if let Some((name, _)) = name.split_once('@') {
            return Err(Failure::new(
                Code::InvalidCommand,
                format!(
                    "`update` always uses the latest version: to choose the version of `{name}`, use `adelie add`"
                ),
            ));
        }
        check_name(name, &specs, manifest)?;
        if manifest.version(name).is_none() {
            return Err(Failure::new(
                Code::InvalidCommand,
                format!("`{name}` is not written in `[{DEPENDENCIES}]` of `{MANIFEST}`"),
            ));
        }
        specs.push((name.as_str(), None));
    }
    if args.is_empty() {
        let dependencies = manifest.dependencies.iter();
        specs = dependencies
            .map(|dependency| (dependency.name.text.as_str(), None))
            .collect();
    }
    let names = specs.iter().map(|(name, _)| *name).collect::<Vec<_>>();
    let mut changes = vec![];
    for (name, found) in names.iter().zip(search(&names)?) {
        let old = manifest.version(name).unwrap_or_default();
        let Found { name, version } = choose(name, &found, Some(old))?;
        changes.push(Change {
            name,
            old: Some(old.to_string()),
            new: version,
        });
    }
    Ok(changes)
}

fn check_name(
    name: &str,
    others: &[(&str, Option<&str>)],
    manifest: &Manifest,
) -> Result<(), Failure> {
    if !is_valid_name(name) {
        return Err(Failure::new(
            Code::InvalidCommand,
            format!("invalid package name `{name}`"),
        ));
    }
    let mut libraries = manifest.libraries.iter();
    if libraries.any(|library| library.name.text.eq_ignore_ascii_case(name)) {
        return Err(Failure::new(
            Code::InvalidCommand,
            format!("`{name}` is the name of a library with `path` in `{MANIFEST}`, not a package"),
        ));
    }
    let mut others = others.iter();
    if others.any(|(other, _)| other.eq_ignore_ascii_case(name)) {
        return Err(Failure::new(
            Code::InvalidCommand,
            format!("`{name}` is specified multiple times"),
        ));
    }
    Ok(())
}

/// `found`から、`current`の代わりに使うものを選ぶ。
/// `-beta`などが付いたバージョンは、既に使っている場合だけ選ぶ。古いものには変えない
fn choose(name: &str, found: &[Found], current: Option<&str>) -> Result<Found, Failure> {
    let normalized = |version: &str| normalize_version(version).unwrap_or_default();
    let uses_prerelease = current.is_some_and(|current| is_prerelease(&normalized(current)));
    match (latest(found, uses_prerelease), current) {
        (Some(latest), None) => Ok(latest.clone()),
        (Some(latest), Some(current))
            if compare(&normalized(&latest.version), &normalized(current)).is_gt() =>
        {
            Ok(latest.clone())
        }
        // 作者が全てのバージョンを取り下げていても、使っているものは取得できる
        (latest, Some(current)) => Ok(Found {
            name: latest.map_or(name, |latest| &latest.name).to_string(),
            version: current.to_string(),
        }),
        (None, None) => Err(match latest(found, true) {
            Some(Found { version, .. }) => Failure::new(
                Code::PackageNotFound,
                format!(
                    "only the prereleases of `{name}` are available: specify the version, such as `adelie add {name}@{version}`"
                ),
            ),
            None => Failure::new(
                Code::PackageNotFound,
                format!("the package `{name}` is not found"),
            ),
        }),
    }
}

/// 名前の大文字と小文字を、取得したパッケージに合わせる
pub fn use_actual_names(changes: &mut [Change], packages: &[LockedPackage]) {
    for change in changes {
        let mut packages = packages.iter();
        if let Some(package) = packages.find(|p| p.name.eq_ignore_ascii_case(&change.name)) {
            change.name = package.name.clone();
        }
    }
}

/// `changes`を加えた`adelie.toml`。誤りがある場合は、`errors`に報告する
pub fn apply(
    manifest: &Manifest,
    changes: &[Change],
    errors: &RefCell<Errors>,
) -> Option<Manifest> {
    let mut file = Rc::clone(&manifest.file);
    let changes = changes.iter().filter(|change| !change.is_same());
    for Change { name, new, .. } in changes {
        let tables = toml::parse(&file, errors).ok()?;
        file = Rc::new(SourceFile {
            path: file.path.clone(),
            text: set_version(&file.text, &tables, name, new),
        });
    }
    Manifest::parse(manifest.dir.clone(), &file, errors).ok()
}

/// `text`の`[dependencies]`に、パッケージ`name`のバージョンを書く。既に書いてある場合は、バージョンだけを変える
fn set_version(text: &str, tables: &[Table], name: &str, version: &str) -> String {
    let newline = if text.contains("\r\n") { "\r\n" } else { "\n" };
    let line = format!("{} = {}", quote(name), quote(version));
    let Some(table) = tables.iter().find(|table| table.name.text == DEPENDENCIES) else {
        let text = text.trim_end();
        let blank = if text.is_empty() {
            String::new()
        } else {
            newline.repeat(2)
        };
        return format!("{text}{blank}[{DEPENDENCIES}]{newline}{line}{newline}");
    };
    let mut pairs = table.pairs.iter();
    if let Some((_, Value::String(old))) =
        pairs.find(|(key, _)| key.text.eq_ignore_ascii_case(name))
    {
        let bytes = old.token.bytes.clone();
        return format!(
            "{}{}{}",
            &text[..bytes.start],
            quote(version),
            &text[bytes.end..]
        );
    }
    // 最後のパッケージの次の行に加える
    let last = match table.pairs.last() {
        Some((_, Value::String(version))) => &version.token,
        Some((_, Value::Table(library))) => &library.token,
        _ => &table.name.token,
    };
    let last = last.bytes.end;
    match text[last..].find('\n') {
        Some(end) => {
            let (before, after) = text.split_at(last + end + 1);
            format!("{before}{line}{newline}{after}")
        }
        None => format!("{text}{newline}{line}{newline}"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn found(versions: &[&str]) -> Vec<Found> {
        let found = |version: &&str| Found {
            name: "A.B".to_string(),
            version: version.to_string(),
        };
        versions.iter().map(found).collect()
    }

    #[test]
    fn chosen_versions() {
        for (versions, current, expect) in [
            (&["1.0.0", "1.2.0", "2.0.0-beta"][..], None, "1.2.0"),
            (&["1.0.0", "1.2.0"], Some("1.0"), "1.2.0"),
            // 新しいものがない場合は、書き方も変えない
            (&["1.0.0"], Some("1.0"), "1.0"),
            (&["1.0.0"], Some("1.5.0"), "1.5.0"),
            (&["1.0.0", "2.0.0-beta.2"], Some("1.0.0"), "1.0.0"),
            (
                &["1.0.0", "2.0.0-beta.2"],
                Some("2.0.0-beta.1"),
                "2.0.0-beta.2",
            ),
            (&["2.0.0-beta.2", "2.0.0"], Some("2.0.0-beta.1"), "2.0.0"),
            (&["1.0.0"], Some("2.0.0-beta"), "2.0.0-beta"),
        ] {
            let chosen = choose("a.b", &found(versions), current).unwrap();
            assert_eq!(chosen, found(&[expect])[0], "{versions:?} {current:?}");
        }
        // 作者が全てのバージョンを取り下げた場合
        for (versions, current) in [(&[][..], "1.0"), (&["2.0.0-beta"], "1.0")] {
            let chosen = choose("a.b", &found(versions), Some(current)).unwrap();
            assert_eq!((&*chosen.name, &*chosen.version), ("a.b", current));
        }
        for (versions, expect) in [
            (&[][..], "is not found"),
            (&["1.0.0-a", "1.0.0-b"], "`adelie add a.b@1.0.0-b`"),
        ] {
            let error = choose("a.b", &found(versions), None).unwrap_err();
            assert!(error.message.contains(expect), "{error:?}");
        }
    }

    #[test]
    fn edited_text() {
        for (text, expect) in [
            ("", "[dependencies]\n\"A.B\" = \"2.0\"\n"),
            (
                "[package]\nmain = \"a.ad\"\n\n",
                "[package]\nmain = \"a.ad\"\n\n[dependencies]\n\"A.B\" = \"2.0\"\n",
            ),
            ("[dependencies]", "[dependencies]\n\"A.B\" = \"2.0\"\n"),
            (
                "# x\r\n[dependencies] # y\r\n\r\n[package]\r\n",
                "# x\r\n[dependencies] # y\r\n\"A.B\" = \"2.0\"\r\n\r\n[package]\r\n",
            ),
            (
                "[dependencies]\nC = \"1.0\" # c\n# d\n\n[package]\n",
                "[dependencies]\nC = \"1.0\" # c\n\"A.B\" = \"2.0\"\n# d\n\n[package]\n",
            ),
            (
                "[dependencies]\nC = \"1.0\"",
                "[dependencies]\nC = \"1.0\"\n\"A.B\" = \"2.0\"\n",
            ),
            (
                "[dependencies]\nC = { path = \"../c\" } # c\n[package]\n",
                "[dependencies]\nC = { path = \"../c\" } # c\n\"A.B\" = \"2.0\"\n[package]\n",
            ),
            // 名前と、バージョンの前後は変えない
            (
                "[dependencies]\n  'a.b'  =  '1.0'  # あ\nC = '1.0'\n",
                "[dependencies]\n  'a.b'  =  \"2.0\"  # あ\nC = '1.0'\n",
            ),
        ] {
            let file = |text: &str| {
                Rc::new(SourceFile {
                    path: MANIFEST.to_string(),
                    text: text.to_string(),
                })
            };
            let errors = RefCell::new(Errors::new());
            let manifest = Manifest::parse(String::new(), &file(text), &errors).unwrap();
            let change = Change {
                name: "A.B".to_string(),
                old: None,
                new: "2.0".to_string(),
            };
            let edited = apply(&manifest, &[change], &errors).unwrap();
            assert_eq!(edited.file.text, expect);
            assert_eq!(edited.version("a.b"), Some("2.0"));
        }
    }
}
