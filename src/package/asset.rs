//! パッケージに入っている、プログラムの実行に使うファイル
//!
//! `runtimes`の中には、OSとCPUごとに違うファイルが入っている。
//! - `lib/{使う.NET}/`: どのOSでも使える`.dll`
//! - `runtimes/{OSとCPU}/lib/{使う.NET}/`: `lib`の代わりに使う`.dll`
//! - `runtimes/{OSとCPU}/native/`、`runtimes/{OSとCPU}/nativeassets/{使う.NET}/`: .NET以外のライブラリ

/// どのOSでも使えるファイルのための、`runtimes`の中のディレクトリの名前
const ANY: &str = "any";
/// `runtimes`の中のディレクトリの名前のうち、Adelieのプログラムを実行できるもの。後ろに、`-x64`のようにCPUも書ける
const SYSTEMS: [&str; 6] = ["win", "linux", "linux-musl", "osx", "unix", ANY];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AssetKind {
    /// .NETの`.dll`
    Assembly,
    /// OSが直接読み込むライブラリ
    Native,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Asset<'a> {
    pub kind: AssetKind,
    /// 使えるOSとCPU。`lib`の中のファイルでは`None`になる。e.g. `linux-x64`
    pub rid: Option<&'a str>,
}

impl<'a> Asset<'a> {
    /// パッケージの中のパスから、種類を決める。使えないファイルや、パッケージの外を指すものは`None`
    pub fn find(path: &'a str) -> Option<Self> {
        let is_name = |name: &&str| {
            !matches!(*name, "" | "." | "..")
                && !name.contains(|c: char| c.is_control() || matches!(c, '\\' | ':'))
        };
        let parts = path.split('/').collect::<Vec<_>>();
        if !parts.iter().all(is_name) {
            return None;
        }
        let (kind, rid) = match parts[..] {
            ["lib", .., _] => (AssetKind::Assembly, None),
            ["runtimes", rid, "lib", .., _] => (AssetKind::Assembly, Some(rid)),
            ["runtimes", rid, "native" | "nativeassets", .., _] => (AssetKind::Native, Some(rid)),
            _ => return None,
        };
        let is_usable = match kind {
            AssetKind::Assembly => path.ends_with(".dll"),
            AssetKind::Native => is_native_library(path),
        };
        is_usable.then_some(Asset { kind, rid })
    }
}

/// OSが読み込めるライブラリの名前か。e.g. `a.dll`、`liba.so`、`liba.so.1.2`、`liba.dylib`
///
/// プログラムと同じディレクトリにコピーするので、ソースファイルなど、利用者の他のファイルを上書きする名前は使えない
fn is_native_library(path: &str) -> bool {
    let is_version = |text: &str| {
        text.split('.')
            .all(|part| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit()))
    };
    let path = path.to_ascii_lowercase();
    [".dll", ".so", ".dylib"]
        .iter()
        .any(|extension| path.ends_with(extension))
        || path
            .rsplit_once(".so.")
            .is_some_and(|(_, version)| is_version(version))
}

/// Adelieのプログラムを実行できるOSのためのファイルか。ブラウザやスマートフォンのためのものは使わない
pub fn is_supported_rid(rid: &str) -> bool {
    let is_arch = |arch: &str| !arch.is_empty() && arch.bytes().all(|b| b.is_ascii_alphanumeric());
    SYSTEMS
        .iter()
        .filter_map(|system| rid.strip_prefix(system))
        .any(|rest| rest.is_empty() || rest.strip_prefix('-').is_some_and(is_arch))
}

/// `rid`のOSとCPUで使えるディレクトリの名前。.NETと同じように、最初に見つかったものを使う。
/// e.g. `linux-x64` -> `linux-x64`、`linux`、`unix-x64`、`unix`、`any`
fn candidates(rid: &str) -> Vec<String> {
    let (system, arch) = rid.rsplit_once('-').unwrap_or((rid, ""));
    let parents: &[&str] = match system {
        "win" => &[],
        "linux-musl" => &["linux", "unix"],
        _ => &["unix"],
    };
    let mut names = vec![];
    for system in [system].iter().chain(parents) {
        names.extend([format!("{system}-{arch}"), system.to_string()]);
    }
    names.push(ANY.to_string());
    names
}

/// 1つのパッケージの`files`のうち、`rid`のOSとCPUで使う`kind`のファイル。
/// `runtimes`に合うものがあれば、`lib`の中のファイルは使わない
pub fn select<'a>(files: &'a [String], kind: AssetKind, rid: &str) -> Vec<&'a str> {
    let find = |rid: Option<&str>| {
        let asset = Some(Asset { kind, rid });
        let files = files.iter().map(String::as_str);
        files
            .filter(|file| Asset::find(file) == asset)
            .collect::<Vec<_>>()
    };
    candidates(rid)
        .iter()
        .map(|rid| find(Some(rid)))
        .find(|files| !files.is_empty())
        .unwrap_or_else(|| find(None))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn kinds() {
        for (path, kind, rid) in [
            ("lib/net8.0/A.dll", AssetKind::Assembly, None),
            ("lib/B C.dll", AssetKind::Assembly, None),
            (
                "runtimes/win/lib/net8.0/A.dll",
                AssetKind::Assembly,
                Some("win"),
            ),
            (
                "runtimes/win-x64/native/a.dll",
                AssetKind::Native,
                Some("win-x64"),
            ),
            (
                "runtimes/linux-x64/nativeassets/net8.0/liba.so.1.20",
                AssetKind::Native,
                Some("linux-x64"),
            ),
            ("runtimes/win/native/A.DLL", AssetKind::Native, Some("win")),
            (
                "runtimes/osx/native/b/liba.dylib",
                AssetKind::Native,
                Some("osx"),
            ),
        ] {
            assert_eq!(Asset::find(path), Some(Asset { kind, rid }), "{path}");
        }
        for path in [
            "",
            "lib",
            "a.dll",
            "lib/../../A.dll",
            "/lib/A.dll",
            "lib//A.dll",
            "lib/C:/A.dll",
            "lib/..\\A.dll",
            "lib/A.exe",
            "tools/A.dll",
            "runtimes/win/A.dll",
            "runtimes/win/tools/A.dll",
            "runtimes/../lib/A.dll",
            // 利用者のファイルを上書きできる名前
            "runtimes/any/native/main.ad",
            "runtimes/any/native/main.ad.",
            "runtimes/any/native/adelie.toml",
            "runtimes/any/native/a.so.",
            "runtimes/any/native/a.so.1.",
            "runtimes/any/native/a.so.x",
            "runtimes/any/native/a.dll ",
            "runtimes/any/native/a.exe",
        ] {
            assert_eq!(Asset::find(path), None, "{path}");
        }
    }

    /// .NET SDKの`PortableRuntimeIdentifierGraph.json`と同じ順番
    #[test]
    fn rids() {
        for (rid, expect) in [
            ("win-x64", "win-x64 win any"),
            ("linux-arm64", "linux-arm64 linux unix-arm64 unix any"),
            (
                "linux-musl-x64",
                "linux-musl-x64 linux-musl linux-x64 linux unix-x64 unix any",
            ),
            ("osx-arm64", "osx-arm64 osx unix-arm64 unix any"),
            ("freebsd-x64", "freebsd-x64 freebsd unix-x64 unix any"),
        ] {
            assert_eq!(candidates(rid).join(" "), expect);
        }
        for rid in [
            "win",
            "win-x64",
            "linux-musl-arm64",
            "linux-musl",
            "unix",
            "any",
        ] {
            assert!(is_supported_rid(rid), "{rid}");
        }
        for rid in [
            "",
            "win10-x64",
            "win-",
            "osx.10.12-x64",
            "linux-bionic-x64",
            "browser-wasm",
        ] {
            assert!(!is_supported_rid(rid), "{rid}");
        }
    }

    #[test]
    fn selected_files() {
        let files = [
            "lib/net8.0/A.dll",
            "lib/net8.0/B.dll",
            "runtimes/win/lib/net8.0/A.dll",
            "runtimes/linux-x64/native/liba.so",
            "runtimes/linux-x64/native/libb.so",
            "runtimes/unix/native/liba.so",
            "runtimes/win-x64/native/a.dll",
        ]
        .map(String::from);
        let select = |kind, rid| select(&files, kind, rid).join(" ");
        assert_eq!(
            select(AssetKind::Assembly, "win-x64"),
            "runtimes/win/lib/net8.0/A.dll"
        );
        assert_eq!(
            select(AssetKind::Assembly, "linux-x64"),
            "lib/net8.0/A.dll lib/net8.0/B.dll"
        );
        assert_eq!(
            select(AssetKind::Native, "linux-x64"),
            "runtimes/linux-x64/native/liba.so runtimes/linux-x64/native/libb.so"
        );
        assert_eq!(
            select(AssetKind::Native, "osx-arm64"),
            "runtimes/unix/native/liba.so"
        );
        assert_eq!(select(AssetKind::Native, "win-arm64"), "");
    }
}
