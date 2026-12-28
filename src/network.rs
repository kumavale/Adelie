//! 他の人が書いたプログラムのファイルを開くだけで、ネットワークに接続してしまうのを防ぐ
//!
//! Windowsでは、`\\server\share`のようなパスのファイルがあるかを調べるだけで、利用者の認証の情報を相手に送ってしまう。
//! プログラムと一緒に置かれたシンボリックリンクが、そのようなパスを指していることもある

use std::io;
use std::path::Path;

/// ネットワークの先にあるファイルのパスか
pub fn is_network_path(path: &str) -> bool {
    let is_separator = |c| matches!(c, '/' | '\\');
    // e.g. `\\server\share`, `\\?\UNC\server\share`, `\??\UNC\server\share`
    path.strip_prefix(is_separator)
        .is_some_and(|rest| rest.starts_with(|c| is_separator(c) || c == '?'))
}

/// `path`を開くと、リンクをたどってネットワークに接続する場合は、エラーを返す。ファイルを開く前に、必ず呼び出す。
/// 利用者がネットワークのパスを自分で指定した場合や、そこで作業をしている場合は、エラーにしない
#[cfg(windows)]
pub fn check_links(path: &Path) -> io::Result<()> {
    let current_dir = std::env::current_dir().unwrap_or_default();
    windows::check_links(path, &current_dir, |path| {
        match std::fs::symlink_metadata(path) {
            Ok(metadata) if metadata.is_symlink() => std::fs::read_link(path).map(Some),
            // ファイルがない場合などは、開く時にエラーになる
            _ => Ok(None),
        }
    })
}

/// Windows以外では、リンクの先は、既に接続している場所だけになる
#[cfg(not(windows))]
pub fn check_links(_path: &Path) -> io::Result<()> {
    Ok(())
}

#[cfg(windows)]
mod windows {
    use super::is_network_path;
    use std::io;
    use std::path::{Component, Path, PathBuf, Prefix, absolute};

    /// Windowsが、1つのパスの中でたどるリンクの数の上限
    const MAX_LINKS: usize = 63;

    /// `current_dir`までにあるリンクは、既に使っているものなので、調べない。
    /// `read_link`は、リンクの場合だけ、それが指すパスを返す
    pub fn check_links(
        path: &Path,
        current_dir: &Path,
        read_link: impl Fn(&Path) -> io::Result<Option<PathBuf>>,
    ) -> io::Result<()> {
        // Windowsと同じように、`..`は、リンクをたどる前に取り除く
        let mut path = absolute(path)?;
        for _ in 0..=MAX_LINKS {
            let Some((link, target, rest)) = find_link(&path, current_dir, &read_link)? else {
                return Ok(());
            };
            if !is_local(&target) {
                return Err(io::Error::other(format!(
                    "`{}` is a link to `{}`, but links to the network are not followed",
                    link.display(),
                    target.display()
                )));
            }
            let dir = link.parent().unwrap_or(&link);
            path = absolute(dir.join(target).join(rest))?;
        }
        Err(io::Error::other("too many links"))
    }

    /// `path`の中の最初のリンクと、それが指すパスと、リンクより後ろの部分
    fn find_link(
        path: &Path,
        current_dir: &Path,
        read_link: impl Fn(&Path) -> io::Result<Option<PathBuf>>,
    ) -> io::Result<Option<(PathBuf, PathBuf, PathBuf)>> {
        let mut current = PathBuf::new();
        let mut components = path.components();
        while let Some(component) = components.next() {
            current.push(component);
            if matches!(component, Component::Normal(_))
                && !current_dir.starts_with(&current)
                && let Some(target) = read_link(&current)?
            {
                return Ok(Some((current, target, components.as_path().to_path_buf())));
            }
        }
        Ok(None)
    }

    /// リンクが指すパス`target`が、このコンピューターの中にあるか。ドライブに割り当てたネットワークは、利用者が自分で選んだもの
    fn is_local(target: &Path) -> bool {
        match target.components().next() {
            Some(Component::Prefix(prefix)) => match prefix.kind() {
                Prefix::Disk(_) | Prefix::VerbatimDisk(_) => true,
                // ドライブの代わりに、ディレクトリに割り当てたディスク
                Prefix::Verbatim(name) => name.to_string_lossy().starts_with("Volume{"),
                _ => false,
            },
            _ => !is_network_path(&target.to_string_lossy()),
        }
    }

    #[cfg(test)]
    mod tests {
        use super::check_links;
        use std::path::{Path, PathBuf};

        /// `links`は、リンクと、それが指すパス
        fn check(path: &str, links: &[(&str, &str)]) -> Result<(), String> {
            let read_link = |path: &Path| {
                // 他のコンピューターにあるものは、リンクかを調べるだけで接続してしまう
                assert!(!path.starts_with(r"\\evil\share"), "{path:?}");
                let path = path.to_string_lossy();
                let path = path.trim_start_matches(r"\\?\");
                let link = links.iter().find(|(link, _)| path == *link);
                Ok(link.map(|(_, target)| PathBuf::from(target)))
            };
            check_links(Path::new(path), Path::new(r"C:\work\app"), read_link)
                .map_err(|e| e.to_string())
        }

        #[test]
        fn network_links() {
            for target in [
                r"\\evil\share",
                r"//evil/share",
                r"\\?\UNC\evil\share",
                r"\??\UNC\evil\share",
                r"\\.\UNC\evil\share",
                r"\\?\GLOBALROOT\Device\Mup\evil\share",
            ] {
                let expect = format!(
                    r"C:\work\app\src\lib` is a link to `{target}`, but links to the network are not followed"
                );
                let link = (r"C:\work\app\src\lib", target);
                for (path, links) in [
                    (r"C:\work\app\src\lib", &[link][..]),
                    (r"C:/work/app/src/lib/a.ad", &[link]),
                    (r"C:\work\app\src\x\..\lib\a.ad", &[link]),
                    // リンクの先にあるリンク
                    (
                        r"C:\work\app\a\b.ad",
                        &[link, (r"C:\work\app\a", r"src\lib")],
                    ),
                    (
                        r"C:\work\app\a\b\c.ad",
                        &[
                            link,
                            (r"C:\work\app\a\b", r"..\..\x"),
                            (r"C:\work\x", r"\\?\C:\work\app\src"),
                            (r"C:\work\app\src\c.ad", r"\work\app\src\lib\c.ad"),
                        ],
                    ),
                ] {
                    let error = check(path, links).unwrap_err();
                    assert!(error.ends_with(&expect), "{path} {error}");
                }
            }
        }

        #[test]
        fn local_links() {
            for (path, links) in [
                (r"C:\work\app\a.ad", &[][..]),
                (r"C:\work\app\a.ad", &[(r"C:\work\app\a.ad", r"b.ad")]),
                (r"C:\work\app\a\b.ad", &[(r"C:\work\app\a", r"D:\lib")]),
                (
                    r"C:\work\app\a\b.ad",
                    &[(
                        r"C:\work\app\a",
                        r"\\?\Volume{26a21bda-a627-11d7-9931-806e6f6e6963}\lib",
                    )],
                ),
                // 今のディレクトリは、既に使っている
                (
                    r"C:\work\app\a.ad",
                    &[(r"C:\work", r"\\nas\work"), (r"C:\work\app", r"\\nas\app")],
                ),
                // 利用者が自分で指定したパス
                (
                    r"\\nas\work\app\a\b.ad",
                    &[(r"\\nas\work\app\a", r"..\lib")],
                ),
            ] {
                assert_eq!(check(path, links), Ok(()), "{path}");
            }
        }

        #[test]
        fn circular_links() {
            let links = [(r"C:\work\app\a", "b"), (r"C:\work\app\b", r"a\c")];
            assert_eq!(
                check(r"C:\work\app\a", &links),
                Err("too many links".to_string())
            );
        }
    }
}
