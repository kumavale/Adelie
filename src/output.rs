//! 出力するディレクトリ
//!
//! `adelie.toml`がある場合は、その隣の`.target`に出力する。
//! - `adelie build`は`.target/release`。配布するためのものになる
//! - `adelie run`は`.target/debug`。今は、`release`と同じものを作る
//! - `adelie doc`は`.target/doc`
//!
//! `adelie.toml`がない場合は、`adelie build`はソースの隣に、`adelie doc`は`doc`に出力する。
//! `adelie run`は、ソースの隣を散らかさないように、利用者ごとの決まった場所を、プログラムごとに分けて使う。
//! 毎回新しい場所に作ると、途中で止めた場合などに、消せずに残ってしまう。
//! `adelie lsp`も、標準ライブラリのファイルをエディタで開けるように、同じように決まった場所に書き込む
//!
//! `.target`は、他の人が書いたプログラムに、最初から入っていることもある。
//! - リンクの場合は、コンパイルしただけで、関係のない場所に書き込んでしまうので、エラーにする
//! - 中にあるものは信用せず、コンパイルを速くするためにも使わない
//!
//! `.`で始まる名前は`mod`に書けないので、モジュールのディレクトリとは重ならない

use crate::cli::{Command, DocOptions, Options};
use crate::dotnet::{MAY_BE_RUNNING, io_error, write_if_changed};
use crate::error::{Code, Failure};
use crate::network::check_links;
use crate::package::layout::Layout;
use crate::standard;
use std::env;
use std::fs::{self, DirBuilder, OpenOptions};
use std::io::{ErrorKind, Write};
use std::path::{Path, PathBuf};

/// `adelie.toml`の隣に作るディレクトリ
pub const TARGET: &str = ".target";
/// `adelie.toml`がない場合に、`adelie doc`が使うディレクトリ
const DOC: &str = "doc";
/// 利用者ごとのディレクトリの中の、`adelie run`と`adelie lsp`が使うディレクトリ
const CACHES: [&str; 2] = [RUN, LIBRARY];
const RUN: &str = "run";
/// この中のパスは、`standard::is_source`で区別できる
const LIBRARY: &str = "library";
/// プログラムごとのディレクトリの名前に使う、ファイルの名前の長さの上限。長すぎる名前のディレクトリは作れない
const MAX_NAME: usize = 40;

type Result<T> = std::result::Result<T, Failure>;

/// コンパイルしたものを出力する場所
#[derive(Debug)]
pub struct Output {
    /// `.il`のパス。他のファイルは、同じディレクトリに出力する。`.il`を出力しない場合も、他のファイルの名前を決めるために使う
    pub il_path: PathBuf,
    place: Place,
}

#[derive(Debug)]
enum Place {
    /// `--output`で指定した場所か、ソースの隣
    Chosen,
    /// `.target`の中。`adelie.toml`があるディレクトリと、`.target`の中のディレクトリの名前
    Target(String, &'static str),
    /// `adelie.toml`がないプログラムを、`adelie run`で実行する場合の場所
    Cache(PathBuf),
}

impl Output {
    pub fn find(options: &Options, layout: &Layout) -> Result<Self> {
        let chosen = |il_path| Output {
            il_path,
            place: Place::Chosen,
        };
        if let Some(il_path) = &options.output {
            return Ok(chosen(il_path.clone()));
        }
        let beside = Path::new(&layout.main).with_extension("il");
        let name = beside.file_name().unwrap_or_default();
        let is_run = options.command == Command::Run;
        Ok(match &layout.project {
            Some(project) => {
                let dir = if is_run { "debug" } else { "release" };
                Output {
                    // OSによって表示が変わらないように、区切りには常に`/`を使う
                    il_path: format!("{project}{TARGET}/{dir}/{}", name.display()).into(),
                    place: Place::Target(project.clone(), dir),
                }
            }
            None if is_run => {
                let dir = cache_dir(&layout.main)?;
                Output {
                    il_path: dir.join(name),
                    place: Place::Cache(dir),
                }
            }
            None => chosen(beside),
        })
    }

    /// ディレクトリを作る。`--output`で指定したものは、`dotnet::prepare`で作る
    pub fn create_dir(&self) -> Result<()> {
        match &self.place {
            Place::Chosen => Ok(()),
            Place::Target(project, dir) => create_target(project, dir),
            Place::Cache(dir) => create_private(dir),
        }
    }
}

/// `cache_root`の中のディレクトリを作る。
/// 他の利用者は、中を見ることも変更することもできないようにする。Windowsでは、親のディレクトリと同じになる
fn create_private(dir: &Path) -> Result<()> {
    let mut builder = DirBuilder::new();
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
    let result = builder.recursive(true).create(dir);
    result.map_err(|e| io_error(dir, e))
}

/// コンパイラに埋め込まれている標準ライブラリの、`std/vec.ad`のような名前のファイルを、エディタで開けるように書き込む。
/// 書き込むものと場所は、開いているプログラムによって変わらない。書き込んだファイルのパスを返す
pub fn extract_std(name: &'static str) -> Result<PathBuf> {
    let (_, text) = (standard::FILES.iter().find(|(file, _)| *file == name))
        .expect("the name of an embedded file");
    let path = cache_root()?.join(LIBRARY).join(name);
    create_private(path.parent().unwrap_or(&path))?;
    write_if_changed(&path, text.as_bytes())?;
    Ok(path)
}

/// `adelie doc`のページを書き込む場所
#[derive(Debug)]
pub struct DocOutput {
    pub dir: PathBuf,
    place: DocPlace,
}

#[derive(Debug)]
enum DocPlace {
    /// `--output`で指定した場所
    Chosen,
    /// `.target`の中。`adelie.toml`があるディレクトリ
    Target(String),
    /// `adelie.toml`がない場合の、現在のディレクトリの`doc`
    Current,
}

impl DocOutput {
    pub fn find(options: &DocOptions, layout: &Layout) -> Self {
        let (dir, place) = match (&options.output, &layout.project) {
            (Some(dir), _) => (dir.clone(), DocPlace::Chosen),
            (None, Some(project)) => (
                format!("{project}{TARGET}/{DOC}").into(),
                DocPlace::Target(project.clone()),
            ),
            (None, None) => (DOC.into(), DocPlace::Current),
        };
        DocOutput { dir, place }
    }

    /// ページ`name`を書き込むと、リンクの先に書き込むことになる場合は、エラーにする
    pub fn check_page(&self, name: &str) -> Result<()> {
        match &self.place {
            DocPlace::Chosen => Ok(()),
            DocPlace::Target(project) => refuse_links(project, &format!("{TARGET}/{DOC}/{name}")),
            DocPlace::Current => refuse_links("", &format!("{DOC}/{name}")),
        }
    }

    /// ディレクトリを作る。`.target`以外は、ページを書き込む時に作る
    pub fn create_dir(&self) -> Result<()> {
        match &self.place {
            DocPlace::Target(project) => create_target(project, DOC),
            _ => Ok(()),
        }
    }
}

/// `project`の中に`.target`と、その中のディレクトリ`name`を作る
fn create_target(project: &str, name: &str) -> Result<()> {
    refuse_links(project, &format!("{TARGET}/{name}"))?;
    let dir = format!("{project}{TARGET}/{name}");
    fs::create_dir_all(&dir).map_err(|e| Failure::file(&dir, &e))?;
    // 利用者が変えたものは、そのままにする
    let path = format!("{project}{TARGET}/.gitignore");
    let file = OpenOptions::new().write(true).create_new(true).open(&path);
    match file.and_then(|mut file| file.write_all(b"*\n")) {
        Err(e) if e.kind() != ErrorKind::AlreadyExists => Err(Failure::file(&path, &e)),
        _ => Ok(()),
    }
}

/// `base`から見た`path`と、その途中のディレクトリが、リンクの場合はエラーにする。
/// 他の人が書いたプログラムに入っているリンクは、`base`の外の、関係のない場所を指していることがある
fn refuse_links(base: &str, path: &str) -> Result<()> {
    let ends = path.match_indices('/').map(|(i, _)| i).chain([path.len()]);
    for end in ends {
        let path = format!("{base}{}", &path[..end]);
        if fs::symlink_metadata(&path).is_ok_and(|metadata| metadata.is_symlink()) {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "`{path}` is a link, which can point outside the directory of the program: delete it, or specify another place with `--output`"
                ),
            ));
        }
    }
    Ok(())
}

/// `adelie.toml`がないプログラムの、`adelie run`が使うディレクトリ。プログラムごとに違う場所になる
fn cache_dir(main: &str) -> Result<PathBuf> {
    let path = Path::new(main);
    let dir = match path.parent() {
        Some(dir) if !dir.as_os_str().is_empty() => dir,
        _ => Path::new("."),
    };
    check_links(dir).map_err(|e| io_error(dir, e))?;
    // ファイルがなくなっていても、`adelie clean`で消せるように、ディレクトリだけを調べる
    let dir = fs::canonicalize(dir)
        .or_else(|_| std::path::absolute(dir))
        .map_err(|e| io_error(dir, e))?;
    let mut path = dir
        .join(path.file_name().unwrap_or_default())
        .into_os_string();
    // Windowsでは、大文字と小文字が違っていても、同じファイルになる
    if cfg!(windows) {
        path = path.to_string_lossy().to_lowercase().into();
    }
    let name = Path::new(main).file_stem().unwrap_or_default();
    let name = name
        .to_string_lossy()
        .chars()
        .take(MAX_NAME)
        .collect::<String>();
    let hash = hash(path.as_encoded_bytes());
    Ok(cache_root()?.join(RUN).join(format!("{name}-{hash:016x}")))
}

/// 利用者ごとのディレクトリ。他の利用者が、先に同じ名前のものを作れる場所は使わない
fn cache_root() -> Result<PathBuf> {
    let dir = if cfg!(windows) {
        // 利用者ごとに違う場所になる
        Some(env::temp_dir())
    } else {
        let dir = env::var_os("XDG_CACHE_HOME").map(PathBuf::from);
        dir.filter(|dir| dir.is_absolute())
            .or_else(|| env::home_dir().map(|home| home.join(".cache")))
    };
    let dir = dir.filter(|dir| dir.is_absolute()).ok_or_else(|| {
        Failure::new(
            Code::MissingTool,
            "could not find the home directory: specify the place of the output with `--output`",
        )
    })?;
    Ok(dir.join("adelie"))
}

/// FNV-1a。標準ライブラリの`DefaultHasher`は、Rustのバージョンによって結果が変わることがある。
/// 同じ値になっても、コンパイルし直すだけなので、暗号に使えるものである必要はない
fn hash(bytes: &[u8]) -> u64 {
    bytes.iter().fold(0xcbf2_9ce4_8422_2325, |hash, byte| {
        (hash ^ u64::from(*byte)).wrapping_mul(0x0100_0000_01b3)
    })
}

/// `adelie.toml`があるディレクトリ`project`の、`.target`を削除する。削除したもののパスを返す
pub fn clean_target(project: &str) -> Result<Option<PathBuf>> {
    remove(format!("{project}{TARGET}").into())
}

/// `adelie.toml`がないプログラムを、`adelie run`で実行した時に作ったものを削除する。
/// `main`は、最初のファイル
pub fn clean_cache(main: &str) -> Result<Option<PathBuf>> {
    remove(cache_dir(main)?)
}

/// 利用者ごとのディレクトリに作ったものを、全て削除する
pub fn clean_caches() -> Result<Vec<PathBuf>> {
    let root = cache_root()?;
    let removed = CACHES.iter().map(|name| remove(root.join(name)));
    removed.filter_map(Result::transpose).collect()
}

/// 中のファイルも含めて削除する。ない場合は`None`を返す。リンクの場合は、リンクだけを削除して、その先にあるものは残す
fn remove(path: PathBuf) -> Result<Option<PathBuf>> {
    match fs::remove_dir_all(&path) {
        Ok(()) => Ok(Some(path)),
        Err(e) if e.kind() == ErrorKind::NotFound => Ok(None),
        Err(e) => {
            let is_running = cfg!(windows) && e.kind() == ErrorKind::PermissionDenied;
            let mut failure = io_error(&path, e);
            if is_running {
                failure.message += MAY_BE_RUNNING;
            }
            Err(failure)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn caches() {
        // 仕様にある例
        assert_eq!(hash(b""), 0xcbf2_9ce4_8422_2325);
        assert_eq!(hash(b"foobar"), 0x8594_4171_f739_67e8);

        let name = |main: &str| {
            let dir = cache_dir(main).unwrap();
            assert_eq!(dir.parent().unwrap(), cache_root().unwrap().join(RUN));
            dir.file_name().unwrap().to_str().unwrap().to_string()
        };
        let main = name("examples/fizzbuzz/src/main.ad");
        let (stem, hash) = main.split_once('-').unwrap();
        assert!(stem == "main" && hash.len() == 16, "{main}");
        // 書き方が違っていても、同じファイルなら同じ場所になる
        assert_eq!(name("./examples/life/../fizzbuzz/src/main.ad"), main);
        for other in [
            "main.ad",
            "examples/life/src/main.ad",
            "examples/fizzbuzz/src/main",
        ] {
            assert_ne!(name(other), main);
        }
        // ファイルやディレクトリがなくてもよい
        assert_eq!(name("missing/a.ad"), name("./missing/a.ad"));
        assert!(name(&"あ".repeat(100)).len() < 200);
    }
}
