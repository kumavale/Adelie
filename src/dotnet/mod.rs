//! .NET向けの出力
//!
//! 出力するものは、`Emit`で選ぶ。
//! - `Emit::Exe`: 下の一式を埋め込んだ、1つの実行ファイル`foo.exe`(Windows以外では`foo`)。
//!   `#[link(name="...")]`で指定された`.dll`だけは、埋め込まずに、同じディレクトリにコピーする
//! - `Emit::Dll`: `dotnet foo.dll`で実行できる一式
//!   - `foo.dll`と、それを作るための`foo.il`
//!   - `foo.runtimeconfig.json`
//!   - `adelie_std.dll`と、それを作るための`adelie_std.il`
//!   - `#[link(name="...")]`で指定された`.dll`
//! - `Emit::Il`: `foo.il`だけ

mod apphost;
pub mod assembly;
pub mod metadata;

use crate::cli::{Emit, Options};
use crate::codegen::il::Il;
use crate::dotnet::assembly::{Framework, find_newest};
use std::env::consts::{ARCH, EXE_EXTENSION, EXE_SUFFIX, OS};
use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::{env, fs, io, process};

/// `library/std.il`のアセンブリの名前
const STD_NAME: &str = "adelie_std";
const STD_IL: &str = include_str!("../../library/std.il");
/// `Microsoft.WindowsDesktop.App`に含まれるアセンブリ
const WINDOWS_DESKTOP_ASSEMBLIES: [&str; 6] = [
    "System.Windows.Forms",
    "System.Drawing.Common",
    "Microsoft.Win32.SystemEvents",
    "PresentationCore",
    "PresentationFramework",
    "WindowsBase",
];
/// ウィンドウを表示するプログラムが使うアセンブリ
pub const GUI_ASSEMBLIES: [&str; 2] = ["System.Windows.Forms", "PresentationFramework"];

type Result<T> = std::result::Result<T, String>;

/// プログラムの実行に必要なもの
#[derive(Clone, Debug)]
pub struct Dependencies {
    /// `use`した.NETのライブラリを含むフレームワーク。ライブラリを`use`していない場合は`None`
    pub frameworks: Option<Vec<Framework>>,
    /// ウィンドウを表示するプログラムか
    pub is_gui: bool,
    /// 自作のアセンブリの場所
    pub assemblies: Vec<PathBuf>,
}

/// 出力するディレクトリを用意する。
/// コンパイルに使ったファイルを、出力するファイルで上書きすることになる場合は、その理由を返す
pub fn prepare(options: &Options, emit: Emit, dependencies: &Dependencies) -> Result<()> {
    let il_path = &options.il_path;
    let dir = il_path.parent().unwrap_or(Path::new(""));
    let mut outputs = vec![il_path.clone()];
    if emit != Emit::Il {
        let dll_path = il_path.with_extension("dll");
        // .NETは、アセンブリの名前の大文字と小文字を区別しない
        if il_path
            .file_stem()
            .unwrap_or_default()
            .eq_ignore_ascii_case(STD_NAME)
        {
            return Err(format!(
                "the name `{STD_NAME}` is used by the compiler: rename the file, or specify another name with `--output`"
            ));
        }
        let file_name = |path: &Path| path.file_name().unwrap_or_default().to_ascii_lowercase();
        if let Some(path) = dependencies
            .assemblies
            .iter()
            .find(|path| file_name(path) == file_name(&dll_path))
        {
            return Err(format!(
                "the output file has the same name as the linked file `{}`: specify another name with `--output`",
                path.display()
            ));
        }
        let std_path = dir.join(STD_NAME);
        outputs.extend([
            dll_path,
            config_path(il_path),
            std_path.with_extension("il"),
            std_path.with_extension("dll"),
        ]);
    }
    if emit == Emit::Exe {
        let path = il_path.with_extension(EXE_EXTENSION);
        // e.g. Linuxで、`main.ad`と`main`ディレクトリが同じ場所にある場合
        if path.is_dir() {
            return Err(format!(
                "the executable file `{}` has the same name as a directory: specify another name with `--output`",
                path.display()
            ));
        }
        // 他のファイルは、一時的なディレクトリに作る
        outputs = vec![path];
    }
    let input = fs::canonicalize(&options.input).ok();
    if let Some(path) = outputs
        .iter()
        .find(|path| input.is_some() && fs::canonicalize(path).ok() == input)
    {
        return Err(format!(
            "the output file `{}` would overwrite the source file: rename the source file to `*.ad`",
            path.display()
        ));
    }
    fs::create_dir_all(dir).map_err(|e| io_error(dir, e))
}

/// コマンドに渡すパス。`-`などで始まる名前のファイルが、オプションとして扱われるのを防ぐ
fn to_argument(path: &Path) -> PathBuf {
    std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf())
}

/// `il_path`から作ったプログラムを実行して、終了コードを返す
pub fn run(il_path: &Path, args: &[OsString]) -> Result<i32> {
    let mut command = Command::new("dotnet");
    command
        .arg(to_argument(&il_path.with_extension("dll")))
        .args(args);
    let failed = |e| format!("failed to run `dotnet`: {e}");
    // シグナルでの終了も同じになるように、プロセスを置き換える
    #[cfg(unix)]
    return Err(failed(std::os::unix::process::CommandExt::exec(
        &mut command,
    )));
    #[cfg(not(unix))]
    return command
        .status()
        .map(|status| status.code().unwrap_or(1))
        .map_err(failed);
}

fn config_path(il_path: &Path) -> PathBuf {
    il_path.with_extension("runtimeconfig.json")
}

pub fn write_il(il: &Il, il_path: &Path) -> Result<()> {
    il.write(il_path).map_err(|e| io_error(il_path, e))
}

/// `dotnet`コマンドで実行できる一式を、`il_path`と同じディレクトリに作る
pub fn write_dll(il: &Il, il_path: &Path, ilasm: &Path, dependencies: &Dependencies) -> Result<()> {
    build(il, il_path, ilasm, dependencies)?;
    copy_linked(il_path, dependencies).map(|_| ())
}

/// `write_dll`で作るもののうち、`#[link(name="...")]`で指定された`.dll`以外を作る。
/// 作ったアセンブリの場所を返す。最初のものが、起動するアセンブリになる
fn build(
    il: &Il,
    il_path: &Path,
    ilasm: &Path,
    dependencies: &Dependencies,
) -> Result<[PathBuf; 2]> {
    write_il(il, il_path)?;
    let std_path = build_std(ilasm, il_path.parent().unwrap_or(Path::new("")))?;
    let assemblies = [assemble(ilasm, il_path, false)?, std_path];

    let config_path = config_path(il_path);
    let frameworks = match &dependencies.frameworks {
        Some(frameworks) => frameworks,
        None => &default_frameworks(&String::from_utf8_lossy(&read(il_path)?)),
    };
    fs::write(&config_path, runtimeconfig(frameworks)).map_err(|e| io_error(&config_path, e))?;
    Ok(assemblies)
}

/// `#[link(name="...")]`で指定された`.dll`を、`il_path`と同じディレクトリにコピーして、それらの名前を返す
fn copy_linked(il_path: &Path, dependencies: &Dependencies) -> Result<Vec<String>> {
    let mut names = vec![];
    for path in &dependencies.assemblies {
        // Adelieで作った`.dll`と同じ場所にあるもの。コンパイラのバージョンに合うものを使う
        if path
            .file_stem()
            .is_some_and(|name| name.eq_ignore_ascii_case(STD_NAME))
        {
            continue;
        }
        write_if_changed(
            &il_path.with_file_name(path.file_name().unwrap_or_default()),
            &read(path)?,
        )?;
        names.push(file_name(path));
    }
    Ok(names)
}

fn file_name(path: &Path) -> String {
    path.file_name()
        .unwrap_or_default()
        .to_string_lossy()
        .into_owned()
}

/// `write_dll`で作るものを埋め込んだ、1つの実行ファイルを、`il_path`と同じディレクトリに作る。
/// `#[link(name="...")]`で指定された`.dll`は、ライセンスによっては、利用者が差し替えられる必要があるので、埋め込まない。
/// `template`は、`find_apphost`で見つけたもの
pub fn write_executable(
    il: &Il,
    il_path: &Path,
    ilasm: &Path,
    template: &Path,
    dependencies: &Dependencies,
) -> Result<()> {
    let dir = TempDir::new()?;
    let temp_path = dir.0.join(il_path.file_name().unwrap_or_default());
    let assemblies = build(il, &temp_path, ilasm, dependencies)?
        .iter()
        .map(|path| Ok((file_name(path), read(path)?)))
        .collect::<Result<Vec<_>>>()?;
    let config = read(&config_path(&temp_path))?;
    let linked = copy_linked(il_path, dependencies)?;

    let host = apphost::create(
        read(template)?,
        &assemblies,
        &linked,
        &String::from_utf8_lossy(&config),
        dependencies.is_gui,
    )
    .ok_or_else(|| {
        format!(
            "could not create an executable file from `{}`",
            template.display()
        )
    })?;
    let path = il_path.with_extension(EXE_EXTENSION);
    write_if_changed(&path, &host)?;
    // Windows以外では、実行できるようにするための権限が必要になる
    fs::metadata(template)
        .and_then(|metadata| fs::set_permissions(&path, metadata.permissions()))
        .map_err(|e| io_error(&path, e))
}

/// 使い終わったら削除する、空のディレクトリ。他の利用者は、中を見ることも変更することもできない
struct TempDir(PathBuf);

impl TempDir {
    fn new() -> Result<Self> {
        // Windowsの`env::temp_dir`は、利用者ごとに違う場所になる
        #[cfg_attr(not(unix), allow(unused_mut))]
        let mut builder = fs::DirBuilder::new();
        #[cfg(unix)]
        std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
        let mut number = 0;
        loop {
            let path = env::temp_dir().join(format!("adelie-{}-{number}", process::id()));
            match builder.create(&path) {
                Ok(()) => return Ok(TempDir(path)),
                // 以前に、途中で強制的に終了した場合
                Err(e) if e.kind() == io::ErrorKind::AlreadyExists => number += 1,
                Err(e) => return Err(io_error(&path, e)),
            }
        }
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn read(path: &Path) -> Result<Vec<u8>> {
    fs::read(path).map_err(|e| io_error(path, e))
}

/// 毎回上書きすると、実行中にコンパイルできなくなるので、内容が同じであれば何もしない
fn write_if_changed(path: &Path, data: &[u8]) -> Result<()> {
    if fs::read(path).is_ok_and(|current| current == data) {
        return Ok(());
    }
    fs::write(path, data).map_err(|e| io_error(path, e))
}

/// 環境変数`ADELIE_ILASM`、NuGetのパッケージフォルダの順に探す。なければ、インストールする手順を返す
pub fn find_ilasm() -> Result<PathBuf> {
    if let Some(path) = env::var_os("ADELIE_ILASM") {
        return Ok(PathBuf::from(path));
    }

    let packages = nuget_packages().ok_or("could not find the home directory")?;
    let rid = runtime_identifier();
    let package = format!("runtime.{rid}.Microsoft.NETCore.ILAsm");
    let path = Path::new("runtimes")
        .join(&rid)
        .join("native")
        .join(format!("ilasm{EXE_SUFFIX}"));
    find_newest(&packages.join(package.to_lowercase()), |dir, _| Some(dir.join(&path)).filter(|path| path.is_file()))
        .map(|(_, path)| path)
        // `dotnet package download`は、10.0.200より古い.NET SDKでは使えない
        .ok_or_else(|| format!(
            "ilasm, the IL assembler of .NET, is not installed\n\
             run the following commands once to install it from NuGet, or set `ADELIE_ILASM` to its path\n\
             the directory `ilasm` is not needed after that\n\
             \n    dotnet new classlib -o ilasm\
             \n    dotnet add ilasm package {package}"
        ))
}

/// NuGetのパッケージがインストールされる場所
pub fn nuget_packages() -> Option<PathBuf> {
    env::var_os("NUGET_PACKAGES")
        .map(PathBuf::from)
        .or_else(|| env::home_dir().map(|home| home.join(".nuget").join("packages")))
}

/// e.g. `win-x64`, `linux-arm64`
fn runtime_identifier() -> String {
    let os = match OS {
        "windows" => "win",
        "macos" => "osx",
        os => os,
    };
    let arch = match ARCH {
        "x86_64" => "x64",
        "aarch64" => "arm64",
        arch => arch,
    };
    format!("{os}-{arch}")
}

/// 標準ライブラリが既に最新なら何もしない。
/// 毎回上書きすると、同じディレクトリのプログラムを実行中にコンパイルできなくなるため。
fn build_std(ilasm: &Path, dir: &Path) -> Result<PathBuf> {
    let il_path = dir.join(STD_NAME).with_extension("il");
    let dll_path = il_path.with_extension("dll");
    let is_latest = dll_path.is_file() && fs::read_to_string(&il_path).is_ok_and(|il| il == STD_IL);
    if is_latest {
        return Ok(dll_path);
    }
    fs::write(&il_path, STD_IL).map_err(|e| io_error(&il_path, e))?;
    assemble(ilasm, &il_path, true).inspect_err(|_| {
        // 失敗したものを最新と誤認しないようにする
        let _ = fs::remove_file(&il_path);
    })
}

/// `il_path`から`.dll`を作って、その場所を返す
fn assemble(ilasm: &Path, il_path: &Path, is_library: bool) -> Result<PathBuf> {
    let dll_path = il_path.with_extension("dll");
    let mut command = Command::new(ilasm);
    // `-DET`: 同じ`.il`からは、いつも同じ内容の`.dll`を作る
    command.arg("-QUIET").arg("-NOLOGO").arg("-DET");
    if is_library {
        command.arg("-DLL");
    }
    let output = command
        .arg(format!("-OUTPUT={}", dll_path.display()))
        .arg(to_argument(il_path))
        .output()
        .map_err(|e| io_error(ilasm, e))?;
    if output.status.success() {
        Ok(dll_path)
    } else {
        Err(format!(
            "ilasm failed: {}\n{}{}",
            il_path.display(),
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr),
        ))
    }
}

/// ライブラリを`use`していない場合は、.NET 8以降で実行できる
fn default_frameworks(il: &str) -> Vec<Framework> {
    let framework = |name| Framework {
        name,
        version: "8.0.0".to_string(),
    };
    let mut frameworks = vec![framework("Microsoft.NETCore.App")];
    // 宣言しただけで使っていない場合は、Windows以外でも実行できるように含めない
    if WINDOWS_DESKTOP_ASSEMBLIES
        .iter()
        .any(|name| il.contains(&format!("[{name}]")))
    {
        frameworks.push(framework("Microsoft.WindowsDesktop.App"));
    }
    frameworks
}

/// `frameworks`より新しい、インストール済みの最新の.NETで実行する
fn runtimeconfig(frameworks: &[Framework]) -> String {
    let tfm = frameworks[0]
        .version
        .split('.')
        .take(2)
        .collect::<Vec<_>>()
        .join(".");
    let frameworks = frameworks
        .iter()
        .map(|Framework { name, version }| {
            format!(r#"      {{ "name": "{name}", "version": "{version}" }}"#)
        })
        .collect::<Vec<_>>()
        .join(",\n");
    format!(
        r#"{{
  "runtimeOptions": {{
    "tfm": "net{tfm}",
    "rollForward": "LatestMajor",
    "frameworks": [
{frameworks}
    ]
  }}
}}
"#
    )
}

fn io_error(path: &Path, e: io::Error) -> String {
    format!("{}: {e}", path.display())
}
