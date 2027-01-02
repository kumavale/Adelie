//! .NET向けの出力
//!
//! 出力するものは、`Emit`で選ぶ。
//! - `Emit::Exe`: 下の一式を埋め込んだ、1つの実行ファイル`foo.exe`(Windows以外では`foo`)。
//!   `#[link(name="...")]`で指定された`.dll`だけは、埋め込まずに、同じディレクトリにコピーする
//! - `Emit::Dll`: `dotnet foo.dll`で実行できる一式
//!   - `foo.dll`と、それを作るための`foo.il`
//!   - `foo.runtimeconfig.json`と`foo.deps.json`
//!   - `adelie_std.dll`
//!   - `#[link(name="...")]`で指定された`.dll`
//! - `Emit::Il`: `foo.il`だけ
//!
//! `adelie.toml`に書いたパッケージに入っている`.dll`は、`#[link(name="...")]`で指定されたものと同じように扱う。
//! .NET以外のライブラリが入っている場合は、使っているOSとCPUのものを、同じディレクトリにコピーする。
//! `adelie build`では、それらのライセンスの一覧`foo.licenses.txt`も、同じディレクトリに出力する
//!
//! `include_bytes!`などを使っている場合は、`foo.il`と一緒に、埋め込む内容をまとめた`foo.embedded`も出力する

mod apphost;
pub mod assembly;
pub mod metadata;
mod pdb;
mod pe;

use crate::cli::Emit;
use crate::codegen::il::{Il, RESOURCE_EXTENSION};
use crate::dotnet::apphost::Linked;
use crate::dotnet::assembly::{
    Framework, OLDEST_DOTNET, dotnet_roots, find_newest, is_framework_assembly, is_std_name,
};
use crate::error::{Code, Failure};
use crate::network::check_links;
use std::collections::HashSet;
use std::env::consts::{ARCH, EXE_EXTENSION, EXE_SUFFIX, OS};
use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::{env, fs, io, panic, process, thread};

/// .NETが、よく呼び出す関数の最適化を始めるまで待つ、ミリ秒
const TIERING_DELAY: u32 = 10;
/// `library/std.il`と`library/webview.il`のアセンブリの名前
pub const STD_NAME: &str = "adelie_std";
const STD_IL: &str = concat!(
    include_str!("../../library/std.il"),
    "\n",
    include_str!("../../library/webview.il")
);
/// Windowsで、実行中のプログラムを書き換えたり、削除したりできない場合の説明
pub const MAY_BE_RUNNING: &str = "\nthe program may still be running";
/// .NETが、開発用の設定を読み込むファイル
const DEV_CONFIG_EXTENSION: &str = "runtimeconfig.dev.json";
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

type Result<T> = std::result::Result<T, Failure>;

/// プログラムの実行に必要なもの
#[derive(Clone, Debug)]
pub struct Dependencies {
    /// 使っている.NETのライブラリを含むフレームワーク
    pub frameworks: Vec<Framework>,
    /// ウィンドウを表示するプログラムか
    pub is_gui: bool,
    /// `#[link(name="...")]`で指定されたものと、パッケージに入っているもの
    pub assemblies: Vec<LinkedFile>,
    /// パッケージに入っている、.NET以外のライブラリ
    pub natives: Vec<PathBuf>,
    /// `include_str!`などで読み込んだファイル
    pub embedded: Vec<PathBuf>,
    /// 隣に出力する、パッケージのライセンスの一覧
    pub licenses: Option<String>,
}

/// 出力するディレクトリにコピーするアセンブリ
#[derive(Clone, Debug)]
pub struct LinkedFile {
    pub path: PathBuf,
    /// e.g. `13.0.0.0`
    pub version: String,
}

/// `il_path`と同じディレクトリに出力する準備をする。`input`は、最初のファイル。
/// コンパイルに使ったファイルを、出力するファイルで上書きすることになる場合は、その理由を返す
pub fn prepare(input: &str, il_path: &Path, emit: Emit, dependencies: &Dependencies) -> Result<()> {
    let dir = il_path.parent().unwrap_or(Path::new(""));
    check_output_links(il_path, dependencies)?;
    let mut outputs = vec![il_path.to_path_buf(), resource_path(il_path)];
    if emit != Emit::Il {
        let dll_path = il_path.with_extension("dll");
        let name = il_path.file_stem().unwrap_or_default().to_string_lossy();
        if is_std_name(&name) {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "the name `{STD_NAME}` is used by the compiler: rename the file, or specify another name with `--output`"
                ),
            ));
        }
        if is_framework_assembly(&name, &dependencies.frameworks) {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "the name `{name}` is used by a library of .NET: rename the file, or specify another name with `--output`"
                ),
            ));
        }
        let file_name = |path: &Path| path.file_name().unwrap_or_default().to_ascii_lowercase();
        if let Some(linked) = dependencies
            .assemblies
            .iter()
            .find(|linked| file_name(&linked.path) == file_name(&dll_path))
        {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "the output file has the same name as the linked file `{}`: specify another name with `--output`",
                    linked.path.display()
                ),
            ));
        }
        // .NETは、このファイルがあれば、中に書かれている`.dll`を、プログラムの前に実行する
        let dev_config_path = il_path.with_extension(DEV_CONFIG_EXTENSION);
        if dev_config_path.exists() {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "`{}` changes how .NET runs the program: delete it, or specify another place with `--output`",
                    dev_config_path.display()
                ),
            ));
        }
        outputs.extend([
            dll_path,
            config_path(il_path),
            deps_path(il_path),
            dir.join(STD_NAME).with_extension("dll"),
        ]);
        if emit == Emit::Exe {
            outputs.push(il_path.with_extension(EXE_EXTENSION));
        }
        check_native_names(dependencies, &outputs)?;
    }
    if emit == Emit::Exe {
        let path = il_path.with_extension(EXE_EXTENSION);
        // e.g. Linuxで、`main.ad`と`main`ディレクトリが同じ場所にある場合
        if path.is_dir() {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "the executable file `{}` has the same name as a directory: specify another name with `--output`",
                    path.display()
                ),
            ));
        }
        // 他のファイルは、一時的なディレクトリに作る
        outputs = vec![path];
    }
    if emit != Emit::Il {
        let natives = dependencies.natives.iter().map(|path| file_name(path));
        outputs.extend(natives.map(|name| dir.join(name)));
    }
    if dependencies.licenses.is_some() {
        outputs.push(licenses_path(il_path));
    }
    // 出力するファイルのうち、既にあるもの
    let existing = outputs
        .iter()
        .filter_map(|path| Some((path, fs::canonicalize(path).ok()?)))
        .collect::<Vec<_>>();
    let find_output = |input: &Path| {
        let input = fs::canonicalize(input).ok()?;
        existing.iter().find(|(_, output)| *output == input)
    };
    if let Some((path, _)) = find_output(Path::new(input)) {
        return Err(Failure::new(
            Code::InvalidOutput,
            format!(
                "the output file `{}` would overwrite the source file: rename the source file to `*.ad`",
                path.display()
            ),
        ));
    }
    if !existing.is_empty()
        && let Some((path, _)) = dependencies
            .embedded
            .iter()
            .find_map(|path| find_output(path))
    {
        return Err(Failure::new(
            Code::InvalidOutput,
            format!(
                "the output file `{}` would overwrite a file embedded in the program: specify another place with `--output`",
                path.display()
            ),
        ));
    }
    fs::create_dir_all(dir).map_err(|e| io_error(dir, e))
}

/// パッケージに入っている.NET以外のライブラリが、同じ名前の別のファイルを上書きしないかを調べる。
/// `outputs`は、コンパイラが出力するファイル
fn check_native_names(dependencies: &Dependencies, outputs: &[PathBuf]) -> Result<()> {
    let assemblies = dependencies.assemblies.iter().map(|linked| &linked.path);
    let mut paths = outputs.iter().chain(assemblies).collect::<Vec<_>>();
    for native in &dependencies.natives {
        check_links(native).map_err(|e| io_error(native, e))?;
        let name = file_name(native);
        let is_same = |other: &&&PathBuf| file_name(other).eq_ignore_ascii_case(&name);
        match paths.iter().find(is_same) {
            None => paths.push(native),
            // いくつかのパッケージに、同じファイルが入っていることがある
            Some(other)
                if dependencies.natives.contains(other) && read(other)? == read(native)? => {}
            Some(other) => {
                return Err(Failure::new(
                    Code::InvalidOutput,
                    format!(
                        "`{}` cannot be copied next to the program, because `{}` has the same name",
                        native.display(),
                        other.display()
                    ),
                ));
            }
        }
    }
    Ok(())
}

/// 出力するディレクトリに既にあるファイルは、これから調べたり、内容を比べたりするので、その前にリンクを確認する
fn check_output_links(il_path: &Path, dependencies: &Dependencies) -> Result<()> {
    let linked = dependencies.assemblies.iter();
    let linked = linked
        .map(|linked| &linked.path)
        .chain(&dependencies.natives);
    let linked = linked.map(|path| file_name(path));
    let outputs = [
        il_path.to_path_buf(),
        resource_path(il_path),
        il_path.with_extension("dll"),
        il_path.with_extension(EXE_EXTENSION),
        il_path.with_extension(DEV_CONFIG_EXTENSION),
        config_path(il_path),
        deps_path(il_path),
        licenses_path(il_path),
    ]
    .into_iter()
    .chain(
        [format!("{STD_NAME}.dll")]
            .into_iter()
            .chain(linked)
            .map(|name| il_path.with_file_name(name)),
    );
    for path in outputs {
        check_links(&path).map_err(|e| io_error(&path, e))?;
    }
    Ok(())
}

/// コマンドに渡すパス。`-`などで始まる名前のファイルが、オプションとして扱われるのを防ぐ
fn to_argument(path: &Path) -> PathBuf {
    std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf())
}

/// `il_path`から作ったプログラムを実行して、終了コードを返す
pub fn run(il_path: &Path, args: &[OsString]) -> Result<i32> {
    let mut command = command(il_path, args)?;
    let dotnet = PathBuf::from(command.get_program());
    let failed = |e| {
        Failure::new(
            Code::MissingTool,
            format!("failed to run `{}`: {e}", dotnet.display()),
        )
    };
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

/// `il_path`から作ったプログラムを、標準入力を空にして実行して、終わるまで待つ
pub fn output(il_path: &Path, args: &[OsString]) -> Result<Output> {
    let mut command = command(il_path, args)?;
    let output = command.stdin(Stdio::null()).output();
    output.map_err(|e| {
        Failure::new(
            Code::MissingTool,
            format!("failed to run `{}`: {e}", command.get_program().display()),
        )
    })
}

/// `il_path`から作ったプログラムを実行するコマンド
fn command(il_path: &Path, args: &[OsString]) -> Result<Command> {
    let mut command = Command::new(find_dotnet()?);
    command
        .arg(to_argument(&il_path.with_extension("dll")))
        .args(args);
    Ok(command)
}

/// `dotnet`コマンドの場所。コンパイルするプログラムと一緒に置かれた偽物を使わないように、
/// `PATH`にある相対パスは無視する
pub fn find_dotnet() -> Result<PathBuf> {
    let path = env::var_os("PATH").unwrap_or_default();
    env::split_paths(&path)
        .filter(|dir| dir.is_absolute())
        .chain(dotnet_roots())
        .map(|dir| dir.join(format!("dotnet{EXE_SUFFIX}")))
        .find(|path| path.is_file())
        .ok_or_else(|| {
            Failure::new(
                Code::MissingTool,
                "the `dotnet` command is not found: install .NET (https://dotnet.microsoft.com/download)",
            )
        })
}

fn config_path(il_path: &Path) -> PathBuf {
    il_path.with_extension("runtimeconfig.json")
}

fn deps_path(il_path: &Path) -> PathBuf {
    il_path.with_extension("deps.json")
}

/// パッケージのライセンスの一覧
fn licenses_path(il_path: &Path) -> PathBuf {
    il_path.with_extension("licenses.txt")
}

/// 埋め込むリソースの内容を入れるファイル
fn resource_path(il_path: &Path) -> PathBuf {
    il_path.with_extension(RESOURCE_EXTENSION)
}

/// 作った`.il`のパスを返す
pub fn write_il(il: &Il, il_path: &Path) -> Result<PathBuf> {
    if !il.resource.is_empty() {
        write_if_changed(&resource_path(il_path), &il.resource)?;
    }
    write_if_changed(il_path, &il.to_bytes())?;
    Ok(il_path.to_path_buf())
}

/// `dotnet`コマンドで実行できる一式を、`il_path`と同じディレクトリに作る。起動する`.dll`のパスを返す
pub fn write_dll(
    il: &Il,
    il_path: &Path,
    ilasm: &Path,
    dependencies: &Dependencies,
) -> Result<PathBuf> {
    write_il(il, il_path)?;
    let assemblies = build(il, il_path, ilasm)?;
    for (name, data) in &assemblies {
        write_if_changed(&il_path.with_file_name(name), data)?;
    }
    let linked = copy_linked(il_path, dependencies)?;
    write_if_changed(
        &config_path(il_path),
        runtimeconfig(&dependencies.frameworks).as_bytes(),
    )?;
    write_if_changed(
        &deps_path(il_path),
        apphost::deps_json(&assemblies, &linked).as_bytes(),
    )?;
    Ok(il_path.with_extension("dll"))
}

/// プログラムと標準ライブラリのアセンブリを作って、それらの名前と内容を返す。最初のものが、起動するアセンブリになる。
/// 出力するディレクトリにあるものは、このコンパイラが作ったものとは限らないので、いつも一時的なディレクトリに作る
fn build(il: &Il, il_path: &Path, ilasm: &Path) -> Result<[(String, Vec<u8>); 2]> {
    let dir = TempDir::new(&env::temp_dir())?;
    let program_path = dir.0.join(il_path.file_name().unwrap_or_default());
    let std_path = dir.0.join(STD_NAME).with_extension("il");
    if !il.resource.is_empty() {
        let path = resource_path(&program_path);
        fs::write(&path, &*il.resource).map_err(|e| io_error(&path, e))?;
    }
    thread::scope(|scope| {
        let std = scope.spawn(|| assemble(ilasm, &std_path, STD_IL.as_bytes(), true));
        let program = assemble(ilasm, &program_path, &il.to_bytes(), false);
        let std = std.join().unwrap_or_else(|e| panic::resume_unwind(e));
        let (name, mut program) = program?;
        let stem = il_path.file_stem().unwrap_or_default().to_string_lossy();
        // 作れなくても、プログラムの動作は変わらない
        if let Some(embedded) = pdb::embed(&program, il, &stem) {
            program = embedded;
        } else {
            debug_assert!(false, "デバッグ情報を作れない: {}", il_path.display());
        }
        Ok([(name, program), std?])
    })
}

/// プログラムが使う`.dll`などと、それらのライセンスの一覧を、`il_path`と同じディレクトリに出力する
fn copy_linked(il_path: &Path, dependencies: &Dependencies) -> Result<Linked> {
    let mut linked = Linked::default();
    let copy = |path: &Path| {
        let name = file_name(path);
        write_if_changed(&il_path.with_file_name(&name), &read(path)?)?;
        Ok::<_, Failure>(name)
    };
    for LinkedFile { path, version } in &dependencies.assemblies {
        // Adelieで作った`.dll`と同じ場所にあるもの。コンパイラのバージョンに合うものを使う
        if path
            .file_stem()
            .is_some_and(|name| is_std_name(&name.to_string_lossy()))
        {
            continue;
        }
        linked.assemblies.push((copy(path)?, version.clone()));
    }
    for path in &dependencies.natives {
        let name = copy(path)?;
        if !linked.natives.contains(&name) {
            linked.natives.push(name);
        }
    }
    if let Some(licenses) = &dependencies.licenses {
        write_if_changed(&licenses_path(il_path), licenses.as_bytes())?;
    }
    Ok(linked)
}

fn file_name(path: &Path) -> String {
    path.file_name()
        .unwrap_or_default()
        .to_string_lossy()
        .into_owned()
}

/// `write_dll`で作るものを埋め込んだ、1つの実行ファイルを、`il_path`と同じディレクトリに作る。
/// `#[link(name="...")]`で指定された`.dll`は、ライセンスによっては、利用者が差し替えられる必要があるので、埋め込まない。
/// `template`は、`find_apphost`で見つけたもの。作った実行ファイルのパスを返す
pub fn write_executable(
    il: &Il,
    il_path: &Path,
    ilasm: &Path,
    template: &Path,
    dependencies: &Dependencies,
) -> Result<PathBuf> {
    let assemblies = build(il, il_path, ilasm)?;
    let linked = copy_linked(il_path, dependencies)?;

    let host = apphost::create(
        read(template)?,
        &assemblies,
        &linked,
        &runtimeconfig(&dependencies.frameworks),
        dependencies.is_gui,
    )
    .ok_or_else(|| {
        Failure::new(
            Code::MissingTool,
            format!(
                "could not create an executable file from `{}`",
                template.display()
            ),
        )
    })?;
    let path = il_path.with_extension(EXE_EXTENSION);
    write_if_changed(&path, &host)?;
    allow_execution(&path).map_err(|e| io_error(&path, e))?;
    Ok(path)
}

/// `path`を読める利用者が、実行もできるようにする。
/// `apphost`の権限は、Microsoftが配布している.NET SDKでは実行できないものになっているので、使わない
#[cfg(unix)]
fn allow_execution(path: &Path) -> io::Result<()> {
    use std::os::unix::fs::PermissionsExt;
    let mut permissions = fs::metadata(path)?.permissions();
    let mode = permissions.mode();
    permissions.set_mode(mode | (mode & 0o444) >> 2);
    fs::set_permissions(path, permissions)
}

/// Windowsには、実行するための権限がない
#[cfg(not(unix))]
fn allow_execution(_path: &Path) -> io::Result<()> {
    Ok(())
}

/// 使い終わったら削除する、空のディレクトリ。他の利用者は、中を見ることも変更することもできない
pub struct TempDir(PathBuf);

impl TempDir {
    pub fn path(&self) -> &Path {
        &self.0
    }

    /// `dir`の中に作る
    pub fn new(dir: &Path) -> Result<Self> {
        // Windowsの`env::temp_dir`は、利用者ごとに違う場所になる
        #[cfg_attr(not(unix), allow(unused_mut))]
        let mut builder = fs::DirBuilder::new();
        #[cfg(unix)]
        std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
        let mut number = 0;
        loop {
            let path = dir.join(format!("adelie-{}-{number}", process::id()));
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

/// 毎回上書きすると、実行中にコンパイルできなくなるので、内容が同じであれば何もしない。
/// 同時に実行している他のコンパイルやプログラムが、書いている途中のファイルを読まないように、書き終わってから置き換える
pub fn write_if_changed(path: &Path, data: &[u8]) -> Result<()> {
    let is_latest = || fs::read(path).is_ok_and(|current| current == data);
    if is_latest() {
        return Ok(());
    }
    // 別のディスクからは移動できないので、同じディレクトリの中に作る
    let dir = TempDir::new(path.parent().unwrap_or(Path::new("")))?;
    let temp_path = dir.0.join("new");
    match fs::write(&temp_path, data).and_then(|()| fs::rename(&temp_path, path)) {
        Ok(()) => Ok(()),
        // 他のコンパイルが、先に同じものを書いた場合
        Err(_) if is_latest() => Ok(()),
        // Windowsでは、実行中のプログラムは置き換えられない
        Err(e)
            if cfg!(windows) && e.kind() == io::ErrorKind::PermissionDenied && path.is_file() =>
        {
            let mut failure = io_error(path, e);
            failure.message += MAY_BE_RUNNING;
            Err(failure)
        }
        Err(e) => Err(io_error(path, e)),
    }
}

/// 環境変数`ADELIE_ILASM`、NuGetのパッケージフォルダの順に探す。なければ、インストールする手順を返す
pub fn find_ilasm() -> Result<PathBuf> {
    if let Some(path) = env::var_os("ADELIE_ILASM").filter(|path| !path.is_empty()) {
        return Ok(PathBuf::from(path));
    }

    let packages = nuget_packages().ok_or(Failure::new(
        Code::MissingTool,
        "could not find the home directory",
    ))?;
    let rid = runtime_identifier();
    let package = format!("runtime.{rid}.Microsoft.NETCore.ILAsm");
    let path = Path::new("runtimes")
        .join(&rid)
        .join("native")
        .join(format!("ilasm{EXE_SUFFIX}"));
    find_newest(&packages.join(package.to_lowercase()), |dir, _| Some(dir.join(&path)).filter(|path| path.is_file()))
        .map(|(_, path)| path)
        // `dotnet package download`は、10.0.200より古い.NET SDKでは使えない
        .ok_or_else(|| Failure::new(Code::MissingTool, format!(
            "ilasm, the IL assembler of .NET, is not installed\n\
             run the following commands once to install it from NuGet, or set `ADELIE_ILASM` to its path\n\
             the directory `ilasm` is not needed after that\n\
             \n    dotnet new classlib -o ilasm\
             \n    dotnet add ilasm package {package}"
        )))
}

/// NuGetのパッケージがインストールされる場所。
/// コンパイルするプログラムと一緒に置かれた偽物を使わないように、空の値や相対パスは無視する
pub fn nuget_packages() -> Option<PathBuf> {
    env::var_os("NUGET_PACKAGES")
        .map(PathBuf::from)
        .filter(|path| path.is_absolute())
        .or_else(|| env::home_dir().map(|home| home.join(".nuget").join("packages")))
        .filter(|path| path.is_absolute())
}

/// 使っているOSとCPU。e.g. `win-x64`, `linux-arm64`
pub fn runtime_identifier() -> String {
    let os = match OS {
        "windows" => "win",
        "macos" => "osx",
        // Alpine Linuxなど
        "linux" if cfg!(target_env = "musl") => "linux-musl",
        os => os,
    };
    let arch = match ARCH {
        "x86_64" => "x64",
        "aarch64" => "arm64",
        arch => arch,
    };
    format!("{os}-{arch}")
}

/// `il`を`il_path`に書き込んで、同じディレクトリに`.dll`を作る。作ったものの名前と内容を返す
fn assemble(
    ilasm: &Path,
    il_path: &Path,
    il: &[u8],
    is_library: bool,
) -> Result<(String, Vec<u8>)> {
    fs::write(il_path, il).map_err(|e| io_error(il_path, e))?;
    let dll_path = il_path.with_extension("dll");
    let mut output_option = OsString::from("-OUTPUT=");
    output_option.push(to_argument(&dll_path));
    let mut command = Command::new(ilasm);
    // `-DET`: 同じ`.il`からは、いつも同じ内容の`.dll`を作る
    command.arg("-QUIET").arg("-NOLOGO").arg("-DET");
    if is_library {
        command.arg("-DLL");
    }
    let output = command
        .arg(output_option)
        .arg(to_argument(il_path))
        .output()
        .map_err(|e| {
            Failure::new(Code::MissingTool, format!(
                "failed to run ilasm `{}`: {e}\nthe environment variable `ADELIE_ILASM` specifies its path",
                ilasm.display()
            ))
        })?;
    if output.status.success() {
        Ok((file_name(&dll_path), read(&dll_path)?))
    } else {
        Err(Failure::new(
            Code::CompilerBug,
            format!(
                "ilasm failed: {}\n{}{}",
                file_name(il_path),
                String::from_utf8_lossy(&output.stdout),
                String::from_utf8_lossy(&output.stderr),
            ),
        ))
    }
}

/// .NETのライブラリを`use`していないプログラムに必要なフレームワーク。対応している全ての.NETで実行できる。
/// `used_assemblies`は、`extern`で宣言して使っているものも含む
pub fn default_frameworks(used_assemblies: &HashSet<String>) -> Vec<Framework> {
    let framework = |name| Framework {
        name,
        version: format!("{OLDEST_DOTNET}.0.0"),
    };
    let mut frameworks = vec![framework("Microsoft.NETCore.App")];
    // 宣言しただけで使っていない場合は、Windows以外でも実行できるように含めない
    if WINDOWS_DESKTOP_ASSEMBLIES
        .iter()
        .any(|name| used_assemblies.contains(*name))
    {
        frameworks.push(framework("Microsoft.WindowsDesktop.App"));
    }
    frameworks
}

/// `frameworks`より新しい、インストール済みの最新の.NETで実行する。
///
/// .NETは、初めて呼び出した関数を簡単にコンパイルし、よく呼び出すものを後で最適化する。標準の設定では、新しい関数の
/// コンパイルが100ミリ秒の間なくなるまで始めないので、短いプログラムは、最適化する前に終わってしまう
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
    ],
    "configProperties": {{
      "System.Runtime.TieredCompilation.CallCountingDelayMs": {TIERING_DELAY}
    }}
  }}
}}
"#
    )
}

pub fn io_error(path: &Path, e: io::Error) -> Failure {
    Failure::file(path.display(), &e)
}

#[cfg(all(test, unix))]
mod tests {
    use super::{TempDir, allow_execution};
    use std::os::unix::fs::PermissionsExt;
    use std::{env, fs};

    #[test]
    fn executable_permissions() {
        let dir = TempDir::new(&env::temp_dir()).unwrap();
        let path = dir.0.join("main");
        fs::write(&path, "").unwrap();
        for (mode, expect) in [
            (0o644, 0o755),
            (0o600, 0o700),
            (0o640, 0o750),
            (0o755, 0o755),
        ] {
            fs::set_permissions(&path, fs::Permissions::from_mode(mode)).unwrap();
            allow_execution(&path).unwrap();
            let mode = fs::metadata(&path).unwrap().permissions().mode();
            assert_eq!(mode & 0o777, expect, "{mode:o}");
        }
    }
}
