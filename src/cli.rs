//! コマンドラインの引数

use crate::error::{Code, Failure, explain, explain_all};
use std::env::consts::EXE_EXTENSION;
use std::ffi::OsString;
use std::io::IsTerminal;
use std::path::{Path, PathBuf, is_separator};
use std::{env, io};

const HELP: &str = "\
The compiler of the Adelie programming language

Usage: adelie new [OPTIONS] <DIRECTORY>
       adelie build [OPTIONS] [FILE]
       adelie run [OPTIONS] [FILE] [ARGS]...
       adelie test [OPTIONS] [FILE] [FILTER]
       adelie check [OPTIONS] [FILE]
       adelie fmt [OPTIONS] [FILE]...
       adelie doc [OPTIONS] [FILE]
       adelie clean [OPTIONS] [FILE]
       adelie fetch [OPTIONS] [FILE]
       adelie add [OPTIONS] <PACKAGE>[@VERSION]...
       adelie update [OPTIONS] [PACKAGE]...
       adelie explain [CODE]
       adelie lsp

If [FILE] is omitted, `adelie.toml` in the current directory is used. In `src` and the directories in
it, the one next to `src` is used. The first file is `src/main.ad`, `src/lib.ad`, or the one written
in `main`. In this case, write `--` before [ARGS] and [FILTER], such as `adelie run -- a b`

Commands:
  new    Create a new program in <DIRECTORY>, which is created if it does not exist. To use the
         current directory, write `.`. No existing file is changed
  build  Compile the program, and write it to `.target/release` next to `adelie.toml`. If there is no
         `adelie.toml`, it is written next to [FILE]
  run    Compile the program and run it. The arguments after [FILE] are passed to the program
  test   Compile the program and run the functions with `#[test]`. If [FILTER] is specified, only
         the ones whose names contain it are run
  check  Report the errors without writing any files
  fmt    Format the files, including the ones of `mod name;`. The line breaks are not changed. If
         [FILE] is `-`, the standard input is formatted, and written to the standard output
  doc    Write the docs of the `pub` items in Markdown, which mdBook converts to HTML
  clean  Delete `.target`, where the compiled programs are written. If there is no `adelie.toml`,
         delete what `run` wrote for [FILE]
  fetch  Get the packages in `adelie.toml`, and the ones that its libraries use, from NuGet, and
         write `adelie.lock`
  add    Add the packages to `adelie.toml`, and get them like `fetch`. If it does not exist, it is
         created in the current directory. The default of @VERSION is the latest version
  update Change the packages in `adelie.toml` to the latest versions, and get them like `fetch`. The
         default is all of them
  explain
         Show the causes of the error [CODE], such as `E0101`, and how to fix it. The default is the
         list of all errors
  lsp    Start the language server, which shows and fixes the errors, shows the types and what can
         be written next, moves to the definitions, renames them, and formats the files in editors.
         Editors start it, and communicate with it through the standard input and output

Only `fetch`, `add` and `update` use the network

Options:
      --lib            Create a library with `new` instead of a program
  -o, --output <PATH>  Write the output of `build`, `run` and `doc` to the file or the directory
                       <PATH>
      --emit <KIND>    What `build` outputs:
                         `exe` (default): a single executable file
                         `dll`: the files to run with the `dotnet` command
                         `il`: only the IL, which does not require ilasm
      --cache          Delete what `run` and `lsp` wrote outside of the programs with `clean`
      --check          Do not write the files that `fmt` formats, and fail if they are not formatted
      --color <WHEN>   Color the messages: `auto` (default), `always` or `never`
  -q, --quiet          Do not print the progress
  -h, --help           Print this help
  -V, --version        Print the version, and the commit that the compiler was built from

Environment variables:
  ADELIE_ILASM  The path of ilasm. By default, the one installed from NuGet is used
  NO_COLOR      Do not color the messages, unless `--color always` is specified
";

type Result<T> = std::result::Result<T, Failure>;

/// `fmt`で、標準入力を表すファイルの名前
const STDIN: &str = "-";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Command {
    New,
    Build,
    Run,
    Test,
    Check,
    Fmt,
    Doc,
    Clean,
    Fetch,
    Add,
    Update,
    Explain,
    Lsp,
}

impl Command {
    fn find(name: &str) -> Option<Self> {
        match name {
            "new" => Some(Command::New),
            "build" => Some(Command::Build),
            "run" => Some(Command::Run),
            "test" => Some(Command::Test),
            "check" => Some(Command::Check),
            "fmt" => Some(Command::Fmt),
            "doc" => Some(Command::Doc),
            "clean" => Some(Command::Clean),
            "fetch" => Some(Command::Fetch),
            "add" => Some(Command::Add),
            "update" => Some(Command::Update),
            "explain" => Some(Command::Explain),
            "lsp" => Some(Command::Lsp),
            _ => None,
        }
    }
}

/// 出力するもの
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Emit {
    /// `Dll`を埋め込んだ、1つの実行ファイル
    Exe,
    /// `dotnet`コマンドで実行できる一式
    Dll,
    /// `.il`だけ
    Il,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Options {
    pub command: Command,
    /// 最初のファイル
    pub input: String,
    /// `--output`で指定した場所に出力する、`.il`のパス。省略した場合の場所は、`output.rs`で決める
    pub output: Option<PathBuf>,
    pub emit: Emit,
    /// メッセージに色を付けるか
    pub color: bool,
    pub quiet: bool,
    /// `run`で、実行するプログラムに渡す引数
    pub args: Vec<OsString>,
    /// `test`で実行するテストの、名前に含まれる文字列
    pub filter: String,
}

/// `new`の設定
#[derive(Debug, PartialEq, Eq)]
pub struct NewOptions {
    /// ファイルを作るディレクトリ
    pub dir: String,
    /// プログラムの代わりに、ライブラリを作るか
    pub is_library: bool,
    pub color: bool,
    pub quiet: bool,
}

/// `doc`の設定
#[derive(Debug, PartialEq, Eq)]
pub struct DocOptions {
    /// 最初のファイル
    pub input: String,
    /// ページを書き込むディレクトリ。省略した場合は`None`
    pub output: Option<PathBuf>,
    pub color: bool,
    pub quiet: bool,
}

/// `clean`の設定
#[derive(Debug, PartialEq, Eq)]
pub struct CleanOptions {
    /// 最初のファイル。省略した場合は`None`
    pub file: Option<String>,
    /// `adelie.toml`がない全てのプログラムの、`run`で作ったものを削除するか
    pub is_cache: bool,
    pub color: bool,
    pub quiet: bool,
}

/// `fmt`の設定
#[derive(Debug, PartialEq, Eq)]
pub struct FormatOptions {
    /// 整形するファイル。標準入力の場合は`None`
    pub inputs: Option<Vec<String>>,
    /// 書き込まずに、整形してあるかを調べるか
    pub is_check: bool,
    pub color: bool,
    pub quiet: bool,
}

/// `fetch`の設定
#[derive(Debug, PartialEq, Eq)]
pub struct FetchOptions {
    /// `adelie.toml`を使うプログラムのファイル。省略した場合は`None`
    pub file: Option<String>,
    pub color: bool,
    pub quiet: bool,
}

/// `add`と`update`の設定
#[derive(Debug, PartialEq, Eq)]
pub struct EditOptions {
    /// パッケージの名前。`add`では、`Newtonsoft.Json@13.0.3`のように、バージョンも書ける
    pub packages: Vec<String>,
    pub color: bool,
    pub quiet: bool,
}

/// 引数で指定されたこと
#[derive(Debug, PartialEq, Eq)]
pub enum Action {
    New(NewOptions),
    Compile(Options),
    Format(FormatOptions),
    Doc(DocOptions),
    Clean(CleanOptions),
    Fetch(FetchOptions),
    Add(EditOptions),
    Update(EditOptions),
    Lsp,
    /// 標準出力に表示して終了する
    Print(String),
}

/// `args`は、コンパイラ自身のパスを含まない。使い方の誤りは`Err`になる。
/// `find_main`は、ファイルを省略した場合に、最初のファイルを返す。引数は、メッセージに色を付けるか
pub fn parse(
    args: impl IntoIterator<Item = OsString>,
    find_main: impl FnOnce(bool) -> Result<String>,
) -> Result<Action> {
    let mut args = args.into_iter();
    let (mut command, mut inputs) = (None, vec![]);
    let (mut output, mut emit, mut color, mut quiet) = (None, None, None, false);
    let (mut filter, mut is_check, mut omits_file) = (None, false, false);
    let (mut is_library, mut is_cache) = (false, false);

    // `run`では、ファイルより後ろの引数は、全てプログラムに渡す
    while !(command == Some(Command::Run) && (omits_file || !inputs.is_empty())) {
        let Some(arg) = args.next() else { break };
        let arg = utf8(arg)?;
        // `--name=value`
        let (name, mut inline) = match arg.split_once('=') {
            Some((name, value)) if name.starts_with("--") => (name, Some(value.to_string())),
            _ => (arg.as_str(), None),
        };
        let mut value = || match inline.take() {
            Some(value) => Ok(value),
            None => args.next().map_or_else(
                || Err(wrong_usage(format!("`{name}` requires a value"))),
                utf8,
            ),
        };
        match name {
            "-h" | "--help" => return Ok(Action::Print(HELP.to_string())),
            "-V" | "--version" => {
                // `build.rs`で調べたもの
                let version = concat!("adelie ", env!("ADELIE_VERSION"), "\n");
                return Ok(Action::Print(version.to_string()));
            }
            "-q" | "--quiet" => quiet = true,
            "-o" | "--output" => output = Some(remove_verbatim_prefix(&value()?).to_string()),
            "--emit" => {
                emit = Some(choose(
                    name,
                    &value()?,
                    &[("exe", Emit::Exe), ("dll", Emit::Dll), ("il", Emit::Il)],
                )?)
            }
            "--check" => is_check = true,
            "--lib" => is_library = true,
            "--cache" => is_cache = true,
            "--color" => {
                color = Some(choose(
                    name,
                    &value()?,
                    &[
                        ("auto", None),
                        ("always", Some(true)),
                        ("never", Some(false)),
                    ],
                )?)
            }
            STDIN if command == Some(Command::Fmt) => inputs.push(arg.clone()),
            // `adelie run -- a b`
            "--" if matches!(command, Some(Command::Run | Command::Test)) && inputs.is_empty() => {
                omits_file = true;
            }
            _ if name.starts_with('-') => {
                return Err(wrong_usage(format!("unknown option `{name}`")));
            }
            _ if command.is_none() => match Command::find(&arg) {
                Some(found) => command = Some(found),
                None if Path::new(&arg).extension().is_some() => {
                    return Err(wrong_usage(format!(
                        "no command is specified: to compile the program, use `adelie build {arg}`"
                    )));
                }
                None => {
                    return Err(wrong_usage(format!("unknown command `{arg}`")));
                }
            },
            _ if command == Some(Command::Lsp) => {
                return Err(wrong_usage(format!(
                    "unexpected argument `{arg}`: editors send the files to the language server"
                )));
            }
            _ if matches!(command, Some(Command::Add | Command::Update)) => {
                inputs.push(arg.clone());
            }
            _ if (inputs.is_empty() && !omits_file) || command == Some(Command::Fmt) => {
                inputs.push(remove_verbatim_prefix(&arg).to_string());
            }
            _ if command == Some(Command::Test) => {
                if filter.is_some() {
                    return Err(wrong_usage(format!(
                        "unexpected argument `{arg}`: only one filter can be specified"
                    )));
                }
                filter = Some(arg.clone());
            }
            _ if command == Some(Command::New) => {
                return Err(wrong_usage(format!(
                    "unexpected argument `{arg}`: only one directory can be specified"
                )));
            }
            _ if command == Some(Command::Explain) => {
                return Err(wrong_usage(format!(
                    "unexpected argument `{arg}`: only one error can be specified"
                )));
            }
            _ => {
                return Err(wrong_usage(format!(
                    "unexpected argument `{arg}`: only the first file of the program can be specified"
                )));
            }
        }
        if inline.is_some() {
            return Err(wrong_usage(format!("`{name}` does not take a value")));
        }
    }

    let command = command.ok_or(wrong_usage("no command is specified"))?;
    let has_output = matches!(command, Command::Build | Command::Run | Command::Doc);
    if output.is_some() && !has_output {
        return Err(wrong_usage(
            "`--output` can be used only with `build`, `run` and `doc`",
        ));
    }
    if is_check && command != Command::Fmt {
        return Err(wrong_usage("`--check` can be used only with `fmt`"));
    }
    if command != Command::Build && emit.is_some() {
        return Err(wrong_usage("`--emit` can be used only with `build`"));
    }
    if is_library && command != Command::New {
        return Err(wrong_usage("`--lib` can be used only with `new`"));
    }
    if is_cache && command != Command::Clean {
        return Err(wrong_usage("`--cache` can be used only with `clean`"));
    }
    let color = color.flatten().unwrap_or_else(use_color);
    if command == Command::New {
        let dir = inputs.pop().filter(|dir| !dir.is_empty());
        return Ok(Action::New(NewOptions {
            dir: dir.ok_or_else(|| {
                wrong_usage(
                    "no directory is specified: to use the current directory, write `adelie new .`",
                )
            })?,
            is_library,
            color,
            quiet,
        }));
    }
    if matches!(command, Command::Add | Command::Update) {
        let options = EditOptions {
            packages: inputs,
            color,
            quiet,
        };
        return match command {
            Command::Update => Ok(Action::Update(options)),
            _ if options.packages.is_empty() => Err(wrong_usage("no package is specified")),
            _ => Ok(Action::Add(options)),
        };
    }
    if command == Command::Lsp {
        return Ok(Action::Lsp);
    }
    if command == Command::Fetch {
        return Ok(Action::Fetch(FetchOptions {
            file: inputs.pop(),
            color,
            quiet,
        }));
    }
    if command == Command::Clean {
        let file = inputs.pop();
        if is_cache && file.is_some() {
            return Err(wrong_usage(
                "`--cache` deletes the files of all programs, so no file can be specified",
            ));
        }
        return Ok(Action::Clean(CleanOptions {
            file,
            is_cache,
            color,
            quiet,
        }));
    }
    if command == Command::Explain {
        let Some(code) = inputs.pop() else {
            return Ok(Action::Print(explain_all()));
        };
        let text = explain(&code).ok_or_else(|| {
            wrong_usage(format!(
                "there is no error `{code}`: use `adelie explain` to list all errors"
            ))
        })?;
        return Ok(Action::Print(text));
    }
    if inputs.is_empty() {
        inputs.push(find_main(color)?);
    }
    if command == Command::Fmt {
        let reads_stdin = inputs.iter().any(|input| input == STDIN);
        if reads_stdin && inputs.len() > 1 {
            return Err(wrong_usage("`-` cannot be used with other files"));
        }
        return Ok(Action::Format(FormatOptions {
            inputs: (!reads_stdin).then_some(inputs),
            is_check,
            color,
            quiet,
        }));
    }
    let input = inputs.swap_remove(0);
    if command == Command::Doc {
        return Ok(Action::Doc(DocOptions {
            input,
            output: output.map(PathBuf::from),
            color,
            quiet,
        }));
    }
    // `run`と`test`は、`dotnet`コマンドで実行する
    let emit = emit.unwrap_or(if command == Command::Build {
        Emit::Exe
    } else {
        Emit::Dll
    });
    Ok(Action::Compile(Options {
        command,
        output: match output {
            Some(output) => Some(il_path(&input, &output, emit)?),
            None => None,
        },
        input,
        emit,
        color,
        quiet,
        // `cargo run`のように、`--`で区切ることもできる
        args: args
            .enumerate()
            .filter(|(i, arg)| omits_file || !(*i == 0 && arg == "--"))
            .map(|(_, arg)| arg)
            .collect(),
        filter: filter.unwrap_or_default(),
    }))
}

/// Windowsの`\\?\C:\main.ad`のような書き方では、`/`で区切ったパスを使えないので、普通の書き方にする
fn remove_verbatim_prefix(path: &str) -> &str {
    let is_drive = |rest: &&str| cfg!(windows) && rest.as_bytes().get(1) == Some(&b':');
    path.strip_prefix(r"\\?\").filter(is_drive).unwrap_or(path)
}

/// 使い方の誤り
fn wrong_usage(message: impl Into<String>) -> Failure {
    Failure::new(Code::InvalidCommand, message)
}

fn utf8(arg: OsString) -> Result<String> {
    arg.into_string().map_err(|arg| {
        wrong_usage(format!(
            "the argument is not valid UTF-8: `{}`",
            arg.display()
        ))
    })
}

/// `choices`は、書き方と値の組
fn choose<T: Copy>(name: &str, value: &str, choices: &[(&str, T)]) -> Result<T> {
    choices
        .iter()
        .find(|(choice, _)| *choice == value)
        .map(|(_, choice)| *choice)
        .ok_or_else(|| {
            let choices = choices
                .iter()
                .map(|(choice, _)| format!("`{choice}`"))
                .collect::<Vec<_>>();
            wrong_usage(format!(
                "invalid value `{value}` for `{name}`: expected one of {}",
                choices.join(", ")
            ))
        })
}

/// `output`は、`--output`の値。ディレクトリの場合は、最初のファイルと同じ名前になる。
/// ファイルの場合は、拡張子を省略できる
fn il_path(input: &str, output: &str, emit: Emit) -> Result<PathBuf> {
    let path = Path::new(output);
    if output.ends_with(is_separator) || path.is_dir() {
        let default = Path::new(input).with_extension("il");
        return Ok(path.join(default.file_name().unwrap_or_default()));
    }
    let extensions: &[&str] = match emit {
        Emit::Exe => &[EXE_EXTENSION],
        Emit::Dll => &["dll"],
        Emit::Il => &["il"],
    };
    let mut extension = path
        .extension()
        .and_then(|ext| ext.to_str())
        .unwrap_or_default()
        .to_string();
    // Windowsでは、`app.EXE`と`app.exe`は同じファイルになる
    if cfg!(windows) {
        extension.make_ascii_lowercase();
    }
    let extension = extension.as_str();
    if extensions.contains(&extension) && !extension.is_empty() {
        return Ok(path.with_extension("il"));
    }
    if ["ad", "il", "dll", "exe"].contains(&extension) {
        let hint = if emit == Emit::Exe && ["il", "dll"].contains(&extension) {
            format!(" without `--emit {extension}`")
        } else {
            String::new()
        };
        return Err(wrong_usage(format!(
            "the output file cannot end with `.{extension}`{hint}: `{output}`"
        )));
    }
    // `my.app`の`.app`のように、拡張子ではない場合もある
    let name = path
        .file_name()
        .ok_or_else(|| wrong_usage(format!("invalid output file `{output}`")))?;
    Ok(path.with_file_name(format!("{}.il", name.display())))
}

/// `--color auto`の場合に、メッセージに色を付けるか
pub fn use_color() -> bool {
    env::var_os("NO_COLOR").is_none_or(|value| value.is_empty()) && io::stderr().is_terminal()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(args: &[&str]) -> Result<Action> {
        let find_main = |_| Err(super::wrong_usage("no file is specified"));
        super::parse(args.iter().map(OsString::from), find_main)
    }

    #[track_caller]
    fn options(args: &[&str]) -> Options {
        match parse(args) {
            Ok(Action::Compile(options)) => options,
            result => panic!("{result:?}"),
        }
    }

    #[test]
    fn commands() {
        assert_eq!(options(&["build", "main.ad"]).command, Command::Build);
        assert_eq!(options(&["check", "main.ad"]).command, Command::Check);
        assert_eq!(
            options(&["-q", "run", "main.ad"]),
            options(&["run", "-q", "main.ad"])
        );
        // コマンドの後ろは、ファイルの名前になる
        assert_eq!(options(&["run", "check"]).input, "check");
    }

    #[test]
    fn lsp() {
        assert_eq!(parse(&["lsp"]), Ok(Action::Lsp));
        assert!(parse(&["lsp", "main.ad"]).is_err());
        assert!(parse(&["lsp", "-o", "a"]).is_err());
    }

    #[test]
    fn test() {
        assert_eq!(options(&["test", "main.ad"]).filter, "");
        let filtered = options(&["test", "main.ad", "a::b", "-q"]);
        assert_eq!((filtered.filter.as_str(), filtered.quiet), ("a::b", true));
        assert!(parse(&["test", "main.ad", "a", "b"]).is_err());
        assert!(parse(&["test", "main.ad", "-o", "a"]).is_err());
        assert!(parse(&["test"]).is_err());
    }

    #[test]
    fn new() {
        let new = |args: &[&str]| match parse(args) {
            Ok(Action::New(options)) => (options.dir, options.is_library),
            result => panic!("{result:?}"),
        };
        assert_eq!(new(&["new", "a/b"]), ("a/b".to_string(), false));
        assert_eq!(new(&["new", "--lib", "."]), (".".to_string(), true));
        for wrong in [
            &["new"][..],
            &["new", ""],
            &["new", "--lib"],
            &["new", "a", "b"],
            &["new", "-a"],
            &["new", "--", "a"],
            &["new", "a", "-o", "b"],
            &["new", "a", "--lib=b"],
            &["build", "main.ad", "--lib"],
        ] {
            assert!(parse(wrong).is_err(), "{wrong:?}");
        }
    }

    #[test]
    fn omitted_file() {
        let parse = |args: &[&str]| {
            super::parse(
                args.iter().map(OsString::from),
                |_| Ok("a/b.ad".to_string()),
            )
        };
        let options = |args: &[&str]| match parse(args) {
            Ok(Action::Compile(options)) => options,
            result => panic!("{result:?}"),
        };
        let built = options(&["build"]);
        assert_eq!(built.input, "a/b.ad");
        assert_eq!(built.output, None);
        assert_eq!(options(&["run", "--", "-q", "--"]).args, ["-q", "--"]);
        assert_eq!(options(&["test", "--", "c", "-q"]).filter, "c");
        for wrong in [
            ["test", "--", "c", "d"],
            ["build", "--", "c", ""],
            ["fmt", "--", "", ""],
        ] {
            assert!(parse(&wrong).is_err(), "{wrong:?}");
        }
        for (args, expect) in [
            (&["fetch"][..], None),
            (&["fetch", "a/b.ad"], Some("a/b.ad")),
        ] {
            let Ok(Action::Fetch(options)) = parse(args) else {
                panic!("{args:?}");
            };
            assert_eq!(options.file.as_deref(), expect);
        }
        for (args, expect) in [
            (&["add", "A.B@1.0", "c", "-q"][..], &["A.B@1.0", "c"][..]),
            (&["update", "-q"], &[]),
        ] {
            let Ok(Action::Add(options) | Action::Update(options)) = parse(args) else {
                panic!("{args:?}");
            };
            assert_eq!(options.packages, expect);
            assert!(options.quiet);
        }
        assert!(parse(&["add"]).is_err());
        assert!(parse(&["add", "--", "a"]).is_err());
        assert!(parse(&["update", "-o", "a"]).is_err());
        assert!(parse(&["fetch", "a.ad", "b.ad"]).is_err());
        assert!(parse(&["fetch", "-o", "a"]).is_err());
    }

    #[test]
    fn format() {
        let format = |args: &[&str]| match parse(args) {
            Ok(Action::Format(options)) => (options.inputs, options.is_check),
            result => panic!("{result:?}"),
        };
        let files = |files: &[&str]| Some(files.iter().map(|file| file.to_string()).collect());
        assert_eq!(format(&["fmt", "a.ad"]), (files(&["a.ad"]), false));
        assert_eq!(
            format(&["fmt", "a.ad", "--check", "b.ad"]),
            (files(&["a.ad", "b.ad"]), true)
        );
        assert_eq!(format(&["fmt", "-"]), (None, false));
        assert_eq!(format(&["fmt", "--check", "-"]), (None, true));
        for wrong in [
            ["fmt", "--check", ""],
            ["fmt", "-", "a.ad"],
            ["fmt", "a.ad", "-"],
            ["fmt", "a.ad", "--output=b"],
            ["fmt", "a.ad", "--emit=il"],
            ["fmt", "a.ad", "--check=a"],
            ["check", "a.ad", "--check"],
            ["check", "-", ""],
        ] {
            let args = wrong.iter().copied().filter(|arg| !arg.is_empty());
            assert!(parse(&args.collect::<Vec<_>>()).is_err(), "{wrong:?}");
        }
    }

    #[test]
    fn doc() {
        let doc = |args: &[&str]| match parse(args) {
            Ok(Action::Doc(options)) => options,
            result => panic!("{result:?}"),
        };
        assert_eq!(doc(&["doc", "main.ad"]).output, None);
        assert_eq!(
            doc(&["doc", "main.ad", "-o", "a/b"]).output,
            Some(PathBuf::from("a/b"))
        );
        assert!(parse(&["doc"]).is_err());
        assert!(parse(&["doc", "main.ad", "--emit", "il"]).is_err());
    }

    #[test]
    fn clean() {
        for (args, file, is_cache) in [
            (&["clean"][..], None, false),
            (&["clean", "a.ad", "-q"], Some("a.ad"), false),
            (&["clean", "--cache"], None, true),
        ] {
            let Ok(Action::Clean(options)) = parse(args) else {
                panic!("{args:?}");
            };
            assert_eq!(
                (options.file.as_deref(), options.is_cache),
                (file, is_cache)
            );
        }
        for wrong in [
            &["clean", "a.ad", "b.ad"][..],
            &["clean", "a.ad", "--cache"],
            &["clean", "-o", "a"],
            &["clean", "--emit", "il"],
            &["build", "a.ad", "--cache"],
        ] {
            assert!(parse(wrong).is_err(), "{wrong:?}");
        }
    }

    #[test]
    fn program_args() {
        assert_eq!(
            options(&["run", "-q", "main.ad", "-q", "--help", "x"]).args,
            ["-q", "--help", "x"]
        );
        assert_eq!(
            options(&["run", "main.ad", "--", "a", "--"]).args,
            ["a", "--"]
        );
        assert!(options(&["run", "main.ad"]).args.is_empty());
    }

    #[test]
    fn output() {
        let check = |args: &[&str], expect: &str| {
            let args = [&["build", "a/main.ad"], args].concat();
            assert_eq!(options(&args).output, Some(PathBuf::from(expect)));
        };
        check(&["-o", "b/app"], "b/app.il");
        check(&["--emit=dll", "-o", "b/app.dll"], "b/app.il");
        check(&["--output=my.app"], "my.app.il");
        check(&["--emit=dll", "--output=my.app.dll"], "my.app.il");
        check(&["-o", "missing/"], "missing/main.il");
        check(&["-o", "src"], "src/main.il");
        check(&["--emit", "il", "-o", "app"], "app.il");
        check(&["--emit", "il", "-o", "app.il"], "app.il");
        if cfg!(windows) {
            check(&["-o", "app.exe"], "app.il");
            check(&["-o", "app.EXE"], "app.il");
            check(&["--emit=dll", "-o", "app.Dll"], "app.il");
            check(&["-o", r"\\?\C:\a\app.exe"], r"C:\a\app.il");
            assert!(parse(&["build", "main.ad", "-o", "app.DLL"]).is_err());
            let input = |path| options(&["build", path]).input;
            assert_eq!(input(r"\\?\C:\a\main.ad"), r"C:\a\main.ad");
            assert_eq!(input(r"\\?\UNC\a\main.ad"), r"\\?\UNC\a\main.ad");
        }
    }

    #[test]
    fn emit() {
        assert_eq!(options(&["build", "main.ad"]).emit, Emit::Exe);
        assert_eq!(options(&["build", "--emit=dll", "main.ad"]).emit, Emit::Dll);
        assert_eq!(options(&["run", "main.ad"]).emit, Emit::Dll);
    }

    #[test]
    fn wrong_usage() {
        let check =
            |args: &[&str], expect: &str| assert_eq!(parse(args), Err(super::wrong_usage(expect)));
        check(&[], "no command is specified");
        check(&["-q"], "no command is specified");
        check(
            &["main.ad"],
            "no command is specified: to compile the program, use `adelie build main.ad`",
        );
        check(&["biuld", "main.ad"], "unknown command `biuld`");
        check(&["build"], "no file is specified");
        check(
            &["build", "main.ad", "sub.ad"],
            "unexpected argument `sub.ad`: only the first file of the program can be specified",
        );
        check(&["build", "main.ad", "-x"], "unknown option `-x`");
        check(&["build", "main.ad", "--foo=1"], "unknown option `--foo`");
        check(&["build", "main.ad", "-o"], "`-o` requires a value");
        check(
            &["build", "main.ad", "--quiet=1"],
            "`--quiet` does not take a value",
        );
        check(
            &["build", "main.ad", "--color", "red"],
            "invalid value `red` for `--color`: expected one of `auto`, `always`, `never`",
        );
        check(
            &["build", "main.ad", "-o", "app.ad"],
            "the output file cannot end with `.ad`: `app.ad`",
        );
        check(
            &["build", "main.ad", "-o", "app.il"],
            "the output file cannot end with `.il` without `--emit il`: `app.il`",
        );
        check(
            &["build", "main.ad", "-o", "app.dll"],
            "the output file cannot end with `.dll` without `--emit dll`: `app.dll`",
        );
        check(&["build", "main.ad", "-o", ""], "invalid output file ``");
        check(
            &["build", "main.ad", "--emit=il", "-o", "app.dll"],
            "the output file cannot end with `.dll`: `app.dll`",
        );
        check(
            &["build", "main.ad", "--emit=dll", "-o", "app.exe"],
            "the output file cannot end with `.exe`: `app.exe`",
        );
        check(
            &["run", "--emit", "dll", "main.ad"],
            "`--emit` can be used only with `build`",
        );
        check(
            &["check", "main.ad", "-o", "app.dll"],
            "`--output` can be used only with `build`, `run` and `doc`",
        );
    }
}
