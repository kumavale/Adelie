mod analysis;
mod cli;
mod codegen;
mod doc;
mod dotnet;
mod embed;
mod error;
mod formatter;
mod network;
mod output;
mod package;
mod program;
mod snippet;
mod source;
mod standard;
mod syntax;
mod testing;
mod utils;

use crate::analysis::unused::check_unused;
use crate::cli::{
    Action, CleanOptions, Command, DocOptions, EditOptions, Emit, FetchOptions, FormatOptions,
    NewOptions, Options,
};
use crate::codegen::il::Il;
use crate::codegen::item::{dependencies, gen_program};
use crate::dotnet::{Dependencies, TempDir, assembly};
use crate::error::{
    Code, Errors, Failure, FatalError, count_noun, print_explain, print_line, print_summary,
    printable,
};
use crate::formatter::files;
use crate::output::{DocOutput, Output};
use crate::package::asset::AssetKind;
use crate::package::edit::Change;
use crate::package::installed;
use crate::package::layout::{Layout, has_manifest};
use crate::package::lock::LockedPackage;
use crate::package::manifest::{MANIFEST, Manifest};
use crate::package::workspace::Workspace;
use crate::package::{create, edit, fetch, licenses};
use crate::syntax::parser::Parser;
use crate::testing::TestFn;
use std::cell::RefCell;
use std::env;
use std::io::{Write, stdout};
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::{Path, PathBuf};
use std::process::exit;
use std::rc::Rc;

/// コンパイルできなかった場合の終了コード
const FAILURE: i32 = 1;
/// 引数に誤りがあった場合の終了コード
const WRONG_USAGE: i32 = 2;

/// 構文木や型を再帰で処理するので、`parser::MAX_DEPTH`まで入れ子にしても、あふれない大きさにする。
/// 使った分だけ、メモリが割り当てられる
const STACK_SIZE: usize = 128 * 1024 * 1024;

fn main() {
    let thread = std::thread::Builder::new()
        .name("main".to_string())
        .stack_size(STACK_SIZE)
        .spawn(run)
        .expect("failed to create a thread");
    if let Err(payload) = thread.join() {
        resume_unwind(payload);
    }
}

fn run() {
    let options = match cli::parse(env::args_os().skip(1), find_main) {
        Ok(Action::Compile(options)) => options,
        Ok(Action::New(options)) => {
            return new(&options).unwrap_or_else(|failure| exit_with(&failure, options.color));
        }
        Ok(Action::Doc(options)) => {
            return document(&options).unwrap_or_else(|failure| exit_with(&failure, options.color));
        }
        Ok(Action::Clean(options)) => {
            return clean(&options).unwrap_or_else(|failure| exit_with(&failure, options.color));
        }
        Ok(Action::Fetch(options)) => {
            return fetch(&options).unwrap_or_else(|failure| exit_with(&failure, options.color));
        }
        Ok(Action::Add(options)) => {
            return edit(Command::Add, &options)
                .unwrap_or_else(|failure| exit_with(&failure, options.color));
        }
        Ok(Action::Update(options)) => {
            return edit(Command::Update, &options)
                .unwrap_or_else(|failure| exit_with(&failure, options.color));
        }
        Ok(Action::Format(options)) => {
            let is_formatted =
                format(&options).unwrap_or_else(|failure| exit_with(&failure, options.color));
            if !is_formatted {
                exit(FAILURE);
            }
            return;
        }
        // `print!`は、表示できない場合に、異常終了する
        Ok(Action::Print(text)) => return drop(stdout().write_all(text.as_bytes())),
        Err(failure) => wrong_usage(&failure, cli::use_color()),
    };
    let compiled = compile(&options).unwrap_or_else(|failure| exit_with(&failure, options.color));
    let status = match compiled {
        Compiled::Done(status) => status,
        Compiled::ToRun(il_path) => dotnet::run(&il_path, &options.args)
            .unwrap_or_else(|failure| exit_with(&failure, options.color)),
    };
    if status != 0 {
        exit(status);
    }
}

fn wrong_usage(failure: &Failure, color: bool) -> ! {
    failure.print(color);
    print_line("\nfor more information, try `adelie --help`");
    exit(WRONG_USAGE);
}

fn exit_with(failure: &Failure, color: bool) -> ! {
    failure.print(color);
    print_explain(failure.code);
    exit(FAILURE);
}

/// ファイルを指定しない場合に使う、現在のディレクトリの`adelie.toml`のプログラムの、最初のファイル
fn find_main(color: bool) -> Result<String, Failure> {
    let errors = RefCell::new(Errors::new());
    let manifest = Manifest::load("", &errors)?;
    report_errors(&errors, color);
    let main = manifest.ok_or_else(no_file)?.main_path();
    Ok(main.unwrap_or_else(|failure| exit_with(&failure, color)))
}

fn no_file() -> Failure {
    Failure::new(
        Code::InvalidCommand,
        format!("no file is specified, and `{MANIFEST}` is not found in the current directory"),
    )
}

/// 新しいプログラムかライブラリの、最初のファイルを作る
fn new(options: &NewOptions) -> Result<(), Failure> {
    create::create(&options.dir, options.is_library)?;
    if !options.quiet {
        print_progress("Created", &options.dir);
    }
    Ok(())
}

/// コンパイラが出力したものを削除する
fn clean(options: &CleanOptions) -> Result<(), Failure> {
    let removed = if let Some(file) = &options.file {
        match Layout::find(file)?.project {
            Some(project) => output::clean_target(&project)?,
            None => output::clean_cache(Some(file))?,
        }
    } else if options.is_cache {
        output::clean_cache(None)?
    } else if has_manifest("")? {
        output::clean_target("")?
    } else {
        wrong_usage(&no_file(), options.color);
    };
    if let Some(path) = removed.filter(|_| !options.quiet) {
        print_progress("Removed", &path.display().to_string());
    }
    Ok(())
}

/// `adelie.toml`に書いたパッケージを取得する
fn fetch(options: &FetchOptions) -> Result<(), Failure> {
    let FetchOptions { file, color, quiet } = options;
    let dir = match file {
        Some(file) => match Layout::find(file)?.project {
            Some(project) => project,
            None => source::parent_dir(file).to_string(),
        },
        None => String::new(),
    };
    let errors = RefCell::new(Errors::new());
    let manifest = Manifest::load(&dir, &errors)?;
    report_errors(&errors, *color);
    let manifest = manifest
        .ok_or_else(|| Failure::new(Code::FileAccess, format!("`{dir}{MANIFEST}` is not found")))?;
    fetch_packages(&manifest, &errors, *color, *quiet)?;
    Ok(())
}

/// `manifest`のパッケージと、そこに書いたライブラリが使うパッケージを取得して、結果を表示する。
/// `errors`のエラーと警告も表示する
fn fetch_packages(
    manifest: &Manifest,
    errors: &RefCell<Errors>,
    color: bool,
    quiet: bool,
) -> Result<Vec<LockedPackage>, Failure> {
    if !quiet {
        print_progress("Fetching", &manifest.file.path);
    }
    let workspace = Workspace::load(Some(manifest), errors);
    let packages = if errors.borrow().any_deny() {
        vec![]
    } else {
        fetch::fetch(&manifest.dir, &workspace.packages, errors)?
    };
    report_errors_of(errors, "could not get the packages", color);
    for package in packages.iter().filter(|_| !quiet) {
        let license = package.license.as_deref().unwrap_or("unknown license");
        let line = format!("{} {} ({license})", package.name, package.version);
        print_status("Fetched", &line);
    }
    Ok(packages)
}

/// `add`と`update`。現在のディレクトリの`adelie.toml`を書き換えて、パッケージを取得する。
/// 取得できない場合は、`adelie.toml`を変えない
fn edit(command: Command, options: &EditOptions) -> Result<(), Failure> {
    let EditOptions {
        packages,
        color,
        quiet,
    } = options;
    let errors = RefCell::new(Errors::new());
    let manifest = Manifest::load("", &errors)?;
    report_errors(&errors, *color);
    let (manifest, mut changes) = if command == Command::Update {
        let manifest = manifest
            .ok_or_else(|| Failure::new(Code::FileAccess, format!("`{MANIFEST}` is not found")))?;
        let changes = edit::update(&manifest, packages)?;
        (manifest, changes)
    } else {
        let manifest = match manifest {
            Some(manifest) => manifest,
            None => Manifest::create()?,
        };
        let changes = edit::add(&manifest, packages)?;
        (manifest, changes)
    };
    for change in changes.iter().filter(|_| !quiet) {
        let Change { name, old, new } = change;
        match old {
            None => print_status("Adding", &format!("{name} {new}")),
            Some(_) if change.is_same() => print_status("Keeping", &format!("{name} {new}")),
            Some(old) => print_status("Updating", &format!("{name} {old} -> {new}")),
        }
    }
    let Some(edited) = edit::apply(&manifest, &changes, &errors) else {
        report_errors(&errors, *color);
        return Err(Failure::new(
            Code::InvalidManifest,
            format!("could not edit `{MANIFEST}`"),
        ));
    };
    let fetched = fetch_packages(&edited, &errors, *color, *quiet)?;
    edit::use_actual_names(&mut changes, &fetched);
    edit::apply(&manifest, &changes, &errors)
        .unwrap_or(edited)
        .save()
}

/// `compile`の結果
enum Compiled {
    /// 終了コード
    Done(i32),
    /// これから実行するプログラムの、`.il`のパス。コンパイルに使ったメモリを、実行する前に解放する
    ToRun(PathBuf),
}

/// プログラムのエラーは、表示して終了する。それ以外の理由で失敗した場合は、その理由を返す
fn compile(options: &Options) -> Result<Compiled, Failure> {
    let input = &options.input;
    if !options.quiet {
        print_progress(
            if options.command == Command::Check {
                "Checking"
            } else {
                "Compiling"
            },
            input,
        );
    }

    // コンパイル: Adelie to il
    let errors = Rc::new(RefCell::new(Errors::new()));
    let source = source::load(input, &errors).map_err(|e| Failure::file(input, &e))?;

    // ファイルの読み込みと、字句解析の段階のエラーを表示
    report_errors(&errors, options.color);

    let layout = Layout::find(input)?;
    let manifest = match &layout.project {
        Some(project) => Manifest::load(project, &errors)?,
        None => None,
    };
    let workspace = Workspace::load(manifest.as_ref(), &errors);
    report_errors(&errors, options.color);
    let packages = installed::load(layout.dir(), &workspace.packages, &errors)?;
    let library_sources = workspace.load_sources(&errors)?;
    report_errors(&errors, options.color);

    let std_source = source::load_std(&errors);

    let mut parser = Parser::new(&layout, &source, &std_source, Rc::clone(&errors));
    parser.use_libraries(&workspace, &library_sources);
    let package_files = |kind| packages.iter().flat_map(move |package| package.files(kind));
    parser.use_packages(package_files(AssetKind::Assembly).collect());
    match options.command {
        Command::Test => parser.include_tests(),
        Command::Check => parser.allow_library(),
        _ => (),
    }
    let output = Output::find(options, &layout)?;
    let il_path = &output.il_path;
    let name = il_path.file_stem().unwrap_or_default().to_string_lossy();
    let program =
        catch_unwind(AssertUnwindSafe(|| parser.gen_ast(&name))).unwrap_or_else(|payload| {
            if payload.is::<FatalError>() {
                report_errors(&errors, options.color);
            }
            resume_unwind(payload)
        });

    // パース段階のエラーを表示
    report_errors(&program.errors, options.color);
    program.linked().map_err(Failure::clone)?;

    // il生成
    let il = gen_program(&program);

    // il生成段階のエラーを表示
    report_errors(&program.errors, options.color);
    check_unused(&program);
    report_errors(&program.errors, options.color);
    if options.command == Command::Check {
        return Ok(Compiled::Done(0));
    }

    // ファイルに出力
    let mut dependencies = dependencies(&program, &il);
    dependencies.natives = package_files(AssetKind::Native).collect();
    // 配布するためのものを出力する場合
    if options.command == Command::Build && !packages.is_empty() {
        dependencies.licenses = Some(licenses::to_text(&packages)?);
    }
    if let Some(tests) = &program.tests {
        return test(options, &il, il_path, &dependencies, tests).map(Compiled::Done);
    }
    let mut emit = options.emit;
    let mut template = PathBuf::new();
    if emit == Emit::Exe {
        match assembly::find_apphost() {
            Ok(path) => template = path,
            Err(reason) => {
                let message = format!(
                    "the executable file cannot be created, as {reason}\nthe files to run with the `dotnet` command are created instead"
                );
                Failure::new(Code::MissingTool, message).print_warning(options.color);
                emit = Emit::Dll;
            }
        }
    }
    output.create_dir()?;
    dotnet::prepare(input, il_path, emit, &dependencies)?;
    let created = match emit {
        Emit::Exe => {
            let ilasm = dotnet::find_ilasm()?;
            dotnet::write_executable(&il, il_path, &ilasm, &template, &dependencies)?
        }
        Emit::Dll => dotnet::write_dll(&il, il_path, &dotnet::find_ilasm()?, &dependencies)?,
        Emit::Il => dotnet::write_il(&il, il_path)?,
    };
    if options.command == Command::Run {
        return Ok(Compiled::ToRun(output.il_path));
    }
    if !options.quiet {
        print_progress("Created", &created.display().to_string());
    }
    Ok(Compiled::Done(0))
}

/// `tests`を実行して、終了コードを返す。プログラムは、一時的なディレクトリに出力する
fn test(
    options: &Options,
    il: &Il,
    il_path: &Path,
    dependencies: &Dependencies,
    tests: &[TestFn],
) -> Result<i32, Failure> {
    if tests.is_empty() {
        let message = format!("no function in `{}` has `#[test]`", options.input);
        Failure::new(Code::NoTests, message).print_warning(options.color);
    }
    let dir = TempDir::new(&env::temp_dir())?;
    let il_path = &dir.path().join(il_path.file_name().unwrap_or_default());
    dotnet::prepare(&options.input, il_path, Emit::Dll, dependencies)?;
    dotnet::write_dll(il, il_path, &dotnet::find_ilasm()?, dependencies)?;
    let is_passed = testing::run(il_path, tests, &options.filter, options.color)?;
    Ok(if is_passed { 0 } else { FAILURE })
}

/// ファイルを整形する。`--check`では、整形してあるかを返す
fn format(options: &FormatOptions) -> Result<bool, Failure> {
    let color = options.color;
    let errors = Rc::new(RefCell::new(Errors::new()));
    let Some(inputs) = &options.inputs else {
        let texts = files::format_stdin(&errors)?;
        report_errors(&errors, color);
        let Some((old, new)) = texts else {
            return Ok(false);
        };
        if options.is_check {
            return Ok(old == new);
        }
        let result = stdout().write_all(new.as_bytes());
        return result
            .map(|()| true)
            .map_err(|e| Failure::file("the standard output", &e));
    };
    if !options.quiet {
        for input in inputs {
            print_progress("Formatting", input);
        }
    }
    let sources = files::load(inputs, &errors)?;
    report_errors(&errors, color);
    let changes = files::find_changes(&sources)?;
    if !options.is_check {
        changes.iter().try_for_each(|change| change.write())?;
        return Ok(true);
    }
    changes.iter().for_each(|change| change.report(&errors));
    errors.borrow().display(color);
    if let count @ 1.. = changes.len() {
        let files = if count == 1 { "file is" } else { "files are" };
        let message = format!("{count} {files} not formatted: use `adelie fmt` to format");
        print_summary(&message, Code::NotFormatted, color);
    }
    Ok(changes.is_empty())
}

/// `pub`の付いた項目のドキュメントを、ディレクトリに書き込む
fn document(options: &DocOptions) -> Result<(), Failure> {
    let DocOptions {
        input,
        color,
        quiet,
        ..
    } = options;
    if !quiet {
        print_progress("Documenting", input);
    }
    let errors = Rc::new(RefCell::new(Errors::new()));
    let source = source::load(input, &errors).map_err(|e| Failure::file(input, &e))?;
    report_errors(&errors, *color);
    let layout = Layout::find(input)?;
    let pages = doc::generate(&source, &layout, &errors);
    report_errors(&errors, *color);
    let output = DocOutput::find(options, &layout);
    doc::write(&pages, &output)?;
    if !quiet {
        print_progress("Created", &output.dir.display().to_string());
    }
    Ok(())
}

fn print_progress(action: &str, input: &str) {
    print_status(action, &format!("'{input}'"));
}

fn print_status(action: &str, text: &str) {
    print_line(&format!("{action:>10} {}", printable(text)));
}

/// 溜まっているエラーと警告を表示する。エラーがあれば終了する
fn report_errors(errors: &RefCell<Errors>, color: bool) {
    report_errors_of(errors, "could not compile", color);
}

/// `failed`は、エラーがある場合に、何ができなかったか
fn report_errors_of(errors: &RefCell<Errors>, failed: &str, color: bool) {
    let errors = errors.borrow();
    errors.display(color);
    if let Some(code) = errors.first_code() {
        let count = count_noun(errors.err_count(), "previous error");
        print_summary(&format!("{failed} due to {count}"), code, color);
        exit(FAILURE);
    }
}
