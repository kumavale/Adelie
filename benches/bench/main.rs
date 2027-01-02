//! コンパイラと、コンパイルしたプログラムの速さを測る。
//!
//! - `cargo bench`: 今のソースの速さ
//! - `cargo bench -- --base main`: 今のソースの速さを、コミット`main`と比べる
//! - `cargo bench -- check loops`: 名前に`check`か`loops`を含むものだけを測る
//! - `cargo bench -- --seconds 30`: 小さい違いも見分けられるように、時間をかけて測る
//!
//! `cargo test`では、それぞれを1回だけ動かして、正しく終わることだけを確かめる

mod base;
mod samples;

use samples::{Samples, show_time};
use std::env::consts::EXE_EXTENSION;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode, Stdio};
use std::sync::Mutex;
use std::time::Instant;
use std::{array, env, fs, thread};

const ROOT: &str = env!("CARGO_MANIFEST_DIR");

type Result<T> = std::result::Result<T, String>;

/// コマンドラインの引数
struct Options {
    /// `cargo bench`で起動したか。違う場合は、1回だけ動かす
    is_bench: bool,
    /// 比べるコミット
    base: Option<String>,
    /// 空の場合は、全てを測る
    filters: Vec<String>,
    /// 1つのものを測る時間の目安
    seconds: f64,
}

/// 作るプログラムの大きさ
struct Size {
    modules: usize,
    statements: usize,
    structs: usize,
}

/// 測るもの
struct Benchmark {
    name: String,
    kind: Kind,
}

enum Kind {
    /// コンパイラを、この引数で起動する時間
    Compiler(Vec<String>),
    /// このファイルをコンパイルした、プログラムの時間
    Program(PathBuf),
}

/// 比べるコンパイラ
struct Compiler {
    path: PathBuf,
    /// コンパイルしたものを置くディレクトリ
    output: PathBuf,
}

fn main() -> ExitCode {
    match parse_args().and_then(|options| run(&options)) {
        Ok(()) => ExitCode::SUCCESS,
        Err(message) => {
            eprintln!("error: {message}");
            ExitCode::FAILURE
        }
    }
}

fn parse_args() -> Result<Options> {
    let mut options = Options {
        is_bench: env::args().any(|arg| arg == "--bench"),
        base: None,
        filters: vec![],
        seconds: 3.0,
    };
    let mut args = env::args().skip(1);
    while let Some(arg) = args.next() {
        match &*arg {
            "--bench" => {}
            "--base" => options.base = Some(args.next().ok_or("`--base` requires a commit")?),
            "--seconds" => {
                let seconds = args.next().and_then(|seconds| seconds.parse::<f64>().ok());
                let seconds = seconds.filter(|seconds| seconds.is_finite());
                options.seconds = seconds.ok_or("`--seconds` requires a number")?;
            }
            _ if !arg.starts_with('-') => options.filters.push(arg),
            // `cargo test -- --nocapture`などは、他のテストのためのもの
            _ if !options.is_bench => {}
            _ => return Err(format!("unknown option `{arg}`")),
        }
    }
    Ok(options)
}

fn run(options: &Options) -> Result<()> {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("bench");
    // 1回だけ動かす場合は、大きくする必要がない
    let size = if options.is_bench {
        Size {
            modules: 15,
            statements: 200,
            structs: 100,
        }
    } else {
        Size {
            modules: 2,
            statements: 2,
            structs: 2,
        }
    };
    let mut benchmarks = benchmarks(&dir, &size)?;
    benchmarks.retain(|benchmark| {
        let mut filters = options.filters.iter();
        options.filters.is_empty() || filters.any(|filter| benchmark.name.contains(filter))
    });
    if options.is_bench && benchmarks.is_empty() {
        return Err("no benchmark has such a name".to_string());
    }
    let current = Compiler {
        path: env!("CARGO_BIN_EXE_adelie").into(),
        output: dir.join("current"),
    };
    if !options.is_bench {
        return run_once(&benchmarks, &current);
    }
    let Some(base) = &options.base else {
        println!("{:<24}{:>10}{:>10}", "", "median", "fastest");
        for benchmark in &benchmarks {
            print_name(&benchmark.name);
            let mut command = current.prepare(benchmark)?;
            let [samples] = measure([&mut command], options.seconds)?;
            let (median, fastest) = (samples.median(), samples.fastest());
            println!("{:>10}{:>10}", show_time(median), show_time(fastest));
        }
        return Ok(());
    };
    let base = Compiler {
        path: base::build(base, &dir)?,
        output: dir.join("base"),
    };
    println!(
        "{:<24}{:>10}{:>10}{:>9}{:>20}",
        "", "base", "current", "change", "range"
    );
    for benchmark in &benchmarks {
        print_name(&benchmark.name);
        compare(benchmark, &base, &current, options.seconds)?;
    }
    Ok(())
}

/// 測るものの一覧。コンパイルの速さは、大きいプログラムを`dir`に作って測る
fn benchmarks(dir: &Path, size: &Size) -> Result<Vec<Benchmark>> {
    let file = |path: &str| to_string(&Path::new(ROOT).join("benches").join(path));
    let sources = dir.join("sources");
    let [hello, dotnet, module] = ["programs/hello.ad", "dotnet.ad", "module.ad"].map(file);
    let modules = create_modules(&sources.join("modules"), &module, size.modules)?;
    let function = create_function(&sources.join("function"), size.statements)?;
    let derive = create_derive(&sources.join("derive"), size.structs)?;
    let compiler = |name: &str, args: &[&str], file: &str| Benchmark {
        name: name.to_string(),
        kind: Kind::Compiler(
            args.iter()
                .chain([&file])
                .map(|arg| arg.to_string())
                .collect(),
        ),
    };
    let mut benchmarks = vec![
        // ほとんどは、標準ライブラリを調べる時間
        compiler("check hello", &["check"], &hello),
        compiler("check modules", &["check"], &modules),
        compiler("check long function", &["check"], &function),
        compiler("check derive", &["check"], &derive),
        compiler("check .NET libraries", &["check"], &dotnet),
        compiler("build IL", &["build", "--emit", "il"], &modules),
        compiler("build exe", &["build"], &modules),
        compiler("fmt", &["fmt", "--check"], &modules),
    ];
    let programs = Path::new(ROOT).join("benches/programs");
    let entries =
        fs::read_dir(&programs).and_then(|entries| entries.collect::<io::Result<Vec<_>>>());
    let entries = entries.map_err(|e| format!("{}: {e}", programs.display()))?;
    let mut paths = entries.iter().map(|entry| entry.path()).collect::<Vec<_>>();
    paths.retain(|path| path.extension().is_some_and(|extension| extension == "ad"));
    paths.sort();
    benchmarks.extend(paths.into_iter().map(|path| Benchmark {
        name: format!("run {}", path.file_stem().unwrap_or_default().display()),
        kind: Kind::Program(path),
    }));
    Ok(benchmarks)
}

/// `module`を`count`個並べたプログラム
fn create_modules(dir: &Path, module: &str, count: usize) -> Result<String> {
    let text = fs::read_to_string(module).map_err(|e| format!("{module}: {e}"))?;
    for i in 0..count {
        write(&dir.join(format!("m{i}.ad")), &text)?;
    }
    let declarations = (0..count)
        .map(|i| format!("mod m{i};\n"))
        .collect::<String>();
    let calls = (0..count).map(|i| format!("    m{i}::run({i}).unwrap();\n"));
    let calls = calls.collect::<String>();
    let main = dir.join("main.ad");
    write(&main, &format!("{declarations}\nfn main() {{\n{calls}}}\n"))?;
    Ok(to_string(&main))
}

/// 長い関数が1つあるプログラム。1回の繰り返しは6行
fn create_function(dir: &Path, count: usize) -> Result<String> {
    let statements = (0..count).map(|i| {
        format!(
            "    let v{i} = Vec::from([{i}, sum, 3]);
    for x in &v{i} {{
        if *x % 2 == 0 {{ sum += *x; }} else {{ continue; }}
    }}
    sum += match v{i}.first() {{ Some(x) if x > {i} => x, Some(_) => 1, None => 0 }};
"
        )
    });
    let statements = statements.collect::<String>();
    let main = dir.join("main.ad");
    write(
        &main,
        &format!("fn main() {{\n    let mut sum = 0;\n{statements}    println!(sum);\n}}\n"),
    )?;
    Ok(to_string(&main))
}

/// 多くのトレイトを実装した型を、`count`個並べたプログラム
fn create_derive(dir: &Path, count: usize) -> Result<String> {
    let structs = (0..count).map(|i| {
        format!(
            "#[derive(Clone, Copy, Debug, Default, Eq, Hash, Ord)]
struct S{i} {{ a: i32, b: i64, c: bool }}

"
        )
    });
    let structs = structs.collect::<String>();
    let uses = (0..count).map(|i| {
        format!(
            "    let s = S{i} {{ a: {i}, b: 1, c: true }};
    println!(s == s.clone() && s > S{i}::default());
"
        )
    });
    let uses = uses.collect::<String>();
    let main = dir.join("main.ad");
    write(&main, &format!("{structs}fn main() {{\n{uses}}}\n"))?;
    Ok(to_string(&main))
}

impl Compiler {
    /// 測るコマンド
    fn prepare(&self, benchmark: &Benchmark) -> Result<Command> {
        match &benchmark.kind {
            Kind::Compiler(args) => {
                let mut compiler = Command::new(&self.path);
                compiler.args(args);
                if args[0] == "build" {
                    let output = self.output.join(benchmark.name.replace(' ', "-"));
                    // 最後に区切り文字を付けて、ディレクトリであることを示す
                    compiler.arg("--output").arg(output.join(""));
                }
                Ok(compiler)
            }
            Kind::Program(path) => Ok(Command::new(self.build(path)?)),
        }
    }

    /// `file`をコンパイルした、実行ファイル
    fn build(&self, file: &Path) -> Result<PathBuf> {
        let mut compiler = Command::new(&self.path);
        compiler.args(["build", "--emit", "exe"]).arg(file);
        time(compiler.arg("--output").arg(self.output.join("")))?;
        let name = file.file_stem().unwrap_or_default();
        Ok(self.output.join(name).with_extension(EXE_EXTENSION))
    }

    /// `file`をコンパイルした、実行ファイルの内容。標準ライブラリと、.NETの設定も入っている
    fn program_of(&self, file: &Path) -> Result<Vec<u8>> {
        let program = self.build(file)?;
        fs::read(&program).map_err(|e| format!("{}: {e}", program.display()))
    }
}

/// それぞれを1回だけ動かす
fn run_once(benchmarks: &[Benchmark], compiler: &Compiler) -> Result<()> {
    let waiting = Mutex::new(benchmarks.iter());
    let threads = thread::available_parallelism().map_or(2, |count| count.get() / 2 + 1);
    let run = || -> Result<()> {
        loop {
            let Some(benchmark) = waiting.lock().unwrap().next() else {
                return Ok(());
            };
            time(&mut compiler.prepare(benchmark)?)
                .map_err(|e| format!("{}: {e}", benchmark.name))?;
        }
    };
    thread::scope(|scope| {
        let threads = (0..threads).map(|_| scope.spawn(run)).collect::<Vec<_>>();
        let results = threads.into_iter().map(|thread| thread.join().unwrap());
        results.collect::<Result<()>>()
    })?;
    println!("{} benchmarks finished successfully", benchmarks.len());
    Ok(())
}

/// 2つのコンパイラの速さを比べて表示する
fn compare(benchmark: &Benchmark, base: &Compiler, current: &Compiler, seconds: f64) -> Result<()> {
    if let Kind::Program(file) = &benchmark.kind {
        // 実行ファイルが同じなら、速さも同じ
        let program = current.program_of(file)?;
        if base.program_of(file).is_ok_and(|other| other == program) {
            println!("{:>29}", "the same program");
            return Ok(());
        }
    }
    let mut command = current.prepare(benchmark)?;
    // 今の書き方に、まだ対応していないコミット
    let Ok(mut base) = base.prepare(benchmark).and_then(|mut command| {
        time(&mut command)?;
        Ok(command)
    }) else {
        let [samples] = measure([&mut command], seconds)?;
        println!("{:>10}{:>10}", "error", show_time(samples.median()));
        return Ok(());
    };
    let [base, samples] = measure([&mut base, &mut command], seconds)?;
    let change = samples.change_from(&base);
    let [median, low, high] = [change.median, change.range.0, change.range.1].map(|n| n * 100.0);
    println!(
        "{:>10}{:>10}{median:>+8.1}%{:>20}  {}",
        show_time(base.median()),
        show_time(samples.median()),
        format!("{low:+.1}% to {high:+.1}%"),
        change.verdict()
    );
    Ok(())
}

/// それぞれのコマンドを、同時に何回か動かす。他のプログラムが動いている時や、CPUの速さが変わる時も、
/// 同じだけ影響を受けるので、交互に動かすよりも、比がずっと揺れにくい
fn measure<const N: usize>(mut commands: [&mut Command; N], seconds: f64) -> Result<[Samples; N]> {
    // 最初の1回は、ファイルを読み込む時間などが含まれる
    time_all(&mut commands, false)?;
    let mut rounds = vec![];
    let start = Instant::now();
    while rounds.len() < samples::MIN_ROUNDS || start.elapsed().as_secs_f64() < seconds {
        // 起動する順番の影響が出ないように、毎回入れ替える
        rounds.push(time_all(&mut commands, rounds.len() % 2 == 1)?);
    }
    Ok(array::from_fn(|i| {
        Samples(rounds.iter().map(|times| times[i]).collect())
    }))
}

/// 全てのコマンドを同時に起動して、それぞれが終わるまでの秒数を返す
fn time_all(commands: &mut [&mut Command], is_reversed: bool) -> Result<Vec<f64>> {
    if is_reversed {
        commands.reverse();
    }
    let mut times = thread::scope(|scope| {
        let threads = (commands.iter_mut()).map(|command| scope.spawn(|| time(command)));
        let threads = threads.collect::<Vec<_>>().into_iter();
        let times = threads.map(|thread| thread.join().unwrap());
        times.collect::<Result<Vec<_>>>()
    })?;
    if is_reversed {
        commands.reverse();
        times.reverse();
    }
    Ok(times)
}

/// `command`が終わるまでの秒数
fn time(command: &mut Command) -> Result<f64> {
    let name = to_string(Path::new(command.get_program()));
    command.stdin(Stdio::null()).stdout(Stdio::null());
    let start = Instant::now();
    let output = command
        .output()
        .map_err(|e| format!("cannot start `{name}`: {e}"))?;
    let seconds = start.elapsed().as_secs_f64();
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        return Err(format!("`{name}` failed\n{}", stderr.trim_end()));
    }
    Ok(seconds)
}

/// 測っている間に、何を測っているか分かるように、先に表示する
fn print_name(name: &str) {
    print!("{name:<24}");
    let _ = io::stdout().flush();
}

fn write(path: &Path, text: &str) -> Result<()> {
    let dir = path.parent().unwrap_or(path);
    let result = fs::create_dir_all(dir).and_then(|()| fs::write(path, text));
    result.map_err(|e| format!("{}: {e}", path.display()))
}

fn to_string(path: &Path) -> String {
    path.to_string_lossy().into_owned()
}
