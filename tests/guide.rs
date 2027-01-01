//! 言語の説明(`docs/src`)と`README.md`に書いたコードを確認する。標準ライブラリの説明は、`doc.rs`で確認する
//!
//! コードの種類は、始まりの` ```rust `の後に書く。
//!
//! | 種類      | 確認すること                                                                                  |
//! | :-------- | :-------------------------------------------------------------------------------------------- |
//! | なし      | `// compile error`の行を除くと、実行できて、`println!`の後の`// ..`に書いたものを出力する。除いた行は、1行ずつ戻すと、その行だけがエラーになる |
//! | `error`   | `// compile error`の行だけがエラーになる。その行を除くと、ほかの行がエラーになるコードに使う  |
//! | `no_run`  | 実行しないことの他は、「なし」と同じ。入力を待つもの、ウィンドウを開くもの、失敗するものに使う |
//! | `ignore`  | 何も確認しない。パッケージや`.dll`が必要なものに使う                                          |
//!
//! `// shape.ad`のように、最初の行にファイルの名前を書いたコードは、その名前で保存する。ほかのコードから使える

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::thread;

const MARK: &str = "// compile error";
/// 項目だけのコードは、`main`の中に入れない
const ITEMS: [&str; 13] = [
    "use ", "pub ", "fn ", "struct ", "enum ", "trait ", "impl", "mod ", "const ", "static ",
    "type ", "extern ", "#",
];

/// `adelie run`が利用者の場所に書き込まないように、別の場所を使う
fn adelie(dir: &Path, args: &[&str]) -> Output {
    let cache = Path::new(env!("CARGO_TARGET_TMPDIR")).join("cache");
    fs::create_dir_all(&cache).unwrap();
    Command::new(env!("CARGO_BIN_EXE_adelie"))
        .args(&args[..1])
        .args(["-q", "--color", "never"])
        .args(&args[1..])
        .current_dir(dir)
        .envs(["TMP", "XDG_CACHE_HOME"].map(|name| (name, &cache)))
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

/// 空のディレクトリを作る
fn work_dir(name: &str) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("guide")
        .join(name);
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    dir
}

struct Example {
    /// 書いてある場所。e.g. `docs/src/syntax/module.md:5`
    place: String,
    kind: String,
    code: String,
}

impl Example {
    /// 最初の行に書いた、ファイルの名前
    fn file_name(&self) -> Option<&str> {
        let name = self.code.lines().next()?.strip_prefix("// ")?;
        name.ends_with(".ad").then_some(name)
    }

    /// `// compile error`の行の番号
    fn marks(&self) -> Vec<usize> {
        let lines = self.code.lines().enumerate();
        let marks = lines.filter(|(_, line)| line.ends_with(MARK));
        marks.map(|(i, _)| i + 1).collect()
    }

    /// `// compile error`の行のうち、番号が`keep`のものだけを残す。行の番号は変えない
    fn without_marks(&self, keep: Option<usize>) -> String {
        let lines = self.code.lines().enumerate();
        let lines = lines.map(|(i, line)| match line.ends_with(MARK) {
            true if keep != Some(i + 1) => "\n".to_string(),
            _ => format!("{line}\n"),
        });
        lines.collect()
    }
}

/// `main`のないコードに、`main`を付ける。行の番号は変えない
fn with_main(code: &str) -> String {
    let is_main = |line: &str| line.starts_with("fn main(");
    if code.lines().any(is_main) {
        return code.to_string();
    }
    let mut lines = code
        .lines()
        .filter(|line| !line.is_empty() && !line.starts_with([' ', '}', ')', ']', '/']));
    match lines.all(|line| ITEMS.iter().any(|item| line.starts_with(item))) {
        true => format!("{code}fn main() {{}}\n"),
        false => format!("fn main() {{ {code}}}\n"),
    }
}

fn examples() -> Vec<Example> {
    fn find(path: &Path, found: &mut Vec<PathBuf>) {
        if path.is_dir() {
            for entry in fs::read_dir(path).unwrap() {
                find(&entry.unwrap().path(), found);
            }
        } else if path.extension().is_some_and(|extension| extension == "md") {
            found.push(path.to_path_buf());
        }
    }
    let mut paths = vec![PathBuf::from("README.md")];
    find(Path::new("docs/src"), &mut paths);
    paths.sort();

    let mut examples: Vec<Example> = vec![];
    for path in paths {
        // コードの始まりの行の、```` ``` ````より前の空白
        let mut indent = None;
        for (i, line) in fs::read_to_string(&path).unwrap().lines().enumerate() {
            match indent {
                None => {
                    let Some((prefix, info)) = line.split_once("```") else {
                        continue;
                    };
                    indent = Some(prefix.to_string());
                    examples.push(Example {
                        place: format!("{}:{}", path.display(), i + 1),
                        kind: info.to_string(),
                        code: String::new(),
                    });
                }
                Some(ref prefix) => {
                    let line = line.strip_prefix(prefix.as_str()).unwrap_or_default();
                    if line == "```" {
                        indent = None;
                    } else {
                        examples.last_mut().unwrap().code += &format!("{line}\n");
                    }
                }
            }
        }
    }
    examples.retain_mut(|example| {
        let Example { place, kind, code } = example;
        let Some(rest) = kind.strip_prefix("rust") else {
            return false;
        };
        *kind = rest.trim_start_matches(',').to_string();
        assert!(
            ["", "error", "no_run", "ignore"].contains(&kind.as_str()),
            "{place}: {kind}"
        );
        // Windowsだけで使える
        let is_windows = ["Windows::Forms", "std::webview"]
            .iter()
            .any(|name| code.contains(name));
        kind != "ignore" && (cfg!(windows) || !is_windows)
    });
    assert!(examples.len() > 200, "{}", examples.len());
    examples
}

/// 名前を書いたファイルと、`adelie.toml`などを保存する。`main.ad`は、それぞれを実行する時に保存する
fn write_files(dir: &Path, examples: &[Example]) {
    let mut files = vec![
        (
            "adelie.toml",
            "[dependencies]\n\"MyUtils\" = { path = \"my_utils\" }\n",
        ),
        ("my_utils/adelie.toml", ""),
        ("ui/index.html", "<p></p>"),
    ];
    let codes = examples.iter();
    let codes = codes.filter_map(|example| Some((example.file_name()?, example.code.as_str())));
    files.extend(codes.filter(|(name, _)| *name != "main.ad"));
    for (i, (name, text)) in files.iter().enumerate() {
        assert!(
            files[..i].iter().all(|(other, _)| other != name),
            "there are several files named {name}"
        );
        let path = dir.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
}

/// `println!`の後の`// ..`に書いたもののうち、出力していないもの
fn missing_output(example: &Example, output: &str) -> Vec<String> {
    let mut output = output.lines().collect::<Vec<_>>();
    let mut missing = vec![];
    for line in example.without_marks(None).lines() {
        let Some((_, rest)) = line.split_once("println!(") else {
            continue;
        };
        let Some((_, expected)) = rest.split_once(" // ") else {
            continue;
        };
        // `for`の中の`println!`は、出力する行を空白で区切って、1行に書いてある
        let is_expected = |lines: &[&str]| lines.join(" ") == expected;
        let found = (0..output.len()).find_map(|start| {
            let mut ends = start + 1..=output.len();
            let end = ends.find(|end| is_expected(&output[start..*end]))?;
            Some(start..end)
        });
        match found {
            Some(range) => drop(output.drain(range)),
            None => missing.push(format!("{}: `{expected}` in {output:?}", example.place)),
        }
    }
    missing
}

/// 誤りのないコードは、全て実行できて、書いてあるとおりに出力する。
/// 時間がかかるので、それぞれのコードをモジュールにして、1つのプログラムにまとめる
#[test]
fn correct_code() {
    let mut examples = examples();
    examples.retain(|example| example.kind != "error");
    let dir = work_dir("correct");
    write_files(&dir, &examples);

    examples.retain(|example| example.file_name().is_none_or(|name| name == "main.ad"));
    // `crate`は最初のファイルを指すので、まとめられない
    let (alone, examples): (Vec<_>, Vec<_>) = examples.iter().partition(|example| {
        example.file_name().is_some() || example.without_marks(None).contains("crate::")
    });
    let mut calls = String::new();
    let mut modules = String::new();
    for (i, example) in examples.iter().enumerate() {
        let code = with_main(&example.without_marks(None));
        let code = format!("\n{code}").replacen("\nfn main(", "\npub fn main(", 1);
        modules += &format!("// {}\nmod example_{i} {{{code}}}\n", example.place);
        // `main`が`Err`を返した場合は、失敗にする
        let unwrap = match code.contains("fn main() -> Result") {
            true => ".unwrap()",
            false => "",
        };
        if example.kind.is_empty() {
            calls += &format!("println!(\"\\n== {i}\"); example_{i}::main(){unwrap};\n");
        }
    }
    let all = format!("fn main() {{\n{calls}}}\n{modules}");

    let run = |name: &str, code: &str| {
        fs::write(dir.join(name), code).unwrap();
        let output = adelie(&dir, &["run", name]);
        let stderr = String::from_utf8(output.stderr).unwrap();
        assert!(output.status.success(), "{stderr}");
        String::from_utf8(output.stdout).unwrap().replace('\r', "")
    };
    let run_alone = || {
        let missing = alone.iter().flat_map(|example| {
            let code = with_main(&example.without_marks(None));
            missing_output(example, &run("main.ad", &code))
        });
        missing.collect::<Vec<_>>()
    };
    let (all, mut missing) = thread::scope(|scope| {
        let missing = scope.spawn(run_alone);
        (run("all.ad", &all), missing.join().unwrap())
    });
    for (i, example) in examples.iter().enumerate() {
        if example.kind.is_empty() {
            let (_, output) = all.split_once(&format!("== {i}\n")).unwrap();
            let output = output.split("\n== ").next().unwrap();
            missing.extend(missing_output(example, output));
        }
    }
    assert!(missing.is_empty(), "{}", missing.join("\n"));
}

/// エラーになった行の番号
fn error_lines(stderr: &str) -> Vec<usize> {
    let errors = stderr.split("\nerror[").map(|error| {
        let (_, position) = error.split_once("--> main.ad:")?;
        position.split(':').next()?.parse().ok()
    });
    let mut lines = errors.flatten().collect::<Vec<_>>();
    lines.sort();
    lines.dedup();
    lines
}

/// `// compile error`の行は、全てエラーになる
#[test]
fn wrong_code() {
    let examples = examples();
    // 場所、エラーになる行、コード
    let mut codes = vec![];
    for example in &examples {
        let marks = example.marks();
        if example.kind == "error" {
            assert!(!marks.is_empty(), "{} has no `{MARK}`", example.place);
            codes.push((&example.place, marks, with_main(&example.code)));
        } else {
            let codes_of_lines = marks.into_iter().map(|line| {
                let code = with_main(&example.without_marks(Some(line)));
                (&example.place, vec![line], code)
            });
            codes.extend(codes_of_lines);
        }
    }
    let next = AtomicUsize::new(0);
    let check_all = || {
        let mut failures = vec![];
        loop {
            let i = next.fetch_add(1, Ordering::Relaxed);
            let Some((place, expected, code)) = codes.get(i) else {
                return failures;
            };
            let dir = work_dir(&format!("wrong_{i}"));
            fs::write(dir.join("main.ad"), code).unwrap();
            let output = adelie(&dir, &["check", "main.ad"]);
            let stderr = String::from_utf8(output.stderr).unwrap();
            if output.status.success() || error_lines(&stderr) != *expected {
                failures.push(format!("{place}, {expected:?}:\n{stderr}"));
            }
        }
    };
    let threads = thread::available_parallelism().map_or(2, |count| count.get() / 2 + 1);
    let failures = thread::scope(|scope| {
        let threads = (0..threads).map(|_| scope.spawn(check_all));
        let threads = threads.collect::<Vec<_>>();
        let failures = threads.into_iter().flat_map(|found| found.join().unwrap());
        failures.collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
