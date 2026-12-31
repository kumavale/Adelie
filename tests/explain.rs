//! 全ての番号の説明(`src/error/explain`)と、`adelie explain`を確認する

use std::fs;
use std::path::Path;
use std::process::{Command, Output, Stdio};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::thread;

/// 誤ったコードを、1つのファイルでは書けないもの。コマンドや`adelie.toml`のエラーも含む
const WITHOUT_EXAMPLE: [&str; 3] = ["E0702", "E08", "E09"];
/// 端末で読みやすい、1行の長さ
const MAX_WIDTH: usize = 100;

fn adelie(dir: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_adelie"))
        .args(args)
        .current_dir(dir)
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

/// `adelie explain`の出力
fn explain(args: &[&str]) -> String {
    let output = adelie(Path::new("."), &[&["explain"], args].concat());
    assert!(output.status.success(), "{output:?}");
    String::from_utf8(output.stdout).unwrap()
}

/// 番号と、その説明。番号の順に並べる
fn explanations() -> Vec<(String, String)> {
    let files = fs::read_dir("src/error/explain").unwrap();
    let mut explanations = files
        .map(|file| {
            let path = file.unwrap().path();
            let code = path.file_stem().unwrap().to_str().unwrap().to_string();
            // Windowsでは、gitの設定によって改行が変わる
            let text = fs::read_to_string(path).unwrap().replace('\r', "");
            (code, text)
        })
        .collect::<Vec<_>>();
    explanations.sort();
    explanations
}

/// 説明に書いたコード
struct Example<'a> {
    code: &'a str,
    /// 何番目のコードか
    index: usize,
    /// この番号のエラーになるコードか
    is_wrong: bool,
    source: String,
}

/// ```` ```rust,error ````と```` ```rust ````のコード。それ以外は調べない
fn examples<'a>(code: &'a str, text: &str) -> Vec<Example<'a>> {
    let blocks = text.split("\n```").skip(1).step_by(2).enumerate();
    let examples = blocks.filter_map(|(index, block)| {
        let (kind, source) = block.split_once('\n').unwrap();
        ["rust", "rust,error"].contains(&kind).then(|| Example {
            code,
            index,
            is_wrong: kind == "rust,error",
            source: format!("{source}\n"),
        })
    });
    examples.collect()
}

/// 誤りがある場合は、その説明を返す
fn check(example: &Example) -> Result<(), String> {
    let Example { code, index, .. } = example;
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("explain")
        .join(format!("{code}_{index}"));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    fs::write(dir.join("main.ad"), &example.source).unwrap();

    let run = |args: &[&str]| {
        let output = adelie(
            &dir,
            &[args, &["-q", "--color", "never", "main.ad"]].concat(),
        );
        let stderr = String::from_utf8(output.stderr).unwrap();
        (output.status.success(), stderr)
    };
    let errors = |stderr: &str| {
        let lines = stderr.lines();
        let errors = lines.filter_map(|line| line.strip_prefix("error[")?.split_once(']'));
        errors.map(|(code, _)| code.to_string()).collect::<Vec<_>>()
    };
    let (is_ok, stderr) = run(&["check"]);
    let codes = errors(&stderr);
    let is_expected = if example.is_wrong {
        !codes.is_empty() && codes.iter().all(|found| found == code)
    } else {
        is_ok
    };
    if !is_expected {
        return Err(format!("{code} ({index}):\n{stderr}"));
    }
    // 字句や括弧の誤りがある場合は、整形できない
    let (is_formatted, stderr) = run(&["fmt", "--check"]);
    if !is_formatted && errors(&stderr).iter().any(|found| found == "E0907") {
        return Err(format!("{code} ({index}) is not formatted:\n{stderr}"));
    }
    Ok(())
}

/// 誤ったコードが、説明している番号のエラーになって、直したコードがコンパイルできるか
#[test]
fn code_in_explanations() {
    let explanations = explanations();
    let examples = explanations
        .iter()
        .flat_map(|(code, text)| {
            let examples = examples(code, text);
            let is_omitted = WITHOUT_EXAMPLE
                .iter()
                .any(|omitted| code.starts_with(omitted));
            assert!(
                is_omitted || examples.iter().any(|example| example.is_wrong),
                "{code} has no wrong code"
            );
            examples
        })
        .collect::<Vec<_>>();
    let next = AtomicUsize::new(0);
    let threads = thread::available_parallelism().map_or(2, |count| count.get() / 2 + 1);
    let failures = thread::scope(|scope| {
        let check_all = || {
            let next = || examples.get(next.fetch_add(1, Ordering::Relaxed));
            std::iter::from_fn(next)
                .filter_map(|example| check(example).err())
                .collect::<Vec<_>>()
        };
        let threads = (0..threads).map(|_| scope.spawn(check_all));
        let threads = threads.collect::<Vec<_>>();
        let failures = threads
            .into_iter()
            .flat_map(|thread| thread.join().unwrap());
        failures.collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
fn text_of_explanations() {
    for (code, text) in explanations() {
        let title = text.lines().next().unwrap();
        assert!(title.starts_with(&format!("# {code}: ")), "{title}");
        assert!(text.ends_with('\n') && !text.ends_with("\n\n"), "{code}");
        // 表の行は、折り返せない
        let lines = text.lines().filter(|line| !line.starts_with('|'));
        for line in lines {
            assert!(line.chars().count() <= MAX_WIDTH, "{code}: {line}");
        }
    }
}

/// 番号を付けない場合は、全ての番号の一覧を、重複がないように、順番に表示する
#[test]
fn list() {
    let list = explain(&[]);
    let shown = list.lines().filter_map(|line| line.strip_prefix("  E"));
    let titles = explanations()
        .into_iter()
        .map(|(_, text)| text.lines().next().unwrap()["# E".len()..].to_string())
        .collect::<Vec<_>>();
    assert_eq!(shown.collect::<Vec<_>>(), titles);
    assert!(list.starts_with("Syntax\n  E0101: "), "{list}");
}

#[test]
fn one_explanation() {
    let text = explain(&["E0601"]);
    assert!(
        text.starts_with("E0601: use of a moved value\n\n"),
        "{text}"
    );
    // コードは字下げして、Markdownの記号は表示しない
    assert!(text.contains("\n    fn main() {\n"), "{text}");
    assert!(!text.contains("```"), "{text}");
    for code in ["e0601", "0601", "601"] {
        assert_eq!(explain(&[code]), text);
    }
}

#[test]
fn unknown_code() {
    for code in [
        "E0000",
        "E9999",
        "E99999999999",
        "E+601",
        "E",
        "x",
        "\u{1b}[2J",
    ] {
        let output = adelie(Path::new("."), &["explain", code]);
        let stderr = String::from_utf8(output.stderr).unwrap();
        assert_eq!(output.status.code(), Some(2), "{stderr}");
        assert!(stderr.contains("there is no error `"), "{stderr}");
        assert!(!stderr.contains("\u{1b}[2J"), "{stderr}");
    }
}

/// コンパイルできない場合は、最初のエラーの調べ方を、最後に表示する
#[test]
fn hint() {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("explain/hint");
    fs::create_dir_all(&dir).unwrap();
    let source = "fn f() { let a: i32 = \"a\"; println!(a); }\nfn main() { f(1); }\n";
    fs::write(dir.join("main.ad"), source).unwrap();
    let output = adelie(&dir, &["check", "main.ad"]);
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(stderr.contains("error[E0301]: "), "{stderr}");
    assert!(stderr.contains("error[E0303]: "), "{stderr}");
    let end = "error: could not compile due to 2 previous errors

for more information, try `adelie explain E0301`\n";
    assert!(stderr.ends_with(end), "{stderr}");
}
