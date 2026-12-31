//! `adelie test`での、`#[test]`の付いた関数の実行
//!
//! `panic!`はプログラムを終了するので、テストごとに、別のプロセスで実行する。
//! 実行するテストは、`tests`の中の番号を、プログラムの引数にして伝える

use crate::dotnet;
use crate::error::{Code, Failure, print_colored, printable};
use std::collections::BTreeMap;
use std::io::{self, Write};
use std::path::Path;
use std::process::Output;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::mpsc;
use std::thread;

/// テストが最後まで終わった場合の終了コード。`exit(0)`で途中で終わった場合と区別する
pub const PASSED: i32 = 173;
/// `panic!`での終了コード。`library/std/rt.ad`の`begin_panic`を参照
const PANICKED: i32 = 101;
/// `panic!`が表示する文の始まり
const PANIC_PREFIX: &str = "panicked at '";
/// 例外を受け止めなかった場合の、Windowsでの終了コード。Linuxでは、シグナルで終了する
const UNHANDLED_EXCEPTION: i32 = 0xe043_4352_u32 as i32;

type Result<T> = std::result::Result<T, Failure>;

/// `#[test]`の付いた関数
#[derive(Clone, Debug)]
pub struct TestFn {
    /// 関数を書いたモジュール
    pub path: Vec<String>,
    pub name: String,
    /// `#[test(panics = "..")]`の場合は、表示するはずの文
    pub panics: Option<String>,
}

impl TestFn {
    /// e.g. `tests::adds`
    pub fn full_name(&self) -> String {
        [&self.path[..], std::slice::from_ref(&self.name)]
            .concat()
            .join("::")
    }

    /// 成功したかを調べる。失敗した場合は、プログラムの出力だけでは分からない理由を返す
    fn judge(&self, output: &Output) -> std::result::Result<(), Option<String>> {
        let ended = |code| {
            format!("the test ended the program with the exit code {code} before it was finished")
        };
        let code = output.status.code();
        let Some(expected) = &self.panics else {
            return Err(match code {
                Some(PASSED) => return Ok(()),
                Some(PANICKED | UNHANDLED_EXCEPTION) | None => None,
                Some(code) => Some(ended(code)),
            });
        };
        let stderr = String::from_utf8_lossy(&output.stderr);
        let message = stderr
            .rfind(PANIC_PREFIX)
            .filter(|_| code == Some(PANICKED))
            .map(|begin| &stderr[begin + PANIC_PREFIX.len()..]);
        match message {
            Some(message) if message.contains(expected) => Ok(()),
            Some(_) => Err(Some(format!(
                "the message of the panic does not contain `{expected}`"
            ))),
            None => Err(Some(format!(
                "the test did not panic, but it is expected to panic with `{expected}`"
            ))),
        }
    }
}

/// 名前に`filter`を含むテストを、`il_path`から作ったプログラムで実行して、結果を表示する。全て成功した場合は`true`を返す
pub fn run(il_path: &Path, tests: &[TestFn], filter: &str, color: bool) -> Result<bool> {
    let selected = tests
        .iter()
        .enumerate()
        .filter(|(_, test)| test.full_name().contains(filter))
        .collect::<Vec<_>>();
    if selected.is_empty() && !filter.is_empty() {
        return Err(Failure::new(
            Code::NoTests,
            format!("no test has a name that contains `{filter}`"),
        ));
    }

    let mut failures = vec![];
    run_all(il_path, &selected, |test, output| {
        let result = test.judge(&output);
        let status = match result {
            Ok(()) => "\x1b[32mok\x1b[0m",
            Err(_) => "\x1b[31mFAILED\x1b[0m",
        };
        show(
            &format!("test {} ... {status}", printable(&test.full_name())),
            color,
        );
        if let Err(reason) = result {
            failures.push((test, output, reason));
        }
    })?;

    let mut stdout = io::stdout();
    for (test, output, reason) in &failures {
        show(
            &format!("\n---- {} ----", printable(&test.full_name())),
            color,
        );
        for text in [&output.stdout, &output.stderr] {
            // 表示できなくなっても、結果には影響しない
            let _ = stdout.write_all(text);
            if !text.is_empty() && !text.ends_with(b"\n") {
                let _ = stdout.write_all(b"\n");
            }
        }
        if let Some(reason) = reason {
            show(&printable(reason), color);
        }
    }

    let failed = failures.len();
    let passed = selected.len() - failed;
    let mut summary = format!("\n{passed} passed; {failed} failed");
    if selected.len() < tests.len() {
        summary += &format!("; {} filtered out", tests.len() - selected.len());
    }
    show(&summary, color);
    Ok(failed == 0)
}

/// `tests`を同時に実行して、`report`に、書いた順番で結果を渡す
fn run_all<'a>(
    il_path: &Path,
    tests: &[(usize, &'a TestFn)],
    mut report: impl FnMut(&'a TestFn, Output),
) -> Result<()> {
    let count = thread::available_parallelism().map_or(1, usize::from);
    let next = AtomicUsize::new(0);
    let (sender, receiver) = mpsc::channel();
    thread::scope(|scope| {
        for _ in 0..count.min(tests.len()) {
            let sender = sender.clone();
            scope.spawn(|| {
                let sender = sender;
                while let i = next.fetch_add(1, Ordering::Relaxed)
                    && let Some((number, _)) = tests.get(i)
                {
                    let output = dotnet::output(il_path, &[number.to_string().into()]);
                    // 他のテストを実行できなかった場合は、受け取る側が先に終わる
                    if sender.send((i, output)).is_err() {
                        break;
                    }
                }
            });
        }
        drop(sender);
        // 前のテストがまだ終わっていないもの
        let mut waiting = BTreeMap::new();
        let mut reported = 0;
        for (i, output) in receiver {
            waiting.insert(i, output?);
            while let Some(output) = waiting.remove(&reported) {
                report(tests[reported].1, output);
                reported += 1;
            }
        }
        Ok(())
    })
}

/// 標準出力に、1行を表示する
fn show(line: &str, color: bool) {
    print_colored(io::stdout(), line, color);
}
