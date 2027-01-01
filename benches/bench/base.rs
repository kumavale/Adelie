//! 比べる相手の、別のコミットのコンパイラ

use crate::{ROOT, Result, to_string};
use std::env::consts::EXE_EXTENSION;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

/// コミット`revision`のコンパイラ。一度作ったものは、`dir`に残しておく
pub fn build(revision: &str, dir: &Path) -> Result<PathBuf> {
    let commit = format!("{revision}^{{commit}}");
    let args = ["rev-parse", "--verify", "--end-of-options", &commit];
    let commit = run(Command::new("git").current_dir(ROOT).args(args))?;
    let compiler = dir.join(format!("adelie-{commit}"));
    let compiler = compiler.with_extension(EXE_EXTENSION);
    if compiler.exists() {
        return Ok(compiler);
    }
    eprintln!("Building the compiler of `{revision}`");
    let [source, target] = ["source", "target"].map(|name| dir.join("base-build").join(name));
    let _ = fs::remove_dir_all(&source);
    extract(&commit, &source, &dir.join("base-build/index"))?;
    // `cargo bench`と同じ最適化をする
    let mut cargo = Command::new(env!("CARGO"));
    cargo.args(["build", "--release", "--locked", "--quiet", "--target-dir"]);
    run(cargo.arg(&target).current_dir(&source))?;
    let built = target.join("release/adelie").with_extension(EXE_EXTENSION);
    fs::rename(&built, &compiler).map_err(|e| format!("{}: {e}", built.display()))?;
    let _ = fs::remove_dir_all(dir.join("base-build"));
    Ok(compiler)
}

/// `commit`のファイルを、`source`に取り出す。別の索引`index`を使うので、作業中のファイルには影響しない
fn extract(commit: &str, source: &Path, index: &Path) -> Result<()> {
    fs::create_dir_all(source).map_err(|e| format!("{}: {e}", source.display()))?;
    let prefix = format!("--prefix={}/", to_string(source).replace('\\', "/"));
    for args in [["read-tree", commit], ["checkout-index", "--all"]] {
        let mut git = Command::new("git");
        git.current_dir(ROOT)
            .env("GIT_INDEX_FILE", index)
            .args(args);
        if args[0] == "checkout-index" {
            git.arg(&prefix);
        }
        run(&mut git)?;
    }
    Ok(())
}

/// 標準出力の内容
fn run(command: &mut Command) -> Result<String> {
    let name = to_string(Path::new(command.get_program()));
    let output = command
        .output()
        .map_err(|e| format!("cannot start `{name}`: {e}"))?;
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        return Err(format!("`{name}` failed\n{}", stderr.trim_end()));
    }
    Ok(String::from_utf8_lossy(&output.stdout).trim().to_string())
}
