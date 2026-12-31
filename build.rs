//! `adelie --version`に表示する、コミットの番号と日付を調べる

use std::path::Path;
use std::process::{Command, Stdio};

/// `git`の出力。使えない場合は`None`
fn git(args: &[&str]) -> Option<String> {
    let output = Command::new("git")
        .args(args)
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .output()
        .ok()?;
    let text = String::from_utf8(output.stdout).ok()?;
    output.status.success().then(|| text.trim().to_string())
}

fn main() {
    println!("cargo::rerun-if-changed=build.rs");
    // ソースだけを取り出した場所では、外側にある別のリポジトリを調べない
    let commit = Path::new(".git").exists().then(|| {
        // コミットやチェックアウトをすると、`HEAD`か`logs/HEAD`が変わる
        let dir = git(&["rev-parse", "--absolute-git-dir"])?;
        let files = ["HEAD", "logs/HEAD"].map(|name| Path::new(&dir).join(name));
        for file in files.iter().filter(|file| file.exists()) {
            println!("cargo::rerun-if-changed={}", file.display());
        }
        git(&[
            "log",
            "-1",
            "--no-show-signature",
            "--abbrev=9",
            "--format=%h %cs",
        ])
    });
    let version = match commit.flatten() {
        Some(commit) => format!("{} ({commit})", env!("CARGO_PKG_VERSION")),
        None => env!("CARGO_PKG_VERSION").to_string(),
    };
    println!("cargo::rustc-env=ADELIE_VERSION={version}");
}
