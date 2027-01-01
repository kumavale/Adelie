//! `editors/vim`のテスト。Vimが必要なので、標準では実行しない
//!
//! `cargo test --test vim -- --ignored`で実行する。`ADELIE_VIM`で、`nvim`などの別のプログラムを指定できる

use std::path::Path;
use std::process::{Command, Stdio};
use std::{env, fs};

/// Vimのコマンドで使えるパス。`\`は、特別な文字として扱われることがある
fn to_text(path: &Path) -> String {
    let path = path.to_str().unwrap();
    if cfg!(windows) {
        path.replace('\\', "/")
    } else {
        path.to_string()
    }
}

#[test]
#[ignore = "requires Vim"]
fn vim() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("vim");
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    // `tests/fmt.rs`で、整形してあることを確かめているファイル
    let files = [
        "examples/calculator/src/main.ad",
        "examples/todo/src/main.ad",
        "library/std/convert.ad",
        "library/std/iter.ad",
        "tests/block.ad",
        "tests/closure.ad",
        "tests/control.ad",
        "tests/string.ad",
    ];
    let files = files.map(|file| to_text(&root.join(file)));
    let result = dir.join("result.txt");
    let compiler = to_text(Path::new(env!("CARGO_BIN_EXE_adelie")));
    let command = format!("let g:adelie_command = '{compiler}'");
    let program = env::var("ADELIE_VIM").unwrap_or("vim".to_string());
    let output = Command::new(program)
        // `-es`では、画面を使わない
        .args(["-es", "-u", "NONE", "--cmd", &command, "-S"])
        .arg(to_text(&root.join("tests/vim/test.vim")))
        .env("ADELIE_ROOT", to_text(root))
        .env("ADELIE_FILES", files.join("\n"))
        .env("ADELIE_RESULT", to_text(&result))
        .current_dir(&dir)
        .stdin(Stdio::null())
        .output()
        .unwrap();
    let result = fs::read_to_string(&result).unwrap_or_default();
    assert_eq!(result.trim_end(), "done", "{output:?}");
}
