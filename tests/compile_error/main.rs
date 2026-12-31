//! コンパイルエラーになるべきコードで、期待したエラーが出ることを確認する。

mod arguments;
mod array;
mod assoc_types;
mod borrow;
mod box_content;
mod closure;
mod collections;
mod constant;
mod conversion;
mod definitions;
mod derive;
mod disposable;
mod dotnet_object;
mod downcast;
mod drop;
mod dyn_trait;
mod enum_fields;
mod float;
mod for_loop;
mod format;
mod from;
mod generic_traits;
mod generics;
mod import;
mod include;
mod index;
mod inference;
mod integer;
mod interop;
mod json;
mod let_else;
mod library;
mod list_pattern;
mod literal;
mod local_fn;
mod local_item;
mod local_library;
mod loops;
mod module_file;
mod newtype;
mod operators;
mod option;
mod other_language;
mod parse;
mod pattern;
mod position;
mod random;
mod recursive;
mod send;
mod slice;
mod specific_impl;
mod standard;
mod std_traits;
mod stored_reference;
mod struct_fields;
mod suggest;
mod syntax;
mod test_attr;
mod traits;
mod tuple;
mod type_alias;
mod type_size;
mod types;
mod unused;
mod variadic;
mod vec_method;
mod visibility;
mod webview;

use std::fs;
use std::path::Path;
use std::process::{Command, Stdio};

/// `source`をコンパイルして失敗することと、`expects`が全てエラー出力に含まれることを確認する。
/// ファイル名は`test.ad`になる。エラー出力を返す。
#[track_caller]
fn check(source: &str, expects: &[&str]) -> String {
    check_files(&[("test.ad", source)], expects)
}

/// 複数のファイルの場合。`files`は、パスと内容の並び。`test.ad`をコンパイルする
#[track_caller]
fn check_files(files: &[(&str, &str)], expects: &[&str]) -> String {
    check_command("build", files, expects)
}

/// `adelie {command}`の場合
#[track_caller]
fn check_command(command: &str, files: &[(&str, &str)], expects: &[&str]) -> String {
    // テストは並列に実行されるので、出力先を分ける
    let thread = std::thread::current();
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
        .join("compile_error")
        .join(thread.name().unwrap().replace(':', "_"));
    // 同じテストの、前の`check`のファイルを残さない
    let _ = fs::remove_dir_all(&dir);
    for (path, source) in files {
        let path = dir.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }

    let output = Command::new(env!("CARGO_BIN_EXE_adelie"))
        .args([command, "test.ad"])
        .current_dir(&dir)
        .stdin(Stdio::null())
        .output()
        .unwrap();
    let stderr = remove_colors(&String::from_utf8_lossy(&output.stderr));
    // panicした場合は101になる
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    for expect in expects {
        assert!(
            stderr.contains(expect),
            "`{expect}` is not found in:\n{stderr}"
        );
    }
    stderr
}

fn remove_colors(s: &str) -> String {
    let mut parts = s.split("\x1b[");
    let first = parts.next().unwrap_or_default().to_string();
    parts.fold(first, |acc, part| {
        acc + part.split_once('m').map_or(part, |(_, rest)| rest)
    })
}
