#[cfg(not(windows))]
use super::check;
#[cfg(windows)]
use super::check_files;

/// Windows Formsの型が見つからないという、標準ライブラリの中のエラーにはしない
#[test]
#[cfg(not(windows))]
fn other_os() {
    let message = "`std::webview` can be used only on Windows";
    check(
        "use std::webview::Window; fn main() {}",
        &["error[E0032]", message, "test.ad:1:5\n"],
    );
    check(
        "use std::webview; fn main() { webview::Window::new(\"a.b\"); }",
        &[message, "test.ad:1:31\n"],
    );
    check(
        "fn f(handle: std::webview::Handle) {} fn main() {}",
        &[message, "test.ad:1:14\n"],
    );
}

#[cfg(windows)]
fn check_main(stmts: &str, expect: &[&str]) {
    let source = format!(
        "use std::webview::Window; struct S {{ a: i32 }}
fn main() {{ let mut window = Window::new(\"com.example.test\", include_dir!(\"ui\"));
{stmts}
window.run(); }}"
    );
    check_files(&[("test.ad", &source), ("ui/index.html", "")], expect);
}

/// 引数と戻り値は、JSONと変換できる型でなければならない
#[test]
#[cfg(windows)]
fn commands() {
    check_main(
        "window.command(\"a\", |s: S| s.a);",
        &["`FromJson` is not implemented for `S`", "test.ad:3:"],
    );
    check_main(
        "window.command(\"a\", |a: i32| S { a });",
        &["`ToJson` is not implemented for `S`", "test.ad:3:"],
    );
    check_main(
        "window.handle().emit(\"a\", S { a: 1 });",
        &["`ToJson` is not implemented for `S`", "test.ad:3:"],
    );
}

/// ウィンドウを開いている間は、`Window`の代わりに`Handle`を使う
#[test]
#[cfg(windows)]
fn window_in_command() {
    check_main(
        "window.command(\"a\", |a: i32| window.handle().close());",
        &["cannot use `window`", "test.ad:3:"],
    );
}
