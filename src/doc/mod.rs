//! `adelie doc`: ソースの`///`と`//!`から、mdBookで表示できるドキュメントを作る

mod extract;
mod render;

use crate::dotnet::io_error;
use crate::error::Errors;
use crate::source::Source;
use std::cell::RefCell;
use std::collections::HashMap;
use std::fs;
use std::path::Path;

/// `/`で区切った、ページのパスと内容の組。`input`は、最初のファイルのパス
pub fn generate(source: &Source, input: &str, errors: &RefCell<Errors>) -> Vec<(String, String)> {
    render::render(&extract::extract(source, &root_name(input), errors))
}

/// 最も外側のモジュールの名前。`std/mod.ad`の場合は、`std`になる。
/// Markdownとして特別な意味を持つ文字は、`_`に置き換える
fn root_name(input: &str) -> String {
    let path = Path::new(input);
    let is_mod = path.file_stem().is_some_and(|stem| stem == "mod");
    let dir_name = path.parent().and_then(Path::file_name);
    let name = dir_name.filter(|_| is_mod).or(path.file_stem());
    let name = name.unwrap_or_default().to_string_lossy();
    name.replace(|c: char| !c.is_alphanumeric() && c != '-', "_")
}

/// `dir`の中に書き込む。このコマンドで作ったものではないファイルは、上書きしない
pub fn write(pages: &[(String, String)], dir: &Path) -> Result<(), String> {
    // 大文字と小文字を区別しないOSでは、同じファイルになる
    let mut names = HashMap::new();
    for (name, _) in pages {
        if let Some(other) = names.insert(name.to_ascii_lowercase(), name) {
            return Err(format!(
                "the pages `{other}` and `{name}` have the same name: rename one of the modules"
            ));
        }
    }
    for (name, _) in pages {
        let path = dir.join(name);
        let is_generated = |text: Vec<u8>| text.starts_with(render::MARKER.as_bytes());
        if path.exists() && !fs::read(&path).is_ok_and(is_generated) {
            return Err(format!(
                "`{}` was not created by `adelie doc`: delete it, or specify another directory with `--output`",
                path.display()
            ));
        }
    }
    for (name, text) in pages {
        let path = dir.join(name);
        let parent = path.parent().unwrap_or(dir);
        fs::create_dir_all(parent).map_err(|e| io_error(parent, e))?;
        fs::write(&path, text).map_err(|e| io_error(&path, e))?;
    }
    Ok(())
}
