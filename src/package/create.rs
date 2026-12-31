//! `adelie new`: 新しいプログラムやライブラリの、最初のファイルを作る

use crate::dotnet::io_error;
use crate::error::{Code, Failure};
use crate::network::check_links;
use crate::package::manifest::{DEFAULT_MAIN, LIBRARY_MAIN, MANIFEST};
use std::fs::{self, OpenOptions};
use std::io::Write;
use std::path::Path;

/// 作るファイルの名前と内容。利用者が書くプログラムの一部になるので、標準ライブラリと同じライセンスの場所に置いてある
const PROGRAM: &[(&str, &str)] = &[
    (DEFAULT_MAIN, include_str!("../../library/template/main.ad")),
    (MANIFEST, EMPTY_MANIFEST),
    (
        ".gitignore",
        include_str!("../../library/template/gitignore"),
    ),
];
/// ライブラリをコンパイルしても、同じディレクトリには何も出力しないので、`.gitignore`は要らない
const LIBRARY: &[(&str, &str)] = &[
    (LIBRARY_MAIN, include_str!("../../library/template/lib.ad")),
    (MANIFEST, EMPTY_MANIFEST),
];
const EMPTY_MANIFEST: &str = include_str!("../../library/template/adelie.toml");

/// `dir`にファイルを作る。同じ名前のファイルが1つでもある場合は、何も作らない
pub fn create(dir: &str, is_library: bool) -> Result<(), Failure> {
    let dir = Path::new(dir);
    let files = if is_library { LIBRARY } else { PROGRAM };
    for (name, _) in files {
        let path = dir.join(name);
        check_links(&path).map_err(|e| io_error(&path, e))?;
        // 指しているファイルがないリンクも、あるものとして扱う
        if fs::symlink_metadata(&path).is_ok() {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "`{}` already exists, so nothing was created: specify another directory",
                    path.display()
                ),
            ));
        }
    }
    fs::create_dir_all(dir).map_err(|e| io_error(dir, e))?;
    for (name, text) in files {
        let path = dir.join(name);
        // 上で調べた後に、他のプログラムが作ったものも、上書きしない
        let file = OpenOptions::new().write(true).create_new(true).open(&path);
        // コンパイラのソースの改行が変換されていても、いつも同じものを作る
        let text = text.replace("\r\n", "\n");
        file.and_then(|mut file| file.write_all(text.as_bytes()))
            .map_err(|e| io_error(&path, e))?;
    }
    Ok(())
}
