//! `adelie new`: 新しいプログラムやライブラリの、最初のファイルを作る

use crate::dotnet::io_error;
use crate::error::{Code, Failure};
use crate::network::check_links;
use crate::package::layout::SOURCE_DIR;
use crate::package::manifest::{DEFAULT_MAIN, LIBRARY_MAIN, MANIFEST};
use std::fs::{self, OpenOptions};
use std::io::Write;
use std::path::Path;

// 作るファイルの内容。利用者が書くプログラムの一部になるので、標準ライブラリと同じライセンスの場所に置いてある
const PROGRAM: &str = include_str!("../../library/template/main.ad");
const LIBRARY: &str = include_str!("../../library/template/lib.ad");
const EMPTY_MANIFEST: &str = include_str!("../../library/template/adelie.toml");

/// `dir`にファイルを作る。同じ名前のファイルが1つでもある場合は、何も作らない。
/// コンパイラが出力するものは、`.target`の中の`.gitignore`で無視されるので、`.gitignore`は作らない
pub fn create(dir: &str, is_library: bool) -> Result<(), Failure> {
    let dir = Path::new(dir);
    let (main, text) = if is_library {
        (LIBRARY_MAIN, LIBRARY)
    } else {
        (DEFAULT_MAIN, PROGRAM)
    };
    let sources = dir.join(SOURCE_DIR);
    check_links(&sources).map_err(|e| io_error(&sources, e))?;
    // リンクの先にある、関係のない場所には作らない
    if fs::symlink_metadata(&sources).is_ok_and(|metadata| metadata.is_symlink()) {
        return Err(Failure::new(
            Code::InvalidOutput,
            format!(
                "`{}` is a link, so nothing was created: specify another directory",
                sources.display()
            ),
        ));
    }
    let files = [
        (sources.join(main), text),
        (dir.join(MANIFEST), EMPTY_MANIFEST),
    ];
    for (path, _) in &files {
        check_links(path).map_err(|e| io_error(path, e))?;
        // 指しているファイルがないリンクも、あるものとして扱う
        if fs::symlink_metadata(path).is_ok() {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "`{}` already exists, so nothing was created: specify another directory",
                    path.display()
                ),
            ));
        }
    }
    fs::create_dir_all(&sources).map_err(|e| io_error(&sources, e))?;
    for (path, text) in &files {
        // 上で調べた後に、他のプログラムが作ったものも、上書きしない
        let file = OpenOptions::new().write(true).create_new(true).open(path);
        // コンパイラのソースの改行が変換されていても、いつも同じものを作る
        let text = text.replace("\r\n", "\n");
        file.and_then(|mut file| file.write_all(text.as_bytes()))
            .map_err(|e| io_error(path, e))?;
    }
    Ok(())
}
