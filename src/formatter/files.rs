//! ファイルの整形

use crate::error::{Code, Errors, Failure, Location, report_error};
use crate::formatter::{format, verify};
use crate::network::check_links;
use crate::source::{self, Source, SourceFile};
use crate::syntax::token::{Token, TokenKind};
use std::cell::RefCell;
use std::collections::HashSet;
use std::io::{Read, stdin};
use std::path::Path;
use std::rc::Rc;
use std::{fs, io};

/// 整形すると変わるファイルと、整形した内容
pub struct Change {
    file: Rc<SourceFile>,
    text: String,
}

/// `inputs`と、そこから`mod foo;`で読み込むファイルを、全て読み込む
pub fn load(inputs: &[String], errors: &Rc<RefCell<Errors>>) -> Result<Vec<Source>, Failure> {
    let load =
        |input: &String| source::load_existing(input, errors).map_err(|e| Failure::file(input, &e));
    inputs.iter().map(load).collect()
}

/// `sources`のうち、整形すると変わるもの
pub fn find_changes(sources: &[Source]) -> Result<Vec<Change>, Failure> {
    let mut changes = vec![];
    let mut found = HashSet::new();
    let mut rest = sources.iter().rev().collect::<Vec<_>>();
    while let Some(source) = rest.pop() {
        let mut modules = source.modules.iter().collect::<Vec<_>>();
        modules.sort_by_key(|(position, _)| **position);
        rest.extend(modules.iter().rev().map(|(_, module)| *module));
        if !found.insert(source::canonicalize(&source.file.path)) {
            continue;
        }
        let text = format_source(source)?;
        if text != source.file.text {
            let file = Rc::clone(&source.file);
            changes.push(Change { file, text });
        }
    }
    Ok(changes)
}

/// 整形した`text`。`path`は、エラーに表示する名前。字句解析のエラーがある場合は、`errors`に報告して、`None`を返す。
/// `mod foo;`のファイルは読み込まない
pub fn format_text(
    path: &str,
    text: String,
    errors: &Rc<RefCell<Errors>>,
) -> Result<Option<String>, Failure> {
    let source = source::tokenize(path.to_string(), text, errors);
    if errors.borrow().any_deny() {
        return Ok(None);
    }
    format_source(&source).map(Some)
}

/// 整形した内容。空白以外が変わる場合は、書き込まないように`Err`を返す
fn format_source(source: &Source) -> Result<String, Failure> {
    let text = format(&source.file, &source.tokens);
    verify(&source.file, &source.tokens, &text).map_err(|line| {
        Failure::new(Code::CompilerBug, format!(
            "{}:{line}: this file cannot be formatted without changing its meaning. This is a bug of `adelie fmt`",
            source.file.path
        ))
    })?;
    Ok(text)
}

/// 標準入力と、それを`format_text`で整形した内容
pub fn format_stdin(errors: &Rc<RefCell<Errors>>) -> Result<Option<(String, String)>, Failure> {
    let mut text = String::new();
    stdin().read_to_string(&mut text).map_err(|e| {
        Failure::new(
            Code::FileAccess,
            format!("couldn't read the standard input: {e}"),
        )
    })?;
    let formatted = format_text("<stdin>", text.clone(), errors)?;
    Ok(formatted.map(|formatted| (text, formatted)))
}

impl Change {
    /// 整形していない最初の行を、`errors`に報告する
    pub fn report(&self, errors: &RefCell<Errors>) {
        let (old, new) = (&self.file.text, &self.text);
        // 改行だけが違う場合は、見つからない
        let position = (old.lines().zip(new.lines())).position(|(old, new)| old != new);
        let last = old.lines().count().saturating_sub(1);
        let line = position.unwrap_or(new.lines().count()).min(last);
        let content = old.lines().nth(line).unwrap_or_default();
        let help = match new.lines().nth(line) {
            Some(expected) if expected != content && !content.trim().is_empty() => {
                format!("write it as `{expected}`")
            }
            Some(expected) if expected == content => {
                "end every line with the same kind of line break, including the last one"
                    .to_string()
            }
            _ => "remove the empty line".to_string(),
        };
        let indent = content.chars().take_while(|c| c.is_whitespace()).count();
        let len = content.chars().count().max(1);
        let token = [Token {
            kind: TokenKind::Unknown(String::new()),
            cur: indent.min(len - 1)..len,
            line: line + 1,
            file: Rc::clone(&self.file),
            bytes: 0..0,
        }];
        let at = Location::new(errors, &token);
        report_error(at, Code::NotFormatted, "this line is not formatted");
        at.help(&help);
    }

    pub fn write(&self) -> Result<(), Failure> {
        let path = &self.file.path;
        let write = || -> io::Result<()> {
            check_links(Path::new(path))?;
            // 読み込む時に取り除いた、先頭のBOMを残す
            let old = fs::read(path)?;
            let bom = "\u{feff}".as_bytes();
            let prefix = if old.starts_with(bom) { bom } else { &[] };
            if old.strip_prefix(prefix) != Some(self.file.text.as_bytes()) {
                return Err(io::Error::other("the file was changed by another program"));
            }
            fs::write(path, [prefix, self.text.as_bytes()].concat())
        };
        write().map_err(|e| Failure::file(path, &e))
    }
}
