//! 文法とコンパイラを比べるための、プログラム

use crate::error::Errors;
use crate::source;
use crate::syntax::token::{Delimiter, LiteralKind, Token, TokenKind};
use std::cell::RefCell;
use std::fs;
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::rc::Rc;

/// 見本のトークンの代わりに書くもの
const REPLACEMENTS: [&str; 80] = [
    "as", "break", "class", "continue", "crate", "dyn", "else", "enum", "extern", "false", "fn",
    "for", "if", "impl", "in", "let", "loop", "match", "mod", "mut", "pub", "return", "self",
    "Self", "struct", "super", "trait", "use", "where", "while", "type", "const", "x", "S", "_",
    "i32", "f64", "string", "1", "1.5", "\"s\"", "'a'", "b'a'", "'a", ".0", "+", "-", "*", "/",
    "&", "&&", "|", "||", "!", "==", "<", ">", ">>", ">=", "=", "+=", "<<", "..", "..<", "..<=",
    "...", ".", ",", ";", ":", "::", "->", "=>", "#", "?", "@", "()", "{}", "[]", "^",
];

/// リポジトリの中のファイル。改行は`\n`に統一する
pub fn read(path: impl AsRef<Path>) -> String {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join(path);
    let text = fs::read_to_string(&path);
    let text = text.unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    text.replace("\r\n", "\n")
}

/// `dir`の中の、拡張子が`extension`のファイル
fn find_files(dir: &str, extension: &str) -> Vec<PathBuf> {
    let mut found = vec![];
    let mut dirs = vec![Path::new(env!("CARGO_MANIFEST_DIR")).join(dir)];
    while let Some(dir) = dirs.pop() {
        for entry in fs::read_dir(dir).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                dirs.push(path);
            } else if path.extension().is_some_and(|other| other == extension) {
                found.push(path);
            }
        }
    }
    found.sort();
    found
}

/// 書いてある場所と、プログラム
pub fn programs() -> Vec<(String, String)> {
    let mut programs = vec![];
    let mut push = |path: &Path, line: usize, code: String| {
        programs.push((format!("{}:{line}", path.display()), code));
    };
    for path in ["tests", "examples"]
        .iter()
        .flat_map(|dir| find_files(dir, "ad"))
    {
        push(&path, 1, read(&path));
    }
    let pages = ["docs/src", "src/error/explain"].iter();
    let pages = pages.flat_map(|dir| find_files(dir, "md"));
    for path in pages.chain([PathBuf::from("README.md")]) {
        let mut line = 1;
        for (i, block) in read(&path).split("```").enumerate() {
            if i % 2 == 1
                && let Some((kind, code)) = block.split_once('\n')
                && kind.starts_with("rust")
            {
                // `main`を省略したコードもあるので、両方の書き方で調べる
                push(&path, line, code.to_string());
                push(&path, line, format!("fn main() {{\n{code}}}"));
            }
            line += block.matches('\n').count();
        }
    }
    // コンパイルエラーのテストに書いた文字列。Rustの字句は、Adelieとほとんど同じ
    for path in find_files("tests/compile_error", "rs") {
        for token in tokenize(&read(&path)) {
            if let TokenKind::Literal(LiteralKind::String(code)) = token.kind
                && code.contains([' ', ';'])
            {
                push(&path, token.line, code);
            }
        }
    }
    programs
}

/// 最後の`Eof`は含まない
fn tokenize(code: &str) -> Vec<Token> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let mut tokens = source::tokenize("test.ad".to_string(), code.to_string(), &errors).tokens;
    tokens.pop();
    tokens
}

pub fn token_ranges(code: &str) -> Vec<Range<usize>> {
    let tokens = tokenize(code).into_iter();
    tokens.map(|token| token.bytes).collect()
}

/// 括弧の外にある項目ごとに分ける
pub fn split_items(code: &str) -> Vec<String> {
    let mut items = vec![];
    let mut depth = 0;
    let mut begin = 0;
    let tokens = tokenize(code);
    for (i, token) in tokens.iter().enumerate() {
        match token.kind {
            TokenKind::OpenDelim(_) => depth += 1,
            TokenKind::CloseDelim(_) => depth -= 1,
            _ => (),
        }
        // `use a::{b, c};`の`}`では終わらない
        let is_end = match token.kind {
            TokenKind::CloseDelim(Delimiter::Brace) => tokens
                .get(i + 1)
                .is_none_or(|next| next.kind != TokenKind::Semi),
            ref kind => *kind == TokenKind::Semi,
        };
        if depth == 0 && is_end {
            items.push(code[begin..token.bytes.end].trim_start().to_string());
            begin = token.bytes.end;
        }
    }
    items
}

/// 同じ種からは、常に同じ並びになる乱数
pub struct Random(u64);

impl Random {
    pub fn new(seed: usize) -> Random {
        let mut random = Random(0x9e37_79b9_7f4a_7c15 ^ (seed as u64 + 1));
        // 近い種でも、違う並びになるようにする
        (0..8).for_each(|_| _ = random.next(1));
        random
    }

    pub fn next(&mut self, count: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 % count as u64) as usize
    }

    pub fn choose<'a, T>(&mut self, items: &'a [T]) -> &'a T {
        &items[self.next(items.len())]
    }
}

/// `code`のトークンの1つを、消すか、繰り返すか、次のものと入れ替えるか、別のものを加えるか、別のものに変える
pub fn change_token(random: &mut Random, code: &str, ranges: &[Range<usize>]) -> String {
    let i = random.next(ranges.len());
    let range = ranges[i].clone();
    let (before, token) = (&code[..range.start], &code[range.clone()]);
    let after = &code[range.end..];
    match random.next(8) {
        0 => format!("{before} {after}"),
        1 => format!("{before}{token} {token}{after}"),
        2 => match ranges.get(i + 1) {
            Some(next) => {
                let after = &code[next.end..];
                format!("{before}{} {token}{after}", &code[next.clone()])
            }
            None => format!("{before}{after}"),
        },
        3..5 => format!("{before} {} {token}{after}", random.choose(&REPLACEMENTS)),
        _ => format!("{before} {} {after}", random.choose(&REPLACEMENTS)),
    }
}
