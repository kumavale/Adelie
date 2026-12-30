//! ソースを、トークンとコメントに分ける

use crate::source::SourceFile;
use crate::syntax::token::{Token, TokenKind};
use std::ops::Range;

/// 整形しても変わらないもの
#[derive(Debug)]
pub struct Piece<'a> {
    /// コメントの場合は`None`
    pub token: Option<&'a Token>,
    /// ソースに書いてあるとおりの内容。コメントの行末の空白は含まない
    pub text: &'a str,
    /// 前にある改行の数
    pub newlines: usize,
    /// 前のものとの間に、空白かコメントがあるか
    pub is_separated: bool,
    /// ファイルの中の、バイト単位の位置
    pub begin: usize,
}

impl Piece<'_> {
    pub fn is_line_comment(&self) -> bool {
        self.token.is_none() && self.text.starts_with("//")
    }
}

/// `tokens`は、`file`の全てのトークン
pub fn split<'a>(file: &'a SourceFile, tokens: &'a [Token]) -> Vec<Piece<'a>> {
    let text = file.text.as_str();
    let slice = |range: Range<usize>| text.get(range).unwrap_or_default();
    let mut pieces = vec![];
    let mut end = 0;
    for token in tokens {
        // コメントの前後の空白
        let mut space = end..end;
        while space.end < token.bytes.start {
            let rest = slice(space.end..token.bytes.start);
            let Some(len) = comment_len(rest) else {
                space.end += rest.chars().next().map_or(1, char::len_utf8);
                continue;
            };
            pieces.push(Piece {
                token: None,
                text: slice(space.end..space.end + len).trim_end(),
                newlines: count_newlines(slice(space.clone())),
                is_separated: true,
                begin: space.end,
            });
            space = space.end + len..space.end + len;
        }
        if token.kind != TokenKind::Eof {
            pieces.push(Piece {
                token: Some(token),
                text: slice(token.bytes.clone()),
                newlines: count_newlines(slice(space)),
                is_separated: token.bytes.start != end,
                begin: token.bytes.start,
            });
        }
        end = token.bytes.end;
    }
    pieces
}

fn count_newlines(space: &str) -> usize {
    space.matches('\n').count()
}

/// `text`がコメントで始まる場合の、その長さ。`//`の場合は、改行を含まない
fn comment_len(text: &str) -> Option<usize> {
    if text.starts_with("//") {
        return Some(text.find('\n').unwrap_or(text.len()));
    }
    if !text.starts_with("/*") {
        return None;
    }
    let mut depth = 0;
    let mut len = 0;
    while len < text.len() {
        let rest = &text[len..];
        if rest.starts_with("/*") {
            depth += 1;
            len += 2;
        } else if rest.starts_with("*/") {
            depth -= 1;
            len += 2;
            if depth == 0 {
                break;
            }
        } else {
            len += rest.chars().next().map_or(1, char::len_utf8);
        }
    }
    Some(len)
}
