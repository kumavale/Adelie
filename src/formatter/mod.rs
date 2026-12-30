//! `adelie fmt`
//!
//! 空白、字下げ、空行だけを変える。トークンやコメントは、内容も順番も変えないので、プログラムの意味は変わらない。
//! 改行する場所も、書いた人が決めたままにする

pub mod files;
mod layout;
mod piece;
mod role;

use crate::error::Errors;
use crate::formatter::layout::{Placement, lay_out};
use crate::formatter::piece::{Piece, split};
use crate::formatter::role::{Role, space};
use crate::snippet;
use crate::source::SourceFile;
use crate::syntax::lexer::{Lexer, tokenize};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

const INDENT: &str = "    ";
/// 字下げの深さの上限。何重にも入れ子にしたソースから、巨大なファイルを作らないようにする
const MAX_INDENT: usize = 100;

/// 整形した行
#[derive(Default)]
struct Line {
    text: String,
    /// 行末のコメントと、ソースの中の桁
    comment: Option<(String, usize)>,
    /// 前に空行を入れるか
    is_spaced: bool,
}

/// `file`を整形した内容。`tokens`は、`file`の全てのトークンで、括弧が対応していなければならない
pub fn format(file: &SourceFile, tokens: &[Token]) -> String {
    let pieces = split(file, tokens);
    let mut lines = to_lines(file, &pieces, &lay_out(&pieces));
    align_comments(&mut lines);
    // 改行の書き方は、最初の行に合わせる
    let is_crlf = file
        .text
        .split('\n')
        .next()
        .is_some_and(|line| line.ends_with('\r'));
    let newline = if is_crlf && file.text.contains('\n') {
        "\r\n"
    } else {
        "\n"
    };
    let mut text = String::new();
    for line in lines {
        if line.is_spaced {
            text += newline;
        }
        text += &line.text;
        if let Some((comment, _)) = line.comment {
            text += &comment;
        }
        text += newline;
    }
    text
}

fn to_lines(file: &SourceFile, pieces: &[Piece], placements: &[Placement]) -> Vec<Line> {
    let mut lines = vec![Line::default()];
    let mut prev: Option<(&Piece, Role)> = None;
    for (i, (piece, placement)) in pieces.iter().zip(placements).enumerate() {
        let role = placement.role;
        if let Some(indent) = placement.indent {
            let is_block_begin = prev.is_none_or(|(_, prev)| matches!(prev, Role::Open(_)));
            if prev.is_some() {
                lines.push(Line::default());
            }
            let line = last(&mut lines);
            line.is_spaced =
                piece.newlines > 1 && !is_block_begin && !matches!(role, Role::Close(_));
            line.text = INDENT.repeat(indent.min(MAX_INDENT));
        }
        let line = last(&mut lines);
        let is_end = placements
            .get(i + 1)
            .is_none_or(|next| next.indent.is_some());
        if piece.is_line_comment() && is_end && placement.indent.is_none() {
            line.comment = Some((piece.text.to_string(), column(file, piece)));
        } else {
            if let (None, Some((prev, prev_role))) = (placement.indent, prev) {
                line.text += space([prev_role, role], prev, piece);
            }
            line.text += piece.text;
        }
        prev = Some((piece, role));
    }
    if pieces.is_empty() {
        lines.clear();
    }
    lines
}

/// `lines`は、空ではない
fn last(lines: &mut [Line]) -> &mut Line {
    let last = lines.len() - 1;
    &mut lines[last]
}

/// ソースの中で、`piece`の前にある文字の幅
fn column(file: &SourceFile, piece: &Piece) -> usize {
    let before = file.text.get(..piece.begin).unwrap_or_default();
    snippet::width(before.rsplit('\n').next().unwrap_or_default())
}

/// 行末のコメントの前に空白を入れる。ソースの中で、続く行のコメントの桁をそろえている場合は、整形した後もそろえる
fn align_comments(lines: &mut [Line]) {
    let column = |line: &Line| line.comment.as_ref().map(|(_, column)| *column);
    let groups = lines.chunk_by_mut(|line, next| {
        !next.is_spaced && column(line).is_some() && column(line) == column(next)
    });
    for group in groups {
        // 複数行の文字列の場合は、最後の行の幅になる
        let width = |line: &Line| snippet::width(line.text.rsplit('\n').next().unwrap_or_default());
        let max = group.iter().map(width).max().unwrap_or_default();
        for line in group.iter_mut().filter(|line| line.comment.is_some()) {
            line.text += &" ".repeat(max - width(line) + 1);
        }
    }
}

/// `formatted`が、`file`を整形したものとして正しいか。空白以外が変わっている場合は、`Err`で最初に違う行を返す
pub fn verify(file: &SourceFile, tokens: &[Token], formatted: &str) -> Result<(), usize> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let new_file = Rc::new(SourceFile {
        path: file.path.clone(),
        text: formatted.to_string(),
    });
    let new_tokens = tokenize(&mut Lexer::new(&new_file, Rc::clone(&errors)));
    let old = split(file, tokens);
    let new = split(&new_file, &new_tokens);
    let line_of = |piece: &Piece| 1 + file.text[..piece.begin].matches('\n').count();
    if errors.borrow().any_deny() {
        return Err(1);
    }
    let texts = old
        .iter()
        .zip(&new)
        .map(|(old, new)| (old, old.text == new.text));
    if let Some((old, _)) = texts.into_iter().find(|(_, is_same)| !is_same) {
        return Err(line_of(old));
    }
    if old.len() != new.len() {
        return Err(old.last().map_or(1, line_of));
    }
    // `> >`と`>>`は、同じトークンだが、意味が違う
    let roles = lay_out(&old).into_iter().zip(lay_out(&new));
    let different = roles.zip(&old).find(|((old, new), _)| old.role != new.role);
    different.map_or(Ok(()), |(_, old)| Err(line_of(old)))
}
