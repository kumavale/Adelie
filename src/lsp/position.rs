//! ファイルの中の位置。エディタとは、行と、UTF-16で数えた文字の位置でやり取りする

use crate::json::Json;
use std::ops::Range;

/// それぞれの行の先頭の、バイト単位の位置
pub struct Lines<'a> {
    text: &'a str,
    starts: Vec<usize>,
}

impl<'a> Lines<'a> {
    pub fn new(text: &'a str) -> Self {
        let bytes = text.as_bytes();
        let is_end = |&(i, b): &(usize, &u8)| {
            *b == b'\n' || (*b == b'\r' && bytes.get(i + 1) != Some(&b'\n'))
        };
        let ends = bytes.iter().enumerate().filter(is_end);
        let starts = [0].into_iter().chain(ends.map(|(i, _)| i + 1)).collect();
        Lines { text, starts }
    }

    /// `position`の、バイト単位の位置。行や文字が足りない場合は、その直前までの位置になる
    pub fn offset(&self, position: Position) -> usize {
        let Some(&start) = self.starts.get(position.line) else {
            return self.text.len();
        };
        let line = self.text[start..].split(['\r', '\n']).next();
        let mut character = 0;
        let rest = line.unwrap_or_default().char_indices().find(|(_, c)| {
            character += c.len_utf16();
            character > position.character
        });
        start + rest.map_or(line.unwrap_or_default().len(), |(i, _)| i)
    }

    /// `offset`が文字の途中にある場合は、その文字の先頭の位置になる
    pub fn position(&self, offset: usize) -> Position {
        let offset = self.text.floor_char_boundary(offset);
        let line = self.starts.partition_point(|start| *start <= offset) - 1;
        let character = self.text[self.starts[line]..offset].encode_utf16().count();
        Position { line, character }
    }

    /// 空の範囲は、その直前の文字にする。ファイルの終わりなど、エディタで見えない場所を指さないようにするため
    pub fn visible_range(&self, bytes: &Range<usize>) -> [Position; 2] {
        let before = &self.text[..self.text.floor_char_boundary(bytes.start)];
        let Range { start, end } = match before.trim_end().char_indices().last() {
            Some((i, c)) if bytes.is_empty() => i..i + c.len_utf8(),
            _ => bytes.clone(),
        };
        [self.position(start), self.position(end)]
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
pub struct Position {
    /// 先頭の行は0になる
    pub line: usize,
    pub character: usize,
}

impl Position {
    pub fn from_json(json: &Json) -> Option<Self> {
        Some(Position {
            line: json.get("line")?.as_index()?,
            character: json.get("character")?.as_index()?,
        })
    }
}

pub fn range_to_json([start, end]: [Position; 2]) -> Json {
    let to_json = |position: Position| {
        Json::object([
            ("line", position.line.into()),
            ("character", position.character.into()),
        ])
    };
    Json::object([("start", to_json(start)), ("end", to_json(end))])
}

/// `old`を`new`に書き換える編集。変わらない行は含めない。同じ内容の場合は`None`
pub fn edit(old: &str, new: &str) -> Option<Json> {
    if old == new {
        return None;
    }
    let same_lines = |(old, new): &(&str, &str)| old == new;
    let prefix = (old.split_inclusive('\n').zip(new.split_inclusive('\n')))
        .take_while(same_lines)
        .map(|(line, _)| line.len())
        .sum::<usize>();
    let (old_rest, new_rest) = (&old[prefix..], &new[prefix..]);
    let suffix = (old_rest.split_inclusive('\n').rev())
        .zip(new_rest.split_inclusive('\n').rev())
        .take_while(same_lines)
        .map(|(line, _)| line.len())
        .sum::<usize>();
    let lines = Lines::new(old);
    let range = [prefix, old.len() - suffix].map(|offset| lines.position(offset));
    let text = &new_rest[..new_rest.len() - suffix];
    Some(Json::object([
        ("range", range_to_json(range)),
        ("newText", text.into()),
    ]))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// 範囲の外の位置も、文字の途中の位置も、使える位置になる
    #[test]
    fn offsets() {
        let text = "ab\r\nあ𠮷c\n";
        let lines = Lines::new(text);
        let offset = |line, character| lines.offset(Position { line, character });
        assert_eq!(
            [0, 1, 2, 3, 9].map(|character| offset(0, character)),
            [0, 1, 2, 2, 2]
        );
        assert_eq!(
            [0, 1, 2, 3, 4, 5].map(|i| offset(1, i)),
            [4, 7, 7, 11, 12, 12]
        );
        assert_eq!([offset(2, 0), offset(2, 5), offset(9, 0)], [13; 3]);
        for (i, _) in text.char_indices().filter(|(_, c)| *c != '\n') {
            assert_eq!(lines.offset(lines.position(i)), i);
        }
    }

    #[test]
    fn positions() {
        let text = "aあ🐧b\r\n\r\nc\rd\n";
        let lines = Lines::new(text);
        for (offset, line, character) in [
            (0, 0, 0),
            (1, 0, 1),
            (3, 0, 1),
            (4, 0, 2),
            (8, 0, 4),
            (9, 0, 5),
            (11, 1, 0),
            (13, 2, 0),
            (15, 3, 0),
            (17, 4, 0),
            (100, 4, 0),
        ] {
            assert_eq!(
                lines.position(offset),
                Position { line, character },
                "{offset}"
            );
        }
    }

    #[test]
    fn visible_ranges() {
        let at = |line, character| Position { line, character };
        let lines = Lines::new("fn あ\r\n\r\n");
        assert_eq!(lines.visible_range(&(3..6)), [at(0, 3), at(0, 4)]);
        assert_eq!(lines.visible_range(&(10..10)), [at(0, 3), at(0, 4)]);
        assert_eq!(lines.visible_range(&(0..0)), [at(0, 0), at(0, 0)]);
        assert_eq!(Lines::new("").visible_range(&(0..0)), [at(0, 0); 2]);
        assert_eq!(Lines::new("\n ").visible_range(&(2..2)), [at(1, 1); 2]);
    }

    #[test]
    fn edits() {
        let edit = |old, new| edit(old, new).map(|json| json.to_string());
        let expect = |start: (usize, usize), end: (usize, usize), text: &str| {
            Some(format!(
                "{{\"range\":{{\"start\":{{\"line\":{},\"character\":{}}},\"end\":{{\"line\":{},\"character\":{}}}}},\"newText\":{}}}",
                start.0,
                start.1,
                end.0,
                end.1,
                Json::from(text)
            ))
        };
        assert_eq!(edit("a\nb\n", "a\nb\n"), None);
        assert_eq!(
            edit("a\n b\nc\n", "a\nb\nc\n"),
            expect((1, 0), (2, 0), "b\n")
        );
        assert_eq!(edit("a\n\n\nb\n", "a\n\nb\n"), expect((2, 0), (3, 0), ""));
        assert_eq!(edit("a\nb", "a\nb\n"), expect((1, 0), (1, 1), "b\n"));
        assert_eq!(edit("", "a\n"), expect((0, 0), (0, 0), "a\n"));
        assert_eq!(edit("a\r\n", "a\n"), expect((0, 0), (1, 0), "a\n"));
    }
}
