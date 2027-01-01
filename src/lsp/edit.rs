//! ファイルの編集。エディタに送って、適用してもらう

use crate::json::Json;
use crate::lsp::position::{Lines, Position, range_to_json};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

/// `range`にあるものを、`text`に置き換える
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TextEdit {
    pub range: [Position; 2],
    pub text: String,
}

impl TextEdit {
    pub fn to_json(&self) -> Json {
        Json::object([
            ("range", range_to_json(self.range)),
            ("newText", (&*self.text).into()),
        ])
    }
}

/// いくつかのファイルの編集
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Edits(
    /// キーは、`canonicalize`したパス。同じファイルの編集は、場所の順番に並べる。重なるものはない
    BTreeMap<PathBuf, Vec<TextEdit>>,
);

impl Edits {
    /// 前に加えたものと重なる場合は、加えずに`false`を返す。同じものは、2回加えてもよい
    pub fn add(&mut self, file: &Path, edit: TextEdit) -> bool {
        let edits = self.0.entry(file.to_path_buf()).or_default();
        if edits.contains(&edit) {
            return true;
        }
        let at = edits.partition_point(|other| other.range < edit.range);
        let begins_after = |other: &TextEdit| other.range[1] <= edit.range[0];
        let ends_before = |other: &TextEdit| edit.range[1] <= other.range[0];
        if !edits[..at].last().is_none_or(begins_after) || !edits.get(at).is_none_or(ends_before) {
            return false;
        }
        edits.insert(at, edit);
        true
    }

    pub fn iter(&self) -> impl Iterator<Item = (&PathBuf, &[TextEdit])> {
        self.0.iter().map(|(file, edits)| (file, &**edits))
    }

    pub fn of(&self, file: &Path) -> &[TextEdit] {
        self.0.get(file).map_or(&[], |edits| edits)
    }
}

/// `text`に`edits`を適用したもの。`edits`は、`Edits`と同じように並べる
pub fn apply(text: &str, edits: &[TextEdit]) -> String {
    let lines = Lines::new(text);
    let mut applied = String::new();
    let mut last = 0;
    for edit in edits {
        let [start, end] = edit.range.map(|position| lines.offset(position));
        applied.push_str(text.get(last..start).unwrap_or_default());
        applied.push_str(&edit.text);
        last = end.max(last);
    }
    applied.push_str(&text[last..]);
    applied
}

/// `old`を`new`に書き換える編集。変わらない行は含めない。同じ内容の場合は`None`
pub fn difference(old: &str, new: &str) -> Option<TextEdit> {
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
    Some(TextEdit {
        range: [prefix, old.len() - suffix].map(|offset| lines.position(offset)),
        text: new_rest[..new_rest.len() - suffix].to_string(),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn edit(start: (usize, usize), end: (usize, usize), text: &str) -> TextEdit {
        TextEdit {
            range: [start, end].map(|(line, character)| Position { line, character }),
            text: text.to_string(),
        }
    }

    #[test]
    fn differences() {
        for (old, new, expect) in [
            ("a\nb\n", "a\nb\n", None),
            ("a\n b\nc\n", "a\nb\nc\n", Some(edit((1, 0), (2, 0), "b\n"))),
            ("a\n\n\nb\n", "a\n\nb\n", Some(edit((2, 0), (3, 0), ""))),
            ("a\nb", "a\nb\n", Some(edit((1, 0), (1, 1), "b\n"))),
            ("", "a\n", Some(edit((0, 0), (0, 0), "a\n"))),
            ("a\r\n", "a\n", Some(edit((0, 0), (1, 0), "a\n"))),
        ] {
            let found = difference(old, new);
            assert_eq!(found, expect);
            assert_eq!(apply(old, found.as_slice()), new);
        }
    }

    #[test]
    fn several_edits() {
        let file = Path::new("a");
        let mut edits = Edits::default();
        assert!(edits.add(file, edit((1, 2), (1, 3), "xyz")));
        assert!(edits.add(file, edit((0, 0), (0, 1), "x")));
        assert!(edits.add(file, edit((1, 3), (1, 3), "!")));
        assert!(edits.add(file, edit((0, 0), (0, 1), "x")));
        for overlapping in [
            edit((0, 0), (0, 1), "y"),
            edit((0, 0), (0, 2), ""),
            edit((0, 1), (1, 3), ""),
            edit((1, 0), (2, 0), ""),
        ] {
            assert!(!edits.add(file, overlapping));
        }
        assert_eq!(edits.of(file).len(), 3);
        assert_eq!(apply("abc\n🐧d\n", edits.of(file)), "xbc\n🐧xyz!\n");
        assert_eq!(edits.of(Path::new("b")), []);
    }
}
