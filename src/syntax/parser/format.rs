//! `println!`などに渡す、書式文字列

use crate::error::{Location, count_noun, e0000, supplied};
use crate::syntax::ast::{Node, NodeKind};
use crate::syntax::builder::{new_empty_node, new_path_node, new_string_node, new_variable_node};
use crate::syntax::lexer::is_variable_name;
use crate::syntax::parser::Parser;

#[derive(Debug, PartialEq)]
enum Piece {
    Text(String),
    /// `{}`
    Argument,
    /// `{name}`
    Variable(String),
}

/// 書式文字列のエラーと、直し方
type FormatError = (String, String);

impl<'a> Parser<'a> {
    /// 先頭の書式文字列を分解して、表示する値の並びに置き換える。
    /// 引数が1つだけの場合は、書式文字列でなくてもよい。マクロの呼び出しは、`begin`から始まる
    ///
    /// e.g.
    /// - `"1+1={}", 2`   => `"1+1=", 2`
    /// - `"{{{name}}}"`  => `"{", name, "}"`
    /// - `1`             => `1`
    pub(super) fn expand_format(&mut self, args: Vec<Node<'a>>, begin: usize) -> Vec<Node<'a>> {
        let count = args.len();
        let mut args = args.into_iter();
        let Some(format) = args.next() else {
            return vec![];
        };
        let at = Location::new(&self.errors, format.token);
        let NodeKind::String { str, .. } = &format.kind else {
            if count > 1 {
                let message = "format argument must be a string literal";
                e0000(at, message);
            }
            return vec![format];
        };
        let pieces = match split_format(str) {
            Ok(pieces) => pieces,
            Err((message, help)) => {
                e0000(at, &message);
                at.help(&help);
                return vec![];
            }
        };
        let placeholders = pieces.iter().filter(|piece| **piece == Piece::Argument);
        let placeholders = placeholders.count();
        if placeholders != count - 1 {
            let message = format!(
                "the format string has {} but {}",
                count_noun(placeholders, "placeholder"),
                supplied(count - 1, "argument")
            );
            e0000(self.at(begin..self.idx), &message);
        }
        // 変数を使う場所は、書式文字列とみなす
        let end = std::mem::replace(&mut self.idx, begin + 4);
        let args = pieces
            .into_iter()
            .map(|piece| match piece {
                Piece::Text(text) => new_string_node(&text, format.token),
                Piece::Argument => args.next().unwrap_or_else(new_empty_node),
                Piece::Variable(name) => match self.find_variable(&name) {
                    Some(obj) => new_variable_node(&obj, format.token),
                    // 見つからない場合のエラーは、型検査で報告する
                    None => new_path_node(self.path(vec![name]), format.token),
                },
            })
            .collect();
        self.idx = end;
        args
    }
}

fn split_format(format: &str) -> Result<Vec<Piece>, FormatError> {
    fn push_char(pieces: &mut Vec<Piece>, c: char) {
        if let Some(Piece::Text(text)) = pieces.last_mut() {
            text.push(c);
        } else {
            pieces.push(Piece::Text(c.to_string()));
        }
    }
    let unmatched = |c: char| {
        (
            format!("invalid format string: unmatched `{c}` found"),
            format!("write `{c}{c}` to show `{c}`"),
        )
    };
    let mut pieces = vec![];
    let mut chars = format.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            '{' | '}' if chars.next_if_eq(&c).is_some() => push_char(&mut pieces, c),
            '{' => {
                let mut content = String::new();
                loop {
                    match chars.next() {
                        Some('}') => break,
                        Some(c) => content.push(c),
                        None => return Err(unmatched('{')),
                    }
                }
                pieces.push(parse_placeholder(content.trim())?);
            }
            '}' => return Err(unmatched('}')),
            _ => push_char(&mut pieces, c),
        }
    }
    if pieces.is_empty() {
        pieces.push(Piece::Text(String::new()));
    }
    Ok(pieces)
}

/// `{..}`の中
fn parse_placeholder(content: &str) -> Result<Piece, FormatError> {
    if content.is_empty() {
        Ok(Piece::Argument)
    } else if is_variable_name(content) {
        Ok(Piece::Variable(content.to_string()))
    } else if content.chars().all(|c| c.is_ascii_digit()) {
        Err((
            format!("the position of an argument `{{{content}}}` is not supported yet"),
            "write `{}`, and pass the arguments in order".to_string(),
        ))
    } else if content.contains(':') {
        Err((
            format!("the format specifier `{{{content}}}` is not supported yet"),
            "convert the value to `string` with `ToString(..)` of .NET, or write `{{` to show `{`"
                .to_string(),
        ))
    } else {
        Err((
            format!("expected the name of a variable in `{{}}`, found `{content}`"),
            "pass the value as an argument, such as `println!(\"{}\", x + 1)`, or write `{{` to show `{`"
                .to_string(),
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn split() {
        let text = |text: &str| Piece::Text(text.to_string());
        let variable = |name: &str| Piece::Variable(name.to_string());
        let split = |format| split_format(format).unwrap();
        assert_eq!(split(""), [text("")]);
        assert_eq!(split("{{}}"), [text("{}")]);
        assert_eq!(split("{{{}}}"), [text("{"), Piece::Argument, text("}")]);
        assert_eq!(
            split("{a}: {} { _b1 }{self}"),
            [
                variable("a"),
                text(": "),
                Piece::Argument,
                text(" "),
                variable("_b1"),
                variable("self"),
            ]
        );
        for format in [
            "{", "}", "{a", "{}}", "{0}", "{:?}", "{a:x}", "{a.b}", "{if}", "{あ}",
        ] {
            assert!(split_format(format).is_err(), "{format}");
        }
    }
}
