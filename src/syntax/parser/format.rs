//! `println!`などに渡す、書式文字列
//!
//! ```text
//! Placeholder :
//!     `{` Argument ? ( `:` Spec ) ? `}`
//! Argument :
//!     INTEGER | IDENTIFIER
//! Spec :
//!     ( FILL ? ( `<` | `^` | `>` ) ) ? `+` ? `#` ? `0` ? Count ? ( `.` Count ) ? ( `?` | `x` | `X` | `o` | `b` ) ?
//! Count :
//!     INTEGER | Argument `$`
//! ```

use crate::error::{Location, count_noun, e0000, supplied};
use crate::program::types::RefKind;
use crate::syntax::ast::{
    Align, Builtin, Count, FormatKind, FormatSpec, Node, NodeKind, UnaryOpKind,
};
use crate::syntax::builder::{
    new_builtin_call_node, new_empty_node, new_path_node, new_string_node, new_unary_op_node,
    new_variable_node,
};
use crate::syntax::lexer::is_variable_name;
use crate::syntax::parser::Parser;
use crate::syntax::token::Token;

/// 幅と桁数の上限。Rustと同じ
const MAX_COUNT: i32 = 65535;

#[derive(Debug, PartialEq)]
enum Piece {
    Text(String),
    /// `{name:>8}`
    Placeholder(Argument, Option<Spec>),
}

impl Piece {
    /// 引数の番号を書いているか
    fn has_number(&self) -> bool {
        let Piece::Placeholder(argument, spec) = self else {
            return false;
        };
        let counts = spec.iter().flat_map(|spec| [&spec.width, &spec.precision]);
        [argument]
            .into_iter()
            .chain(counts.flatten())
            .any(|argument| matches!(argument, Argument::Index(_)))
    }
}

/// 書式文字列から指定する引数
#[derive(Clone, Debug, PartialEq)]
enum Argument {
    /// `{}`
    Next,
    /// `{0}`
    Index(usize),
    /// `{name}`
    Variable(String),
}

/// `:`より後ろ。変数で指定した幅と桁数は、`width`と`precision`に入る
#[derive(Debug, PartialEq)]
struct Spec {
    spec: FormatSpec,
    width: Option<Argument>,
    precision: Option<Argument>,
}

/// 書式文字列のエラーと、直し方
type FormatError = (String, String);

impl<'a> Parser<'a> {
    /// 先頭の書式文字列を分解して、表示する値の並びに置き換える。
    /// 引数が1つだけの場合は、書式文字列でなくてもよい。マクロの呼び出しは、`begin`から始まる。
    /// 書いた順番に使わない引数がある場合は、先に計算して変数に入れる文を、`stmts`に加える
    ///
    /// e.g.
    /// - `"1+1={}", 2`   => `"1+1=", 2`
    /// - `"{{{name}}}"`  => `"{", name, "}"`
    /// - `1`             => `1`
    pub(super) fn expand_format(
        &mut self,
        args: Vec<Node<'a>>,
        begin: usize,
        stmts: &mut Vec<Node<'a>>,
    ) -> Vec<Node<'a>> {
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
        let mut pieces = match split_format(str) {
            Ok(pieces) => pieces,
            Err((message, help)) => {
                e0000(at, &message);
                at.help(&help);
                return vec![];
            }
        };
        let mut args = args.collect::<Vec<_>>();
        let is_numbered = pieces.iter().any(Piece::has_number);
        let uses = number_arguments(&mut pieces);
        if is_numbered {
            self.check_numbered_arguments(&args, &uses, format.token);
        } else if uses.len() != args.len() {
            let message = format!(
                "the format string has {} but {}",
                count_noun(uses.len(), "placeholder"),
                supplied(args.len(), "argument")
            );
            e0000(self.at(begin..self.idx), &message);
        }

        if uses.iter().copied().ne(0..args.len()) {
            for arg in &mut args {
                let is_literal = matches!(
                    arg.kind,
                    NodeKind::Integer { .. } | NodeKind::Float { .. } | NodeKind::String { .. }
                );
                if !is_literal {
                    // 表示するだけなので、値を移動しない
                    let token = arg.token;
                    let value = std::mem::replace(arg, new_empty_node());
                    let kind = UnaryOpKind::Ref(RefKind::Shared);
                    let value = new_unary_op_node(kind, value, token);
                    *arg = self.bind(value, stmts);
                }
            }
        }
        // 変数を使う場所は、書式文字列とみなす
        let end = std::mem::replace(&mut self.idx, begin + 4);
        let mut values = vec![];
        for piece in pieces {
            let (argument, spec) = match piece {
                Piece::Text(text) => {
                    values.push(new_string_node(&text, format.token));
                    continue;
                }
                Piece::Placeholder(argument, spec) => (argument, spec),
            };
            let value = self.find_argument(argument, &args, format.token);
            values.push(match spec {
                None => value,
                Some(Spec {
                    spec,
                    width,
                    precision,
                }) => {
                    let token = value.token;
                    let counts = [precision, width].into_iter().flatten();
                    let counts =
                        counts.map(|argument| self.find_argument(argument, &args, format.token));
                    let values = [value].into_iter().chain(counts).collect();
                    new_builtin_call_node(Builtin::Formatted(spec), values, token)
                }
            });
        }
        self.idx = end;
        values
    }

    /// `uses`の番号の引数があり、全ての引数を使っているかを調べる
    fn check_numbered_arguments(&self, args: &[Node], uses: &[usize], token: &[Token]) {
        if let Some(index) = uses.iter().find(|index| **index >= args.len()) {
            let message = format!(
                "the format string uses the argument {index}, but {}",
                supplied(args.len(), "argument")
            );
            let at = Location::new(&self.errors, token);
            e0000(at, &message);
            at.help("the arguments are numbered from 0");
        }
        for (i, arg) in args.iter().enumerate() {
            if !uses.contains(&i) {
                let at = Location::new(&self.errors, arg.token);
                e0000(at, "this argument is not used in the format string");
            }
        }
    }

    /// `argument`が指す値。書式文字列は`token`にある
    fn find_argument(
        &mut self,
        argument: Argument,
        args: &[Node<'a>],
        token: &'a [Token],
    ) -> Node<'a> {
        match argument {
            Argument::Index(index) => args.get(index).cloned().unwrap_or_else(new_empty_node),
            Argument::Next => new_empty_node(),
            Argument::Variable(name) => match self.find_variable(&name) {
                Some(obj) => new_variable_node(&obj, token),
                // 見つからない場合のエラーは、型検査で報告する
                None => new_path_node(self.path(vec![name]), token),
            },
        }
    }
}

/// `{}`を、番号で指定した形に置き換える。使う引数の番号を、計算する順番に返す
fn number_arguments(pieces: &mut [Piece]) -> Vec<usize> {
    let mut next = 0;
    let mut uses = vec![];
    for piece in pieces {
        let Piece::Placeholder(argument, spec) = piece else {
            continue;
        };
        if *argument == Argument::Next {
            *argument = Argument::Index(next);
            next += 1;
        }
        let counts = spec.iter().flat_map(|spec| [&spec.precision, &spec.width]);
        for argument in [&*argument].into_iter().chain(counts.flatten()) {
            if let Argument::Index(index) = argument {
                uses.push(*index);
            }
        }
    }
    uses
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
                pieces.push(parse_placeholder(&content)?);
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
    let (argument, spec) = match content.split_once(':') {
        Some((argument, spec)) => (argument.trim(), Some(spec)),
        None => (content.trim(), None),
    };
    let argument = if argument.is_empty() {
        Argument::Next
    } else {
        parse_argument(argument).ok_or_else(|| {
            (
                format!("expected the name of a variable in `{{}}`, found `{argument}`"),
                "pass the value as an argument, such as `println!(\"{}\", x + 1)`, or write `{{` to show `{`"
                    .to_string(),
            )
        })?
    };
    let spec = spec
        .map(|spec| parse_spec(spec.trim_end()))
        .transpose()?
        .filter(|spec| spec.spec != FormatSpec::default());
    Ok(Piece::Placeholder(argument, spec))
}

/// 引数の番号か、変数の名前
fn parse_argument(text: &str) -> Option<Argument> {
    if is_variable_name(text) {
        return Some(Argument::Variable(text.to_string()));
    }
    let is_index = !text.is_empty() && text.bytes().all(|c| c.is_ascii_digit());
    // 大きすぎる場合は、引数の数を超えていることを報告する
    is_index.then(|| Argument::Index(text.parse().unwrap_or(usize::MAX)))
}

/// `{:>8.2}`の、`:`より後ろ
fn parse_spec(text: &str) -> Result<Spec, FormatError> {
    let invalid = || {
        (
            format!("invalid format specifier: `{{:{text}}}`"),
            "write them in this order: `*>` to fill and align, `+`, `#`, `0`, the width, `.` and the precision, and one of `?`, `x`, `X`, `o` and `b`"
                .to_string(),
        )
    };
    let align = |c: char| match c {
        '<' => Some(Align::Left),
        '^' => Some(Align::Center),
        '>' => Some(Align::Right),
        _ => None,
    };
    let mut spec = FormatSpec::default();
    let mut chars = text.chars();
    let (first, second) = (chars.next(), chars.next());
    let mut rest = text;
    if let (Some(fill), Some(found)) = (first, second.and_then(align)) {
        let Ok(unit) = u16::try_from(u32::from(fill)) else {
            return Err((
                format!("the character to fill with must fit in `char` (16 bits): `{fill}`"),
                "use another character".to_string(),
            ));
        };
        (spec.fill, spec.align) = (unit, Some(found));
        rest = chars.as_str();
    } else if let Some(found) = first.and_then(align) {
        spec.align = Some(found);
        rest = &text[1..];
    }
    spec.has_plus = eat_char(&mut rest, '+');
    spec.is_alternate = eat_char(&mut rest, '#');
    // `{:0$}`は、0番目の引数で幅を指定する
    spec.has_zeros = !rest.starts_with("0$") && eat_char(&mut rest, '0');
    let width;
    (spec.width, width) = parse_count(&mut rest, "width")?;
    let mut precision = None;
    if eat_char(&mut rest, '.') {
        (spec.precision, precision) = parse_count(&mut rest, "precision")?;
        if spec.precision == Count::None {
            return Err(invalid());
        }
    }
    spec.kind = match rest {
        "" => FormatKind::Display,
        "x" => FormatKind::LowerHex,
        "X" => FormatKind::UpperHex,
        "o" => FormatKind::Octal,
        "b" => FormatKind::Binary,
        "?" if spec.has_plus || spec.has_zeros => {
            return Err((
                format!("`+` and `0` cannot be used with `?`: `{{:{text}}}`"),
                "remove `?` to show a number".to_string(),
            ));
        }
        "?" => FormatKind::Debug,
        _ => return Err(invalid()),
    };
    if spec.is_alternate && spec.kind == FormatKind::Display {
        return Err((
            format!("`#` requires `?`, `x`, `X`, `o` or `b`: `{{:{text}}}`"),
            "write `{:#?}` to show the contents of a value in multiple lines, or `{:#x}` to show `0x` before a hexadecimal number".to_string(),
        ));
    }
    Ok(Spec {
        spec,
        width,
        precision,
    })
}

fn eat_char(text: &mut &str, c: char) -> bool {
    match text.strip_prefix(c) {
        Some(rest) => {
            *text = rest;
            true
        }
        None => false,
    }
}

/// `text`の先頭にある、`8`か`width$`。`name`は、エラーに表示する名前
fn parse_count(text: &mut &str, name: &str) -> Result<(Count, Option<Argument>), FormatError> {
    if let Some((before, after)) = text.split_once('$')
        && let Some(argument) = parse_argument(before)
    {
        *text = after;
        return Ok((Count::Argument, Some(argument)));
    }
    let end = text
        .find(|c: char| !c.is_ascii_digit())
        .unwrap_or(text.len());
    let (digits, rest) = text.split_at(end);
    if digits.is_empty() {
        return Ok((Count::None, None));
    }
    let count = digits.parse::<i32>().ok();
    let count = count.filter(|count| *count <= MAX_COUNT);
    let count = count.ok_or_else(|| {
        (
            format!("the {name} must be at most {MAX_COUNT}: `{digits}`"),
            format!("pass a larger {name} as a variable, such as `{{:{name}$}}`"),
        )
    })?;
    *text = rest;
    Ok((Count::Literal(count), None))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn placeholder(argument: Argument) -> Piece {
        Piece::Placeholder(argument, None)
    }

    #[test]
    fn split() {
        let text = |text: &str| Piece::Text(text.to_string());
        let variable = |name: &str| placeholder(Argument::Variable(name.to_string()));
        let next = || placeholder(Argument::Next);
        let split = |format| split_format(format).unwrap();
        assert_eq!(split(""), [text("")]);
        assert_eq!(split("{{}}"), [text("{}")]);
        assert_eq!(split("{{{}}}"), [text("{"), next(), text("}")]);
        assert_eq!(split("{:}"), [next()]);
        assert_eq!(split("{0}"), [placeholder(Argument::Index(0))]);
        assert_eq!(
            split("{a}: {} { _b1 }{self}"),
            [
                variable("a"),
                text(": "),
                next(),
                text(" "),
                variable("_b1"),
                variable("self"),
            ]
        );
        for format in [
            "{",
            "}",
            "{a",
            "{}}",
            "{:+?}",
            "{:05?}",
            "{:?5}",
            "{a:y}",
            "{a.b}",
            "{if}",
            "{あ}",
            "{:-5}",
            "{:5+}",
            "{:.}",
            "{:5x5}",
            "{:😀>5}",
            "{:65536}",
            "{:.65536}",
            "{:a.b$}",
            "{:}<}",
            "{:x }}",
            "{:#}",
        ] {
            assert!(split_format(format).is_err(), "{format}");
        }
    }

    #[test]
    fn specs() {
        let spec = |text: &str| {
            let spec = parse_spec(text).unwrap();
            assert_eq!((&spec.width, &spec.precision), (&None, &None), "{text}");
            spec.spec
        };
        let default = FormatSpec::default();
        assert_eq!(spec(""), default);
        assert_eq!(
            spec("*^+#010.3X"),
            FormatSpec {
                kind: FormatKind::UpperHex,
                fill: u16::from(b'*'),
                align: Some(Align::Center),
                has_plus: true,
                is_alternate: true,
                has_zeros: true,
                width: Count::Literal(10),
                precision: Count::Literal(3),
            }
        );
        let align = |fill: char, align| FormatSpec {
            fill: fill as u16,
            align: Some(align),
            ..default
        };
        assert_eq!(spec("<"), align(' ', Align::Left));
        assert_eq!(spec("<<"), align('<', Align::Left));
        assert_eq!(spec("あ>"), align('あ', Align::Right));

        let spec = parse_spec("0$.b$b").unwrap();
        assert_eq!(spec.spec.kind, FormatKind::Binary);
        assert!(!spec.spec.has_zeros);
        assert_eq!(spec.width, Some(Argument::Index(0)));
        assert_eq!(spec.precision, Some(Argument::Variable("b".to_string())));
        let spec = parse_spec("0w$").unwrap();
        assert!(spec.spec.has_zeros);
        assert_eq!(spec.width, Some(Argument::Variable("w".to_string())));
    }

    #[test]
    fn uses() {
        let uses = |format| number_arguments(&mut split_format(format).unwrap());
        assert_eq!(uses("{} {a} {}"), [0, 1]);
        assert_eq!(uses("{1} {} {0} {}"), [1, 0, 0, 1]);
        assert_eq!(uses("{:1$.2$} {:a$}"), [0, 2, 1, 1]);
    }
}
