//! `println!`などに渡す、書式文字列

use crate::error::{Code, Location, count_noun, report_error, supplied};
use crate::program::types::RefKind;
use crate::syntax::ast::{
    Align, Builtin, Count, FormatKind, FormatSpec, Node, NodeKind, UnaryOpKind,
};
use crate::syntax::builder::{
    new_builtin_call_node, new_empty_node, new_path_node, new_string_node, new_unary_op_node,
    new_variable_node,
};
use crate::syntax::keyword::Keyword;
use crate::syntax::lexer::{self, is_variable_name};
use crate::syntax::parser::Parser;
use crate::syntax::token::{LiteralKind, Token, TokenKind};
use std::ops::Range;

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
    /// `{point.x + 1}`。式の次の文字を含む、書式文字列の値の中での位置
    Expression(Range<usize>),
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

/// 書式文字列の中に書けない式の直し方
const PASS_AS_ARGUMENT: &str =
    "pass the value as an argument, such as `println!(\"{}\", x + 1)`, or write `{{` to show `{`";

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
                report_error(at, Code::InvalidMacroArgs, message);
            }
            return vec![format];
        };
        let mut pieces = match split_format(str) {
            Ok(pieces) => pieces,
            Err((message, help)) => {
                report_error(at, Code::InvalidMacroArgs, &message);
                at.help(&help);
                return vec![];
            }
        };
        self.note_format(format.token);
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
            report_error(self.at(begin..self.idx), Code::InvalidMacroArgs, &message);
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
        let mut expressions = self.parse_embedded(&pieces, begin, format.token);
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
            let value = match argument {
                Argument::Expression(_) => expressions.next().unwrap_or_else(new_empty_node),
                argument => self.find_argument(argument, &args, format.token),
            };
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
            report_error(at, Code::InvalidMacroArgs, &message);
            at.help("the arguments are numbered from 0");
        }
        for (i, arg) in args.iter().enumerate() {
            if !uses.contains(&i) {
                let at = Location::new(&self.errors, arg.token);
                report_error(
                    at,
                    Code::InvalidMacroArgs,
                    "this argument is not used in the format string",
                );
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
            Argument::Next | Argument::Expression(_) => new_empty_node(),
            Argument::Variable(name) => match self.find_variable(&name) {
                Some(obj) => new_variable_node(&obj, token),
                // 見つからない場合のエラーは、型検査で報告する
                None => new_path_node(self.path(vec![name]), token),
            },
        }
    }
}

impl<'a> Parser<'a> {
    /// `pieces`の中の式。書式文字列は、`begin`から始まるマクロの呼び出しの中の、`token`にある
    fn parse_embedded(
        &mut self,
        pieces: &[Piece],
        begin: usize,
        token: &'a [Token],
    ) -> impl Iterator<Item = Node<'a>> + use<'a> {
        let ranges = pieces.iter().filter_map(|piece| match piece {
            Piece::Placeholder(Argument::Expression(range), _) => Some(range.clone()),
            _ => None,
        });
        let ranges = ranges.collect::<Vec<_>>();
        let mut nodes = vec![];
        if ranges.is_empty() {
            return nodes.into_iter();
        }
        let source = self.source;
        let mut idx = begin..self.idx;
        let idx =
            idx.find(|idx| matches!(token, [token] if std::ptr::eq(token, &self.tokens[*idx])));
        if let Some(idx) = idx
            && let Some(cell) = source.embedded.get(&idx)
        {
            let literal = &self.tokens[idx];
            let err_count = self.errors.borrow().err_count();
            let embedded =
                cell.get_or_init(|| lexer::tokenize_embedded(literal, &ranges, &self.errors));
            if self.errors.borrow().err_count() == err_count {
                nodes.extend(embedded.iter().map(|tokens| self.parse_expression(tokens)));
            }
        } else {
            let at = Location::new(&self.errors, token);
            report_error(
                at,
                Code::InvalidMacroArgs,
                "an expression can be used in `{}` only in a string literal",
            );
            at.help(PASS_AS_ARGUMENT);
        }
        nodes.into_iter()
    }

    /// 書式文字列の中の式。`tokens`は、その次の`}`か`:`と、`Eof`で終わる
    fn parse_expression(&mut self, tokens: &'a [Token]) -> Node<'a> {
        if let Err((i, message)) = check_expression(tokens) {
            let at = Location::new(&self.errors, tokens.get(i..=i).unwrap_or(tokens));
            report_error(at, Code::InvalidMacroArgs, &message);
            at.help(PASS_AS_ARGUMENT);
            return new_empty_node();
        }
        let outer_tokens = std::mem::replace(&mut self.tokens, tokens);
        let outer_idx = std::mem::replace(&mut self.idx, 0);
        let err_count = self.errors.borrow().err_count();
        let node = self.with_struct_expr(true, Self::parse_expr);
        let is_parsed = self.errors.borrow().err_count() == err_count;
        if is_parsed && self.idx + 2 != tokens.len() {
            let message = format!("unexpected `{}` in `{{}}`", self.token_kind());
            report_error(self.here(), Code::InvalidMacroArgs, &message);
            self.here().help(PASS_AS_ARGUMENT);
        }
        self.tokens = outer_tokens;
        self.idx = outer_idx;
        node
    }
}

/// 書式文字列の中に書ける式かを調べる。書けない場合は、そのトークンの番号と説明を返す
fn check_expression(tokens: &[Token]) -> Result<(), (usize, String)> {
    let end = tokens.len().saturating_sub(2);
    let end_text = tokens
        .get(end)
        .and_then(|token| token.file.text.get(token.bytes.clone()));
    if !matches!(end_text, Some("}" | ":")) {
        // 式の後ろが、`//`から始まるコメントになった
        return Err((end, "a comment cannot be used in `{}`".to_string()));
    }
    let mut opened = vec![];
    for (i, token) in tokens[..end].iter().enumerate() {
        let before = i.checked_sub(1).map(|i| &tokens[i].kind);
        let message = match &token.kind {
            TokenKind::Literal(LiteralKind::String(_)) => {
                "a string cannot be used in an expression in `{}`".to_string()
            }
            TokenKind::Or | TokenKind::OrOr if !before.is_some_and(ends_operand) => {
                "a closure cannot be used in `{}`".to_string()
            }
            // `>=`は、`>`と`=`の2つのトークンになる
            TokenKind::Assign
                if !matches!(&tokens[..i], [.., last] if last.kind == TokenKind::Gt)
                    || matches!(&tokens[..i], [.., a, _] if a.kind == TokenKind::Gt) =>
            {
                "a value cannot be assigned in `{}`".to_string()
            }
            TokenKind::PlusEq
            | TokenKind::MinusEq
            | TokenKind::StarEq
            | TokenKind::SlashEq
            | TokenKind::PercentEq
            | TokenKind::CaretEq
            | TokenKind::AndEq
            | TokenKind::OrEq
            | TokenKind::ShlEq
            | TokenKind::ShrEq => "a value cannot be assigned in `{}`".to_string(),
            TokenKind::Question => "`?` cannot be used in `{}`".to_string(),
            TokenKind::Keyword(keyword)
                if !matches!(
                    keyword,
                    Keyword::As
                        | Keyword::Crate
                        | Keyword::False
                        | Keyword::Mut
                        | Keyword::SelfLower
                        | Keyword::SelfUpper
                        | Keyword::Super
                        | Keyword::True
                ) =>
            {
                format!("`{keyword}` cannot be used in `{{}}`")
            }
            TokenKind::OpenDelim(delimiter) => {
                opened.push((*delimiter, i));
                continue;
            }
            TokenKind::CloseDelim(delimiter) => match opened.pop() {
                Some((open, _)) if open == *delimiter => continue,
                _ => format!("unexpected closing delimiter: `{}`", token.kind),
            },
            _ => continue,
        };
        return Err((i, message));
    }
    match opened.pop() {
        Some((_, i)) => Err((i, "unclosed delimiter".to_string())),
        None if end == 0 => Err((0, "expected an expression".to_string())),
        None => Ok(()),
    }
}

/// 値の後ろになるトークンか。その後ろの`|`は、クロージャではなく演算子になる
fn ends_operand(kind: &TokenKind) -> bool {
    matches!(
        kind,
        TokenKind::Identifier(_)
            | TokenKind::Underscore
            | TokenKind::Literal(_)
            | TokenKind::Type(_)
            | TokenKind::Keyword(_)
            | TokenKind::CloseDelim(_)
            | TokenKind::Gt
    )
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

/// 書式文字列として正しいか。式がある場合は`None`を返す
#[cfg(test)]
pub fn check_format(format: &str) -> Option<bool> {
    let pieces = split_format(format);
    let has_expression = pieces
        .iter()
        .flatten()
        .any(|piece| matches!(piece, Piece::Placeholder(Argument::Expression(_), _)));
    (!has_expression).then_some(pieces.is_ok())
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
    let chars = format.chars().collect::<Vec<_>>();
    let mut i = 0;
    while let Some(&c) = chars.get(i) {
        i += 1;
        match c {
            '{' | '}' if chars.get(i) == Some(&c) => {
                push_char(&mut pieces, c);
                i += 1;
            }
            '{' => {
                let (piece, end) = parse_placeholder(&chars, i)?.ok_or_else(|| unmatched('{'))?;
                pieces.push(piece);
                i = end + 1;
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

/// `begin`から始まる`{..}`の中と、`}`の位置。`}`がない場合は`None`を返す
fn parse_placeholder(chars: &[char], begin: usize) -> Result<Option<(Piece, usize)>, FormatError> {
    let Some(argument_end) = find_argument_end(chars, begin) else {
        return Ok(None);
    };
    let rest = &chars[argument_end..];
    let Some(end) = rest.iter().position(|c| *c == '}') else {
        return Ok(None);
    };
    let is_space = |i: &usize| chars[*i].is_whitespace();
    let argument_begin = begin + (begin..argument_end).take_while(is_space).count();
    let text = chars[argument_begin..argument_end]
        .iter()
        .collect::<String>();
    let text = text.trim_end();
    let argument = if text.is_empty() {
        Argument::Next
    } else if let Some(argument) = parse_argument(text) {
        argument
    } else if text
        .replace("'{'", "")
        .replace("'\"'", "")
        .contains(['{', '"'])
    {
        // `"{\"a\": 1}"`のように、`{`をそのまま書いた場合が多い
        let message = format!("expected a variable or an expression in `{{}}`, found `{text}`");
        return Err((message, PASS_AS_ARGUMENT.to_string()));
    } else {
        Argument::Expression(argument_begin..argument_end + 1)
    };
    let spec = rest[..end].iter().skip(1).collect::<String>();
    let spec = parse_spec(spec.trim_end())?;
    let spec = Some(spec).filter(|spec| spec.spec != FormatSpec::default());
    Ok(Some((
        Piece::Placeholder(argument, spec),
        argument_end + end,
    )))
}

/// `begin`から始まる引数の次にある、`}`か`:`の位置
fn find_argument_end(chars: &[char], begin: usize) -> Option<usize> {
    let mut depth = 0_usize;
    let mut i = begin;
    loop {
        match chars.get(i)? {
            '}' => return Some(i),
            ':' if depth == 0 => {
                if !is_path_separator(chars, begin, i) {
                    return Some(i);
                }
                i += 1;
            }
            // `')'`のような文字
            '\'' if chars.get(i + 2) == Some(&'\'') => i += 2,
            '(' | '[' => depth += 1,
            ')' | ']' => depth = depth.saturating_sub(1),
            _ => (),
        }
        i += 1;
    }
}

/// `i`番目の`:`が、`Color::Red`の`::`か。`{x::>5}`のように、`:`で埋める場合は`false`になる
fn is_path_separator(chars: &[char], begin: usize, i: usize) -> bool {
    let has_name = chars[begin..i].iter().any(|c| !c.is_whitespace());
    let is_fill = match (chars.get(i + 2), chars.get(i + 3)) {
        (Some('>' | '^'), _) => true,
        // `f::<i32>()`では、`<`の後ろに型がある
        (Some('<'), Some(c)) => matches!(c, '0'..='9' | '+' | '#' | '.' | '?' | '}'),
        _ => false,
    };
    has_name && chars.get(i + 1) == Some(&':') && !is_fill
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
            "{\"a\"}",
            "{a {}}",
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
