//! 字句解析

use crate::error::{Code, Errors, Location, is_bidi_control, report_error};
use crate::program::types::{Float, Numeric};
use crate::source::SourceFile;
use crate::syntax::keyword::{KEYWORDS, Keyword};
use crate::syntax::token::{Delimiter, LiteralKind, Primitive, Token, TokenKind};
use std::cell::RefCell;
use std::ops::Range;
use std::rc::Rc;

/// 記号。先頭が同じものは、長いものを先に書く。
/// `Box<Box<i32>>`を解析できるように、`>`で始まる演算子は1文字ずつに分けて、構文解析でまとめる
const SYMBOLS: &[(&str, TokenKind)] = &[
    ("+=", TokenKind::PlusEq),
    ("+", TokenKind::Plus),
    ("-=", TokenKind::MinusEq),
    ("->", TokenKind::RArrow),
    ("-", TokenKind::Minus),
    ("*=", TokenKind::StarEq),
    ("*", TokenKind::Star),
    ("/=", TokenKind::SlashEq),
    ("/", TokenKind::Slash),
    ("%=", TokenKind::PercentEq),
    ("%", TokenKind::Percent),
    ("^=", TokenKind::CaretEq),
    ("^", TokenKind::Caret),
    ("&=", TokenKind::AndEq),
    ("&&", TokenKind::AndAnd),
    ("&", TokenKind::And),
    ("|=", TokenKind::OrEq),
    ("||", TokenKind::OrOr),
    ("|", TokenKind::Or),
    ("==", TokenKind::EqEq),
    ("=>", TokenKind::FatArrow),
    ("=", TokenKind::Assign),
    ("<<=", TokenKind::ShlEq),
    ("<<", TokenKind::Shl),
    ("<=", TokenKind::Le),
    ("<", TokenKind::Lt),
    (">", TokenKind::Gt),
    ("!=", TokenKind::Ne),
    ("!", TokenKind::Not),
    ("(", TokenKind::OpenDelim(Delimiter::Parenthesis)),
    (")", TokenKind::CloseDelim(Delimiter::Parenthesis)),
    ("{", TokenKind::OpenDelim(Delimiter::Brace)),
    ("}", TokenKind::CloseDelim(Delimiter::Brace)),
    ("[", TokenKind::OpenDelim(Delimiter::Bracket)),
    ("]", TokenKind::CloseDelim(Delimiter::Bracket)),
    ("#", TokenKind::Pound),
    ("?", TokenKind::Question),
    ("@", TokenKind::At),
    ("...", TokenKind::DotDotDot),
    ("..<=", TokenKind::DotDotLe),
    ("..<", TokenKind::DotDotLt),
    ("..=", TokenKind::DotDotEq),
    ("..", TokenKind::DotDot),
    (".", TokenKind::Dot),
    (",", TokenKind::Comma),
    (";", TokenKind::Semi),
    ("::", TokenKind::PathSep),
    (":", TokenKind::Colon),
];

/// 空白を入れずに続けて書くと、別のトークンになるか
pub fn is_joined(left: &str, right: &str) -> bool {
    let joins = |symbol: &str| {
        symbol
            .strip_prefix(left)
            .is_some_and(|rest| !rest.is_empty() && right.starts_with(rest))
    };
    left.ends_with(is_ident_char) && right.starts_with(is_ident_char)
        || (left, right) == (".", "ctor")
        || SYMBOLS.iter().any(|(symbol, _)| joins(symbol))
}

/// 変数として使える名前か。`self`も含む
pub fn is_variable_name(name: &str) -> bool {
    name.chars().all(is_ident_char)
        && name.starts_with(|c: char| !c.is_ascii_digit())
        && (name == "self" || reserved_word(name).is_none())
}

/// 識別子と同じ形をしているが、特別な意味を持つもの
fn reserved_word(ident: &str) -> Option<TokenKind> {
    if let Some(ty) = Numeric::from_name(ident) {
        return Some(TokenKind::Type(Primitive::Numeric(ty)));
    }
    if let Some((_, keyword)) = KEYWORDS.iter().find(|(name, _)| *name == ident) {
        return Some(TokenKind::Keyword(*keyword));
    }
    Some(match ident {
        "_" => TokenKind::Underscore,
        "f32" => TokenKind::Type(Primitive::Float(Float::F32)),
        "f64" => TokenKind::Type(Primitive::Float(Float::F64)),
        "bool" => TokenKind::Type(Primitive::Bool),
        "char" => TokenKind::Type(Primitive::Char),
        "string" => TokenKind::Type(Primitive::String),
        _ => return None,
    })
}

/// 名前の長さの上限。.NETのライブラリの名前よりも、十分に長い
const MAX_IDENT_LEN: usize = 255;

fn is_ident_char(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_'
}

/// 文字の位置
#[derive(Clone, Copy)]
struct Position {
    line: usize,   // 1から始まる
    col: usize,    // 0から始まる
    offset: usize, // バイト単位の位置
}

pub struct Lexer {
    file: Rc<SourceFile>,
    errors: Rc<RefCell<Errors>>,
    chars: Vec<char>,
    idx: usize,
    position: Position,
    /// 最後に読んだトークンが`.`か
    is_after_dot: bool,
    /// 文字列を読む時に、値のそれぞれの文字を書いた場所を入れる。`chars`の中の位置との組
    origins: Option<Vec<(usize, Position)>>,
    /// 閉じていない文字列が、行末で終わることにするか
    ends_at_line: bool,
}

impl Lexer {
    pub fn new(file: &Rc<SourceFile>, errors: Rc<RefCell<Errors>>) -> Self {
        let begin = Position {
            line: 1,
            col: 0,
            offset: 0,
        };
        Lexer::starting_at(file, errors, file.text.chars().collect(), begin)
    }

    /// `file`の、`position`から始まる`chars`だけを読む
    fn starting_at(
        file: &Rc<SourceFile>,
        errors: Rc<RefCell<Errors>>,
        chars: Vec<char>,
        position: Position,
    ) -> Self {
        Lexer {
            file: Rc::clone(file),
            errors,
            chars,
            idx: 0,
            position,
            is_after_dot: false,
            origins: None,
            ends_at_line: false,
        }
    }

    /// 書きかけの文字列の後ろにある行も、トークンに分けられるようにする
    pub fn end_strings_at_line(self) -> Self {
        Lexer {
            ends_at_line: true,
            ..self
        }
    }

    /// 次に読む文字の場所を、文字列の値の、次の文字を書いた場所として記録する
    fn record_origin(&mut self) {
        let origin = (self.idx, self.position);
        if let Some(origins) = &mut self.origins {
            origins.push(origin);
        }
    }

    /// `n`文字先の文字。`0`の場合は、次に読む文字
    fn peek(&self, n: usize) -> Option<char> {
        self.chars.get(self.idx + n).copied()
    }

    /// 1文字読む
    fn bump(&mut self) -> Option<char> {
        let c = self.peek(0)?;
        let begin = self.position;
        self.idx += 1;
        self.position.offset += c.len_utf8();
        if c == '\n' {
            self.position.line += 1;
            self.position.col = 0;
        } else {
            self.position.col += 1;
        }
        if is_bidi_control(c) {
            let code = c as u32;
            self.error(
                begin,
                Code::InvalidLiteral,
                &format!(
                    "the character U+{code:04X} changes the direction of the text, so it can hide what the code does"
                ),
            );
            Location::new(&self.errors, &[]).help(&format!(
                "remove it, or write it as `\\u{{{code:04x}}}` in a string"
            ));
        }
        Some(c)
    }

    /// 次が`s`の場合は、読んで`true`を返す
    fn eat(&mut self, s: &str) -> bool {
        let is_matched = s.chars().enumerate().all(|(i, c)| self.peek(i) == Some(c));
        if is_matched {
            s.chars().for_each(|_| {
                self.bump();
            });
        }
        is_matched
    }

    /// 条件に合う文字が続く間、読む
    fn read_while(&mut self, is_matched: impl Fn(char) -> bool) -> String {
        let begin = self.idx;
        self.skip_while(is_matched);
        self.chars[begin..self.idx].iter().collect()
    }

    /// 条件に合う文字が続く間、読み飛ばす
    fn skip_while(&mut self, is_matched: impl Fn(char) -> bool) {
        while self.peek(0).is_some_and(&is_matched) {
            self.bump();
        }
    }

    /// `begin`から、最後に読んだ文字までのトークン。複数行にまたがる場合は、最初の行の行末までになる
    fn token(&self, kind: TokenKind, begin: Position) -> Token {
        let end = if self.position.line == begin.line {
            self.position.col
        } else {
            self.file
                .text
                .lines()
                .nth(begin.line - 1)
                .unwrap_or_default()
                .chars()
                .count()
        };
        Token {
            kind,
            cur: begin.col..end.max(begin.col + 1),
            line: begin.line,
            file: Rc::clone(&self.file),
            bytes: begin.offset..self.position.offset,
        }
    }

    #[track_caller]
    fn error(&self, begin: Position, code: Code, message: &str) {
        let token = self.token(TokenKind::Unknown(String::new()), begin);
        report_error(Location::new(&self.errors, &[token]), code, message);
    }

    fn next_token(&mut self) -> Token {
        self.skip_whitespace_and_comments();
        let begin = self.position;
        let kind = match self.peek(0) {
            None => TokenKind::Eof,
            // `t.0`や`t.0.1`の数字は、タプルのフィールドの名前になる
            Some('0'..='9') if self.is_after_dot => {
                TokenKind::Identifier(self.read_while(|c| c.is_ascii_digit()))
            }
            Some('0'..='9') => self.read_number(),
            Some('r') if self.is_raw_string() => self.read_raw_string(),
            Some('b') if self.peek(1) == Some('\'') => self.read_byte(),
            Some('b') if self.peek(1) == Some('"') => {
                self.bump();
                let string = self.read_string();
                self.error(
                    begin,
                    Code::InvalidLiteral,
                    "a string of bytes cannot be written with `b`",
                );
                Location::new(&self.errors, &[])
                    .help("write an array of bytes, such as `[b'a', b'b']`");
                string
            }
            Some('\'') => self.read_label().unwrap_or_else(|| self.read_char()),
            Some('"') => self.read_string(),
            Some(c) if is_ident_char(c) => {
                let ident = self.read_while(is_ident_char);
                if ident.len() > MAX_IDENT_LEN {
                    self.error(
                        begin,
                        Code::LimitExceeded,
                        &format!("a name can have at most {MAX_IDENT_LEN} characters"),
                    );
                }
                reserved_word(&ident).unwrap_or(TokenKind::Identifier(ident))
            }
            Some(c) => self.read_symbol().unwrap_or_else(|| {
                self.bump();
                TokenKind::Unknown(c.to_string())
            }),
        };
        self.is_after_dot = kind == TokenKind::Dot;
        self.token(kind, begin)
    }

    // TODO: TokenKind::Comment
    fn skip_whitespace_and_comments(&mut self) {
        loop {
            self.skip_while(char::is_whitespace);
            let begin = self.position;
            if self.eat("//") {
                self.skip_while(|c| c != '\n');
            } else if self.eat("/*") {
                // コメントの中のコメントの深さ
                let mut depth = 1;
                while depth > 0 {
                    if self.eat("/*") {
                        depth += 1;
                    } else if self.eat("*/") {
                        depth -= 1;
                    } else if self.bump().is_none() {
                        self.error(begin, Code::UnclosedDelimiter, "unterminated block comment");
                        return;
                    }
                }
            } else {
                return;
            }
        }
    }

    fn read_symbol(&mut self) -> Option<TokenKind> {
        if !self.peek(".ctor".len()).is_some_and(is_ident_char) && self.eat(".ctor") {
            return Some(TokenKind::Keyword(Keyword::Ctor));
        }
        SYMBOLS
            .iter()
            .find(|(symbol, _)| self.eat(symbol))
            .map(|(_, kind)| kind.clone())
    }

    /// `_`で区切った数字を、`_`を除いて読む
    fn read_digits(&mut self, radix: u32) -> String {
        let mut digits = self.read_while(|c| c.is_digit(radix) || c == '_');
        digits.retain(|c| c != '_');
        digits
    }

    fn read_number(&mut self) -> TokenKind {
        let begin = self.position;
        let radix = match (self.peek(0), self.peek(1)) {
            (Some('0'), Some('x')) => 16,
            (Some('0'), Some('o')) => 8,
            (Some('0'), Some('b')) => 2,
            (Some('0'), Some('X' | 'O' | 'B')) => {
                self.skip_while(is_ident_char);
                self.error(
                    begin,
                    Code::InvalidLiteral,
                    "the prefix of a number must be written in lowercase",
                );
                return TokenKind::Literal(LiteralKind::Integer(0));
            }
            _ => 10,
        };
        if radix != 10 {
            self.bump();
            self.bump();
        }
        let mut num = self.read_digits(radix);
        if radix == 10 {
            // `1.max(2)`は、整数のメソッドの呼び出しになる。`1..<=9`は、整数の範囲になる
            let is_integer = self
                .peek(1)
                .is_some_and(|c| c.is_ascii_alphabetic() || matches!(c, '_' | '.'));
            let has_point = !is_integer && self.eat(".");
            if has_point {
                num.push('.');
                num.push_str(&self.read_digits(radix));
            }
            let exponent = self.read_exponent();
            if has_point || exponent.is_some() {
                num.extend(exponent);
                return TokenKind::Literal(LiteralKind::Float(num));
            }
        } else if self.peek(0).is_some_and(|c| c.is_ascii_digit()) {
            self.skip_while(is_ident_char);
            self.error(
                begin,
                Code::InvalidLiteral,
                &format!(
                    "the digits of this number must be from `0` to `{}`",
                    radix - 1
                ),
            );
            num = "0".to_string();
        } else if num.is_empty() {
            self.error(
                begin,
                Code::InvalidLiteral,
                "expected digits after the prefix of the number",
            );
            num.push('0');
        }
        let num = i128::from_str_radix(&num, radix).unwrap_or_else(|_| {
            self.error(begin, Code::InvalidLiteral, "integer literal is too large");
            0
        });
        TokenKind::Literal(LiteralKind::Integer(num))
    }

    /// `1.5e-3`の、`e-3`の部分
    fn read_exponent(&mut self) -> Option<String> {
        if !matches!(self.peek(0), Some('e' | 'E')) {
            return None;
        }
        let has_sign = matches!(self.peek(1), Some('+' | '-'));
        let digit = self.peek(1 + usize::from(has_sign));
        if !digit.is_some_and(|c| c.is_ascii_digit()) {
            return None;
        }
        let mut exponent = String::from("e");
        self.bump();
        if has_sign {
            exponent.extend(self.bump());
        }
        exponent.push_str(&self.read_digits(10));
        Some(exponent)
    }

    /// `'a`のような、ループの名前。`'a'`のように閉じている場合は、文字なので`None`を返す
    fn read_label(&mut self) -> Option<TokenKind> {
        let len = (1..)
            .take_while(|i| self.peek(*i).is_some_and(is_ident_char))
            .count();
        if len == 0
            || self.peek(1).is_some_and(|c| c.is_ascii_digit())
            || self.peek(len + 1) == Some('\'')
        {
            return None;
        }
        self.bump();
        Some(TokenKind::Label(self.read_while(is_ident_char)))
    }

    fn read_char(&mut self) -> TokenKind {
        let begin = self.position;
        let c = match self.read_quoted('\'').map(|s| s.parse::<char>()) {
            Some(Ok(c)) => {
                if c.len_utf16() != 1 {
                    self.error(
                        begin,
                        Code::InvalidLiteral,
                        &format!("character literal `{c}` does not fit in `char` (16 bits)"),
                    );
                }
                c
            }
            Some(Err(_)) => {
                self.error(
                    begin,
                    Code::InvalidLiteral,
                    "character literal must contain exactly one character",
                );
                self.suggest_string();
                ' '
            }
            None => {
                self.error(
                    begin,
                    Code::UnclosedDelimiter,
                    "unterminated character literal",
                );
                self.suggest_string();
                ' '
            }
        };
        TokenKind::Literal(LiteralKind::Char(c))
    }

    /// 文字列を`'`で囲む言語もあるので、最後に報告した文字のエラーに、文字列の書き方を加える
    fn suggest_string(&self) {
        Location::new(&self.errors, &[]).help("write a string with `\"`: `\"abc\"`");
    }

    /// `b'a'`
    fn read_byte(&mut self) -> TokenKind {
        let begin = self.position;
        self.bump();
        let TokenKind::Literal(LiteralKind::Char(c)) = self.read_char() else {
            unreachable!();
        };
        if !c.is_ascii() {
            self.error(
                begin,
                Code::InvalidLiteral,
                &format!("a character after `b` must be ASCII, but `{c}` is not"),
            );
            Location::new(&self.errors, &[]).help("write the number of the byte, such as `0xff`");
        }
        let byte = if c.is_ascii() { c as u8 } else { 0 };
        TokenKind::Literal(LiteralKind::Byte(byte))
    }

    /// 次にある`r`が、`r"a"`や`r#"a"#`の始まりか
    fn is_raw_string(&self) -> bool {
        let count = self.count_hashes(1);
        self.peek(1 + count) == Some('"')
    }

    /// `n`文字先から続く、`#`の数
    fn count_hashes(&self, n: usize) -> usize {
        (n..).take_while(|i| self.peek(*i) == Some('#')).count()
    }

    /// `\`をそのままの文字として扱う文字列。前と同じ数の`#`が付いた`"`で終わる
    fn read_raw_string(&mut self) -> TokenKind {
        let begin = self.position;
        self.bump();
        let hashes = self.count_hashes(0);
        (0..=hashes).for_each(|_| {
            self.bump();
        });
        let mut s = String::new();
        loop {
            match self.peek(0) {
                Some('"') if self.count_hashes(1) >= hashes => {
                    (0..=hashes).for_each(|_| {
                        self.bump();
                    });
                    break;
                }
                // 改行は`\n`に統一する
                Some('\r') if self.peek(1) == Some('\n') => {
                    self.bump();
                }
                Some(c) => {
                    self.record_origin();
                    self.bump();
                    s.push(c);
                }
                None => {
                    self.error(begin, Code::UnclosedDelimiter, "unterminated raw string");
                    Location::new(&self.errors, &[])
                        .help(&format!("write `\"{}` at the end", "#".repeat(hashes)));
                    s.clear();
                    break;
                }
            }
        }
        TokenKind::Literal(LiteralKind::String(s))
    }

    fn read_string(&mut self) -> TokenKind {
        let begin = self.position;
        let s = self.read_quoted('"').unwrap_or_else(|| {
            self.error(
                begin,
                Code::UnclosedDelimiter,
                "unterminated double quote string",
            );
            String::new()
        });
        TokenKind::Literal(LiteralKind::String(s))
    }

    /// `quote`で囲まれた文字列を読む。閉じていない場合は`None`を返す
    fn read_quoted(&mut self, quote: char) -> Option<String> {
        let mut s = String::new();
        self.bump();
        loop {
            // 文字は、行の途中で終わる。行末の`\`も使えない
            let is_escaped = self.peek(0) == Some('\\');
            let is_line_end = matches!(self.peek(usize::from(is_escaped)), Some('\r' | '\n'));
            if (quote == '\'' || self.ends_at_line) && is_line_end {
                return None;
            }
            let begin = self.position;
            let count = s.len();
            self.record_origin();
            match self.bump()? {
                '\\' => s.extend(self.read_escape(begin)),
                '\r' if self.peek(0) == Some('\n') => (), // 改行は`\n`に統一する
                c if c == quote => return Some(s),
                c => s.push(c),
            }
            if s.len() == count
                && let Some(origins) = &mut self.origins
            {
                // 値の文字にならなかった
                origins.pop();
            }
        }
    }

    /// `\u{3042}`の、`\u`より後ろを読む
    fn read_unicode_escape(&mut self) -> Option<char> {
        if !self.eat("{") {
            return None;
        }
        let digits = self.read_while(|c| c.is_ascii_hexdigit());
        if !self.eat("}") {
            return None;
        }
        char::from_u32(u32::from_str_radix(&digits, 16).ok()?)
    }

    /// `\x1b`の、`\x`より後ろを読む
    fn read_ascii_escape(&mut self) -> Option<char> {
        let digits = [self.peek(0)?, self.peek(1)?].map(|c| c.to_digit(16));
        let [Some(high), Some(low)] = digits else {
            return None;
        };
        self.bump();
        self.bump();
        char::from_u32(high * 16 + low).filter(char::is_ascii)
    }

    /// エスケープの`\`より後ろを読む
    fn read_escape(&mut self, begin: Position) -> Option<char> {
        match self.bump()? {
            'n' => Some('\n'),
            'r' => Some('\r'),
            't' => Some('\t'),
            '0' => Some('\0'),
            c @ ('\\' | '\'' | '"') => Some(c),
            'x' => {
                let c = self.read_ascii_escape();
                if c.is_none() {
                    self.error(
                        begin,
                        Code::InvalidLiteral,
                        "invalid escape: write two hexadecimal digits up to `\\x7f`, or the code point, such as `\\u{ff}`",
                    );
                }
                c
            }
            'u' => {
                let c = self.read_unicode_escape();
                if c.is_none() {
                    self.error(
                        begin,
                        Code::InvalidLiteral,
                        "invalid unicode escape: write the code point, such as `\\u{3042}`",
                    );
                }
                c
            }
            '\r' | '\n' => {
                // 行末の`\`は、改行と次の行の先頭の空白を無視する
                self.skip_while(|c| matches!(c, ' ' | '\t' | '\r' | '\n'));
                None
            }
            c => {
                self.error(
                    begin,
                    Code::InvalidLiteral,
                    &format!("unknown character escape: `{c}`"),
                );
                Location::new(&self.errors, &[]).help(
                    "write `\\\\` for a backslash, or add `r` before the string to use it without escapes: `r\"C:\\dir\"`",
                );
                None
            }
        }
    }
}

pub fn tokenize(lexer: &mut Lexer) -> Vec<Token> {
    let mut tokens = vec![lexer.next_token()];
    while tokens[tokens.len() - 1].kind != TokenKind::Eof {
        tokens.push(lexer.next_token());
    }
    tokens
}

/// 文字列のリテラル`literal`の中に書いた式を、それぞれトークンに分ける。`ranges`は、文字列の値の中での位置で、
/// 式の次にある`}`か`:`も含む
pub fn tokenize_embedded(
    literal: &Token,
    ranges: &[Range<usize>],
    errors: &Rc<RefCell<Errors>>,
) -> Vec<Vec<Token>> {
    let new_lexer = |chars: Vec<char>, position: Position| {
        Lexer::starting_at(&literal.file, Rc::clone(errors), chars, position)
    };
    let text = literal.file.text.get(literal.bytes.clone());
    let begin = Position {
        line: literal.line,
        col: literal.cur.start,
        offset: literal.bytes.start,
    };
    let mut lexer = new_lexer(text.unwrap_or_default().chars().collect(), begin);
    lexer.origins = Some(vec![]);
    lexer.next_token();
    let origins = lexer.origins.unwrap_or_default();
    let tokenize_range = |range: &Range<usize>| {
        let Some([(begin, position), .., (last, _)]) = origins.get(range.clone()) else {
            return vec![];
        };
        let chars = lexer.chars[*begin..=*last].to_vec();
        tokenize(&mut new_lexer(chars, *position))
    };
    ranges.iter().map(tokenize_range).collect()
}

/// 括弧の対応を確認する。構文解析で、どこが閉じていないのか分からなくなるのを防ぐ
pub fn check_delimiters(tokens: &[Token], errors: &RefCell<Errors>) {
    let at = |i: usize| Location::new(errors, &tokens[i..=i]);
    let mut opened = vec![];
    for (i, token) in tokens.iter().enumerate() {
        match token.kind {
            TokenKind::OpenDelim(delim) => opened.push((delim, i)),
            TokenKind::CloseDelim(delim) => match opened.pop() {
                Some((open, _)) if open == delim => (),
                Some((open, begin)) => {
                    let message = format!(
                        "mismatched closing delimiter: expected `{}`, found `{}`",
                        TokenKind::CloseDelim(open),
                        token.kind
                    );
                    report_error(at(i), Code::UnclosedDelimiter, &message);
                    report_error(at(begin), Code::UnclosedDelimiter, "unclosed delimiter");
                    return;
                }
                None => {
                    let message = format!("unexpected closing delimiter: `{}`", token.kind);
                    report_error(at(i), Code::UnclosedDelimiter, &message);
                    return;
                }
            },
            _ => (),
        }
    }
    if let Some((_, begin)) = opened.pop() {
        report_error(
            at(begin),
            Code::UnclosedDelimiter,
            "this file contains an unclosed delimiter",
        );
    }
}

#[cfg(test)]
mod tests {
    use crate::syntax::ast::BUILTINS;
    use crate::syntax::lexer::*;
    use std::collections::BTreeSet;

    /// Vimの色分けが、コンパイラのキーワードと組み込み関数の全てに対応しているか
    #[test]
    fn vim_syntax() {
        let syntax = include_str!("../../editors/vim/syntax/adelie.vim");
        let mut keywords = BTreeSet::new();
        let mut macros = BTreeSet::new();
        for line in syntax.lines() {
            let mut words = line.split_whitespace().skip(1);
            match (words.next(), words.next()) {
                (Some("keyword"), Some(group)) if group != "adelieTodo" => {
                    keywords.extend(words.take_while(|word| !word.contains('=')));
                }
                (Some("match"), Some("adelieMacro")) => {
                    let names = line.split_once(r"\%(").unwrap().1;
                    macros.extend(names.split_once(r"\)!").unwrap().0.split(r"\|"));
                }
                _ => (),
            }
        }
        let basic_types = ["bool", "char", "f32", "f64", "string"];
        assert!(basic_types.iter().all(|name| reserved_word(name).is_some()));
        let expected = KEYWORDS.map(|(name, _)| name).into_iter();
        let expected = expected.chain(basic_types);
        let expected = expected.chain(Numeric::ALL.map(Numeric::name));
        assert_eq!(keywords, expected.collect());
        assert_eq!(macros, BUILTINS.map(|(name, _)| name).into_iter().collect());
    }

    #[test]
    fn tokenize_test() {
        let tests = [
            (r#""#, vec![]),
            (r#"0"#, vec!["0"]),
            (r#"123456789"#, vec!["123456789"]),
            (r#"1+2"#, vec!["1", "+", "2"]),
            (r#" 42 * 1 "#, vec!["42", "*", "1"]),
            (r#"42--1"#, vec!["42", "-", "-", "1"]),
            (r#"4/2"#, vec!["4", "/", "2"]),
            (r#"4%2"#, vec!["4", "%", "2"]),
            (r#"1(2)3"#, vec!["1", "(", "2", ")", "3"]),
            (r#"1==2"#, vec!["1", "==", "2"]),
            (r#"1<2"#, vec!["1", "<", "2"]),
            (r#"1<=2"#, vec!["1", "<=", "2"]),
            (r#"1!=2"#, vec!["1", "!=", "2"]),
            (r#"1>2"#, vec!["1", ">", "2"]),
            (r#"1>=2"#, vec!["1", ">", "=", "2"]),
            (r#"return;"#, vec!["return", ";"]),
            (r#"return 0;"#, vec!["return", "0", ";"]),
            (r#"a=1"#, vec!["a", "=", "1"]),
            (r#"z=1"#, vec!["z", "=", "1"]),
            (r#"a+=1"#, vec!["a", "+=", "1"]),
            (r#"a-=1"#, vec!["a", "-=", "1"]),
            (r#"a*=1"#, vec!["a", "*=", "1"]),
            (r#"a/=1"#, vec!["a", "/=", "1"]),
            (r#"a%=1"#, vec!["a", "%=", "1"]),
            (r#"1.5"#, vec!["1.5"]),
            (r#"1.;"#, vec!["1.", ";"]),
            (r#"1_000 1_0.0_1"#, vec!["1000", "10.01"]),
            (r#"0xfFu8"#, vec!["255", "u8"]),
            (r#"0b1010_0101 0o17"#, vec!["165", "15"]),
            (r#"1e5 1.5E-3f32"#, vec!["1e5", "1.5e-3", "f32"]),
            (r#"1.e5"#, vec!["1", ".", "e5"]),
            (r#"b'a' b'\n'"#, vec!["b'a'", r#"b'\n'"#]),
            (r###"r"\a" r#"""#"###, vec![r#""\\a""#, r#""\"""#]),
            ("r\"a\r\nb\"", vec![r#""a\nb""#]),
            (r#"b r"#, vec!["b", "r"]),
            (r#""\x1b""#, vec![r#""\u{1b}""#]),
            (r#"1.max(2)"#, vec!["1", ".", "max", "(", "2", ")"]),
            (r#"1.5.max(2.)"#, vec!["1.5", ".", "max", "(", "2.", ")"]),
            (r#"a0"#, vec!["a0"]),
            (r#"z9"#, vec!["z9"]),
            (r#"Aa"#, vec!["Aa"]),
            (r#"Zz"#, vec!["Zz"]),
            (r#"_A"#, vec!["_A"]),
            (r#"_Z"#, vec!["_Z"]),
            (r#"__"#, vec!["__"]),
            (r#"let foo;"#, vec!["let", "foo", ";"]),
            (
                r#"if 1==1{}else{}"#,
                vec!["if", "1", "==", "1", "{", "}", "else", "{", "}"],
            ),
            (r#"while 1<1 {}"#, vec!["while", "1", "<", "1", "{", "}"]),
            (r#"foo()"#, vec!["foo", "(", ")"]),
            (r#"foo(1,2)"#, vec!["foo", "(", "1", ",", "2", ")"]),
            (r#"fn main() {}"#, vec!["fn", "main", "(", ")", "{", "}"]),
            (r#"let a:i32;"#, vec!["let", "a", ":", "i32", ";"]),
            (
                r#"fn foo() -> i32 {}"#,
                vec!["fn", "foo", "(", ")", "->", "i32", "{", "}"],
            ),
            (r#""str""#, vec![r#""str""#]),
            (r#""a\n\"b\"""#, vec![r#""a\n\"b\"""#]),
            ("\"a\r\nb\"", vec![r#""a\nb""#]),
            ("\"a\\\n    b\"", vec![r#""ab""#]),
            (r#"'\n' '\'' '"'"#, vec![r#"'\n'"#, r#"'\''"#, r#"'"'"#]),
            (r#"let a:string;"#, vec!["let", "a", ":", "string", ";"]),
            (r#"//comment"#, vec![]),
            (&"//comment\n".repeat(100000), vec![]),
            (r#"/**/"#, vec![]),
            (r#"/*1*/"#, vec![]),
            (r#"let a:bool;"#, vec!["let", "a", ":", "bool", ";"]),
            (r#"true"#, vec!["true"]),
            (r#"false"#, vec!["false"]),
            (r#"!true"#, vec!["!", "true"]),
            (r#"1^1"#, vec!["1", "^", "1"]),
            (r#"1&1"#, vec!["1", "&", "1"]),
            (r#"1|1"#, vec!["1", "|", "1"]),
            (r#"1^=1"#, vec!["1", "^=", "1"]),
            (r#"1&=1"#, vec!["1", "&=", "1"]),
            (r#"1|=1"#, vec!["1", "|=", "1"]),
            (r#"&a"#, vec!["&", "a"]),
            (r#"*a"#, vec!["*", "a"]),
            (r#"'a'"#, vec!["'a'"]),
            (r#"let a:char;"#, vec!["let", "a", ":", "char", ";"]),
            (r#"a as i32"#, vec!["a", "as", "i32"]),
            (r#"asuka i32"#, vec!["asuka", "i32"]),
            (r#"loop{}"#, vec!["loop", "{", "}"]),
            (r#"&&"#, vec!["&&"]),
            (r#"& &"#, vec!["&", "&"]),
            (r#"||"#, vec!["||"]),
            (r#"| |"#, vec!["|", "|"]),
            (r#"<<"#, vec!["<<"]),
            (r#"< <"#, vec!["<", "<"]),
            (r#">>"#, vec![">", ">"]),
            (r#"<<="#, vec!["<<="]),
            (r#"< <="#, vec!["<", "<="]),
            (r#"<< ="#, vec!["<<", "="]),
            (r#">>="#, vec![">", ">", "="]),
            (
                r#"struct a{x:i32}"#,
                vec!["struct", "a", "{", "x", ":", "i32", "}"],
            ),
            (r#"impl Foo{}"#, vec!["impl", "Foo", "{", "}"]),
            (r#".ctor()"#, vec![".ctor", "(", ")"]),
            (r#"foo.bar"#, vec!["foo", ".", "bar"]),
            (r#"foo.ctor_x"#, vec!["foo", ".", "ctor_x"]),
            (r#"break"#, vec!["break"]),
            (r#"continue;"#, vec!["continue", ";"]),
            (
                r#"'a:loop{break 'a;}"#,
                vec!["'a", ":", "loop", "{", "break", "'a", ";", "}"],
            ),
            (r#"'_b1 'c'"#, vec!["'_b1", "'c'"]),
            (r#"mod m{}"#, vec!["mod", "m", "{", "}"]),
            (r#"foo::bar"#, vec!["foo", "::", "bar"]),
            (r#"println!()"#, vec!["println", "!", "(", ")"]),
            (r#"let mut a;"#, vec!["let", "mut", "a", ";"]),
            (
                r#"let a:Box<i32>;"#,
                vec!["let", "a", ":", "Box", "<", "i32", ">", ";"],
            ),
            (r#"Box::new(1)"#, vec!["Box", "::", "new", "(", "1", ")"]),
            (r#"extern{}"#, vec!["extern", "{", "}"]),
            (r#"class a{}"#, vec!["class", "a", "{", "}"]),
            (r#"class a:b{}"#, vec!["class", "a", ":", "b", "{", "}"]),
            (r#"||{}"#, vec!["||", "{", "}"]),
            (r#"|a:i32|{}"#, vec!["|", "a", ":", "i32", "|", "{", "}"]),
            (r#"let a:f32;"#, vec!["let", "a", ":", "f32", ";"]),
            (r#"let a:f64;"#, vec!["let", "a", ":", "f64", ";"]),
            (r#"enum a{}"#, vec!["enum", "a", "{", "}"]),
            (r#"let a:i64;"#, vec!["let", "a", ":", "i64", ";"]),
            (r#"#[link]"#, vec!["#", "[", "link", "]"]),
        ];
        for (input, expect) in tests {
            let errors = Rc::new(RefCell::new(Errors::new()));
            let file = Rc::new(SourceFile {
                path: "test.ad".to_string(),
                text: input.to_string(),
            });
            let mut lexer = Lexer::new(&file, Rc::clone(&errors));
            let tokens = tokenize(&mut lexer)
                .into_iter()
                .map(|t| t.kind.to_string())
                .collect::<Vec<_>>();
            assert_eq!(tokens[..tokens.len() - 1], expect);
            assert!(!errors.borrow().any_deny());
        }
    }
}
