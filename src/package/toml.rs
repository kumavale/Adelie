//! TOMLのうち、`adelie.toml`と`adelie.lock`で使う書き方の解析
//!
//! 値は、文字列、文字列の配列、`{ path = ".." }`のような、文字列だけを含むテーブルのいずれかになる。
//! それ以外の書き方は、読み飛ばさずにエラーにする

use crate::error::{Code, Errors, Location, report_error};
use crate::source::SourceFile;
use crate::syntax::token::{Token, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// エラーは`Errors`に報告済みなので、`Err`は値を持たない
type Result<T> = std::result::Result<T, ()>;

/// キーか文字列。`token`は、引用符を含む場所
#[derive(Clone, Debug)]
pub struct Word {
    pub text: String,
    pub token: Token,
}

#[derive(Debug)]
pub enum Value {
    String(Word),
    Array(Vec<Word>),
    /// `{ a = "b" }`
    Table(InlineTable),
}

/// 1行で書いたテーブル。`token`は、`{`から`}`までの場所
#[derive(Debug)]
pub struct InlineTable {
    pub pairs: Vec<(Word, Word)>,
    pub token: Token,
}

/// `[name]`か`[[name]]`と、その後ろに書いたもの
#[derive(Debug)]
pub struct Table {
    pub name: Word,
    pub is_array: bool,
    pub pairs: Vec<(Word, Value)>,
}

impl Table {
    pub fn find(&self, key: &str) -> Option<&Value> {
        let pair = self.pairs.iter().find(|(name, _)| name.text == key);
        pair.map(|(_, value)| value)
    }

    pub fn find_string(&self, key: &str) -> Option<&Word> {
        match self.find(key) {
            Some(Value::String(word)) => Some(word),
            _ => None,
        }
    }
}

/// `file`の中のテーブルを、書いた順に並べたもの。誤りがある場合は、`errors`に報告する
pub fn parse(file: &Rc<SourceFile>, errors: &RefCell<Errors>) -> Result<Vec<Table>> {
    let mut parser = Parser {
        file,
        errors,
        rest: &file.text,
        line: 1,
        col: 0,
    };
    let mut tables: Vec<Table> = vec![];
    loop {
        parser.skip_blank();
        match parser.peek() {
            None => return Ok(tables),
            Some('[') => {
                let table = parser.parse_header()?;
                let is_same = |other: &&Table| other.name.text == table.name.text;
                if let Some(other) = tables.iter().find(is_same)
                    && !(other.is_array && table.is_array)
                {
                    let message = format!("`[{}]` is written multiple times", table.name.text);
                    return parser.error_at(&table.name.token, &message);
                }
                tables.push(table);
            }
            Some(_) => {
                let (key, value) = parser.parse_pair()?;
                let Some(table) = tables.last_mut() else {
                    return parser.error_at(
                        &key.token,
                        "write this after the name of a table, such as `[dependencies]`",
                    );
                };
                if table.find(&key.text).is_some() {
                    let message = format!("`{}` is written multiple times", key.text);
                    return parser.error_at(&key.token, &message);
                }
                table.pairs.push((key, value));
            }
        }
        parser.expect_line_end()?;
    }
}

/// TOMLの文字列。引用符を含む
pub fn quote(text: &str) -> String {
    let escape = |c: char| match c {
        '"' | '\\' => format!("\\{c}"),
        _ if c.is_control() => format!("\\u{:04X}", u32::from(c)),
        _ => c.to_string(),
    };
    format!("\"{}\"", text.chars().map(escape).collect::<String>())
}

struct Parser<'a> {
    file: &'a Rc<SourceFile>,
    errors: &'a RefCell<Errors>,
    rest: &'a str,
    line: usize,
    /// 行の先頭からの文字数
    col: usize,
}

impl Parser<'_> {
    fn peek(&self) -> Option<char> {
        self.rest.chars().next()
    }

    fn bump(&mut self) -> Option<char> {
        let mut chars = self.rest.chars();
        let c = chars.next()?;
        self.rest = chars.as_str();
        if c == '\n' {
            self.line += 1;
            self.col = 0;
        } else {
            self.col += 1;
        }
        Some(c)
    }

    fn eat(&mut self, expect: char) -> bool {
        let is_matched = self.peek() == Some(expect);
        if is_matched {
            self.bump();
        }
        is_matched
    }

    /// 同じ行の空白を読み飛ばす
    fn skip_spaces(&mut self) {
        while matches!(self.peek(), Some(' ' | '\t')) {
            self.bump();
        }
    }

    /// 空白、改行、コメントを読み飛ばす
    fn skip_blank(&mut self) {
        loop {
            match self.peek() {
                Some(' ' | '\t' | '\r' | '\n') => drop(self.bump()),
                Some('#') => self.skip_comment(),
                _ => return,
            }
        }
    }

    fn skip_comment(&mut self) {
        while self.peek().is_some_and(|c| c != '\n') {
            self.bump();
        }
    }

    /// 現在の位置の文字か、行末を表すトークン
    fn token(&self) -> Token {
        let start = self.file.text.len() - self.rest.len();
        let length = self.peek().map_or(0, char::len_utf8);
        Token {
            kind: TokenKind::Unknown(String::new()),
            cur: self.col..self.col + 1,
            line: self.line,
            file: Rc::clone(self.file),
            bytes: start..start + length,
        }
    }

    /// `begin`から、最後に読んだ文字までの単語。1行の中にある
    fn word(&self, text: String, begin: Token) -> Word {
        let token = Token {
            cur: begin.cur.start..self.col.max(begin.cur.end),
            bytes: begin.bytes.start..self.file.text.len() - self.rest.len(),
            ..begin
        };
        Word { text, token }
    }

    #[track_caller]
    fn error_at<T>(&self, token: &Token, message: &str) -> Result<T> {
        let at = std::slice::from_ref(token);
        report_error(
            Location::new(self.errors, at),
            Code::InvalidManifest,
            message,
        );
        Err(())
    }

    /// 現在の位置に`expect`がないエラー
    #[track_caller]
    fn unexpected<T>(&self, expect: &str) -> Result<T> {
        let found = match self.peek() {
            None => "the end of the file".to_string(),
            Some('\r' | '\n') => "the end of the line".to_string(),
            Some(c) => format!("`{c}`"),
        };
        self.error_at(&self.token(), &format!("expected {expect}, found {found}"))
    }

    fn expect(&mut self, expect: char) -> Result<()> {
        if self.eat(expect) {
            Ok(())
        } else {
            self.unexpected(&format!("`{expect}`"))
        }
    }

    fn expect_line_end(&mut self) -> Result<()> {
        self.skip_spaces();
        if self.peek() == Some('#') {
            self.skip_comment();
        }
        self.eat('\r');
        if self.peek().is_none() || self.eat('\n') {
            Ok(())
        } else {
            self.unexpected("the end of the line")
        }
    }

    /// `[name]`か`[[name]]`
    fn parse_header(&mut self) -> Result<Table> {
        self.expect('[')?;
        let is_array = self.eat('[');
        self.skip_spaces();
        let name = self.parse_key()?;
        self.skip_spaces();
        self.expect(']')?;
        if is_array {
            self.expect(']')?;
        }
        Ok(Table {
            name,
            is_array,
            pairs: vec![],
        })
    }

    fn parse_pair(&mut self) -> Result<(Word, Value)> {
        let key = self.parse_key()?;
        self.skip_spaces();
        // `Newtonsoft.Json = ".."`は、テーブル`Newtonsoft`の中の`Json`になる
        if self.peek() == Some('.') {
            let result = self.unexpected("`=`");
            self.help("write a name that contains `.` in quotes, such as `\"Newtonsoft.Json\"`");
            return result;
        }
        self.expect('=')?;
        self.skip_spaces();
        let value = match self.peek() {
            Some('[') => Value::Array(self.parse_array()?),
            Some('{') => Value::Table(self.parse_inline_table()?),
            _ => Value::String(self.parse_string_value()?),
        };
        Ok((key, value))
    }

    /// 引用符を書き忘れている場合は、書き方を案内する
    fn parse_string_value(&mut self) -> Result<Word> {
        if matches!(self.peek(), Some('"' | '\'')) {
            return self.parse_string();
        }
        let result = self.unexpected("a string");
        self.help("write the value in quotes, such as `\"1.0.0\"`");
        result
    }

    /// `{ a = "b", c = "d" }`。途中で改行はできない
    fn parse_inline_table(&mut self) -> Result<InlineTable> {
        let begin = self.token();
        self.expect('{')?;
        self.skip_spaces();
        let mut pairs: Vec<(Word, Word)> = vec![];
        while !self.eat('}') {
            if !pairs.is_empty() {
                if !self.eat(',') {
                    return self.unexpected("`,` or `}`");
                }
                self.skip_spaces();
            }
            let key = self.parse_key()?;
            if pairs.iter().any(|(other, _)| other.text == key.text) {
                let message = format!("`{}` is written multiple times", key.text);
                return self.error_at(&key.token, &message);
            }
            self.skip_spaces();
            self.expect('=')?;
            self.skip_spaces();
            pairs.push((key, self.parse_string_value()?));
            self.skip_spaces();
        }
        let Word { token, .. } = self.word(String::new(), begin);
        Ok(InlineTable { pairs, token })
    }

    /// `["a", "b"]`。途中で改行してもよい
    fn parse_array(&mut self) -> Result<Vec<Word>> {
        self.expect('[')?;
        let mut items = vec![];
        loop {
            self.skip_blank();
            if self.eat(']') {
                return Ok(items);
            }
            items.push(self.parse_string()?);
            self.skip_blank();
            if !self.eat(',') && self.peek() != Some(']') {
                return self.unexpected("`,` or `]`");
            }
        }
    }

    fn parse_key(&mut self) -> Result<Word> {
        if matches!(self.peek(), Some('"' | '\'')) {
            return self.parse_string();
        }
        let begin = self.token();
        let is_key = |c: char| c.is_ascii_alphanumeric() || matches!(c, '-' | '_');
        let mut text = String::new();
        while let Some(c) = self.peek().filter(|c| is_key(*c)) {
            text.push(c);
            self.bump();
        }
        if text.is_empty() {
            return self.unexpected("a name");
        }
        Ok(self.word(text, begin))
    }

    /// `".."`か`'..'`
    fn parse_string(&mut self) -> Result<Word> {
        let begin = self.token();
        let Some(quote) = self.peek().filter(|c| matches!(c, '"' | '\'')) else {
            return self.unexpected("a string");
        };
        self.bump();
        let mut text = String::new();
        loop {
            let position = self.token();
            match self.peek() {
                None | Some('\r' | '\n') => {
                    return self.unexpected(&format!("`{quote}`"));
                }
                Some(c) if c == quote => {
                    self.bump();
                    return Ok(self.word(text, begin));
                }
                Some('\\') if quote == '"' => {
                    self.bump();
                    match self.parse_escape() {
                        Some(c) => text.push(c),
                        None => return self.error_at(&position, "unknown escape sequence"),
                    }
                }
                Some(c) if c.is_control() && c != '\t' => {
                    return self.error_at(&position, "control characters must be escaped");
                }
                Some(c) => {
                    text.push(c);
                    self.bump();
                }
            }
        }
    }

    /// `\`の後ろ
    fn parse_escape(&mut self) -> Option<char> {
        let digits = match self.bump()? {
            'b' => return Some('\x08'),
            't' => return Some('\t'),
            'n' => return Some('\n'),
            'f' => return Some('\x0c'),
            'r' => return Some('\r'),
            c @ ('"' | '\\') => return Some(c),
            'u' => 4,
            'U' => 8,
            _ => return None,
        };
        let mut code: u32 = 0;
        for _ in 0..digits {
            let digit = self.peek()?.to_digit(16)?;
            code = code.checked_mul(16)?.checked_add(digit)?;
            self.bump();
        }
        char::from_u32(code)
    }

    /// 最後に報告したエラーに、直し方を付け加える
    fn help(&self, message: &str) {
        Location::new(self.errors, &[]).help(message);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(text: &str) -> std::result::Result<Vec<Table>, usize> {
        let file = Rc::new(SourceFile {
            path: "adelie.toml".to_string(),
            text: text.to_string(),
        });
        let errors = RefCell::new(Errors::new());
        super::parse(&file, &errors).map_err(|()| errors.borrow().err_count())
    }

    #[test]
    fn tables() {
        let text = "# comment\r\n\r\n[package] # comment\nmain = 'a\\b.ad'\n\t\"k\\u0041\\\"\" = \"\\t\\\\\"\n\
            [[a-b_1]]\nfiles = [ \"x\", # comment\n 'y',\n]\n[[a-b_1]]\n[ d ]\n'x.y' = []\n\
            e = { a='b' , 'c' = \"d\"} # comment\nf = {}";
        let tables = parse(text).unwrap();
        let shown = |value: &Value| match value {
            Value::String(word) => word.text.clone(),
            Value::Array(words) => words.iter().map(|word| word.text.clone() + ";").collect(),
            Value::Table(InlineTable { pairs, .. }) => (pairs.iter())
                .map(|(key, value)| format!("{}={};", key.text, value.text))
                .collect(),
        };
        let pairs = |table: &Table| {
            (table.pairs.iter())
                .map(|(key, value)| (key.text.clone(), shown(value)))
                .collect::<Vec<_>>()
        };
        let pair = |key: &str, value: &str| (key.to_string(), value.to_string());
        let found = tables
            .iter()
            .map(|table| (table.name.text.as_str(), table.is_array, pairs(table)))
            .collect::<Vec<_>>();
        assert_eq!(
            found,
            [
                (
                    "package",
                    false,
                    vec![pair("main", "a\\b.ad"), pair("kA\"", "\t\\")]
                ),
                ("a-b_1", true, vec![pair("files", "x;y;")]),
                ("a-b_1", true, vec![]),
                (
                    "d",
                    false,
                    vec![pair("x.y", ""), pair("e", "a=b;c=d;"), pair("f", "")]
                ),
            ]
        );
        assert!(parse("").unwrap().is_empty());
    }

    #[test]
    fn quoted() {
        for text in ["", "a\"b\\c", "\r\n\u{7f}\u{1b}[0m", "日本語"] {
            let tables = parse(&format!("[a]\nb = {}", quote(text))).unwrap();
            assert_eq!(tables[0].find_string("b").unwrap().text, text);
        }
    }

    #[test]
    fn positions() {
        let tables = parse("[a]\r\n  \"日本\"  =  'x'").unwrap();
        let (key, Value::String(value)) = &tables[0].pairs[0] else {
            panic!("{tables:?}");
        };
        let position = |word: &Word| (word.token.line, word.token.cur.clone());
        assert_eq!(position(key), (2, 2..6));
        assert_eq!(position(value), (2, 11..14));
        assert_eq!(&key.token.file.text[key.token.bytes.clone()], "\"日本\"");

        let tables = parse("[a]\nb = { c = '日本' } # d").unwrap();
        let (_, Value::Table(InlineTable { token, .. })) = &tables[0].pairs[0] else {
            panic!("{tables:?}");
        };
        assert_eq!(&token.file.text[token.bytes.clone()], "{ c = '日本' }");
    }

    /// 誤りは、必ず1つだけ報告する
    #[test]
    fn errors() {
        for text in [
            "a = 'b'",
            "[a",
            "[a]]",
            "[[a]",
            "[]",
            "[a.b]",
            "[a] b = 'c'",
            "[a]\n[a]",
            "[[a]]\n[a]",
            "[a]\n[[a]]",
            "[a]\nb",
            "[a]\nb =",
            "[a]\nb = 1.0",
            "[a]\nb = true",
            "[a]\nb.c = 'd'",
            "[a]\nb = 'c' d = 'e'",
            "[a]\nb = 'c'\nb = 'd'",
            "[a]\nb = '''c'''",
            "[a]\nb = \"c",
            "[a]\nb = \"c\n\"",
            "[a]\nb = \"\\x\"",
            "[a]\nb = \"\\u12\"",
            "[a]\nb = \"\\uD800\"",
            "[a]\nb = \"\\UFFFFFFFF\"",
            "[a]\nb = \"\\",
            "[a]\nb = '\u{1b}'",
            "[a]\nb = [",
            "[a]\nb = ['c' 'd']",
            "[a]\nb = [['c']]",
            "[a]\nb = {",
            "[a]\nb = { c }",
            "[a]\nb = { c = 'd'",
            "[a]\nb = { c = 'd', }",
            "[a]\nb = { c = 'd' e = 'f' }",
            "[a]\nb = { c = 'd', c = 'e' }",
            "[a]\nb = { c = d }",
            "[a]\nb = { c = { d = 'e' } }",
            "[a]\nb = { c = 'd',\ne = 'f' }",
            "[a]\nb = { c = 'd' } }",
            "[a]\nあ = 'b'",
        ] {
            assert_eq!(parse(text).err(), Some(1), "{text:?}");
        }
    }
}
