//! JSONの読み書き。NuGetのファイルと、言語サーバーの通信で使う

use std::fmt;

/// 入れ子にできる深さの上限。壊れたファイルで、スタックがあふれるのを防ぐ
const MAX_DEPTH: usize = 100;

#[derive(Clone, Debug, PartialEq)]
pub enum Json {
    Null,
    Bool(bool),
    Number(f64),
    String(String),
    Array(Vec<Json>),
    Object(Vec<(String, Json)>),
}

impl Json {
    pub fn parse(text: &str) -> Option<Json> {
        let mut parser = Parser(text.strip_prefix('\u{feff}').unwrap_or(text));
        let json = parser.parse(MAX_DEPTH)?;
        parser.skip_spaces();
        parser.0.is_empty().then_some(json)
    }

    pub fn object<'a>(entries: impl IntoIterator<Item = (&'a str, Json)>) -> Json {
        let entries = entries.into_iter();
        Json::Object(
            entries
                .map(|(name, value)| (name.to_string(), value))
                .collect(),
        )
    }

    pub fn get(&self, key: &str) -> Option<&Json> {
        let entry = self.entries().iter().find(|(name, _)| name == key);
        entry.map(|(_, value)| value)
    }

    /// オブジェクトの中身。オブジェクトではない場合は空になる
    pub fn entries(&self) -> &[(String, Json)] {
        match self {
            Json::Object(entries) => entries,
            _ => &[],
        }
    }

    /// 配列の中身。配列ではない場合は空になる
    pub fn items(&self) -> &[Json] {
        match self {
            Json::Array(items) => items,
            _ => &[],
        }
    }

    pub fn as_str(&self) -> Option<&str> {
        match self {
            Json::String(text) => Some(text),
            _ => None,
        }
    }

    /// 負ではない整数の場合だけ返す
    pub fn as_index(&self) -> Option<usize> {
        match self {
            Json::Number(number) if *number >= 0.0 && number.fract() == 0.0 => {
                Some(*number as usize)
            }
            _ => None,
        }
    }
}

impl From<bool> for Json {
    fn from(value: bool) -> Self {
        Json::Bool(value)
    }
}

impl From<f64> for Json {
    fn from(value: f64) -> Self {
        Json::Number(value)
    }
}

impl From<usize> for Json {
    fn from(value: usize) -> Self {
        Json::Number(value as f64)
    }
}

impl From<&str> for Json {
    fn from(text: &str) -> Self {
        Json::String(text.to_string())
    }
}

impl fmt::Display for Json {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        fn write_items<T>(
            f: &mut fmt::Formatter,
            items: &[T],
            write: impl Fn(&mut fmt::Formatter, &T) -> fmt::Result,
        ) -> fmt::Result {
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    f.write_str(",")?;
                }
                write(f, item)?;
            }
            Ok(())
        }
        match self {
            Json::Null => f.write_str("null"),
            Json::Bool(value) => write!(f, "{value}"),
            Json::Number(number) => write!(f, "{number}"),
            Json::String(text) => write_string(f, text),
            Json::Array(items) => {
                f.write_str("[")?;
                write_items(f, items, |f, item| write!(f, "{item}"))?;
                f.write_str("]")
            }
            Json::Object(entries) => {
                f.write_str("{")?;
                write_items(f, entries, |f, (name, value)| {
                    write_string(f, name)?;
                    write!(f, ":{value}")
                })?;
                f.write_str("}")
            }
        }
    }
}

fn write_string(f: &mut fmt::Formatter, text: &str) -> fmt::Result {
    f.write_str("\"")?;
    let mut rest = text;
    while let Some(i) = rest.find(|c| matches!(c, '"' | '\\' | '\0'..='\x1f')) {
        write!(f, "{}\\u{:04x}", &rest[..i], rest.as_bytes()[i])?;
        rest = &rest[i + 1..];
    }
    write!(f, "{rest}\"")
}

/// まだ読んでいない部分
struct Parser<'a>(&'a str);

impl Parser<'_> {
    fn skip_spaces(&mut self) {
        self.0 = self.0.trim_start_matches([' ', '\t', '\r', '\n']);
    }

    fn eat(&mut self, expect: &str) -> Option<()> {
        self.0 = self.0.strip_prefix(expect)?;
        Some(())
    }

    fn parse(&mut self, depth: usize) -> Option<Json> {
        let depth = depth.checked_sub(1)?;
        self.skip_spaces();
        match self.0.chars().next()? {
            '"' => self.parse_string().map(Json::String),
            '[' => self
                .parse_items(']', |parser| parser.parse(depth))
                .map(Json::Array),
            '{' => {
                let entries = self.parse_items('}', |parser| {
                    let key = parser.parse_string()?;
                    parser.skip_spaces();
                    parser.eat(":")?;
                    Some((key, parser.parse(depth)?))
                })?;
                Some(Json::Object(entries))
            }
            _ => {
                let is_word = |c: char| c.is_ascii_alphanumeric() || matches!(c, '+' | '-' | '.');
                let rest = self.0.trim_start_matches(is_word);
                let word = &self.0[..self.0.len() - rest.len()];
                self.0 = rest;
                match word {
                    "null" => Some(Json::Null),
                    "true" | "false" => Some(Json::Bool(word == "true")),
                    _ => parse_number(word).map(Json::Number),
                }
            }
        }
    }

    /// `[`か`{`から`close`までの、`,`で区切った並び
    fn parse_items<T>(
        &mut self,
        close: char,
        mut parse: impl FnMut(&mut Self) -> Option<T>,
    ) -> Option<Vec<T>> {
        let close = close.to_string();
        self.0 = &self.0[1..];
        self.skip_spaces();
        let mut items = vec![];
        if self.eat(&close).is_some() {
            return Some(items);
        }
        loop {
            self.skip_spaces();
            items.push(parse(self)?);
            self.skip_spaces();
            if self.eat(&close).is_some() {
                return Some(items);
            }
            self.eat(",")?;
        }
    }

    fn parse_string(&mut self) -> Option<String> {
        self.eat("\"")?;
        let mut text = String::new();
        loop {
            let end = self.0.find(['"', '\\'])?;
            text += &self.0[..end];
            let is_end = self.0[end..].starts_with('"');
            self.0 = &self.0[end + 1..];
            if is_end {
                return Some(text);
            }
            let mut chars = self.0.chars();
            let escape = chars.next()?;
            self.0 = chars.as_str();
            text.push(match escape {
                '"' | '\\' | '/' => escape,
                'b' => '\x08',
                'f' => '\x0c',
                'n' => '\n',
                'r' => '\r',
                't' => '\t',
                'u' => self.parse_unicode()?,
                _ => return None,
            });
        }
    }

    /// `\u`の後ろ。`\ud83d\udc27`のような、2つで1つの文字を表すものも読む。
    /// 片方しかない場合は、エディタの書きかけの文字かもしれないので、U+FFFDにする
    fn parse_unicode(&mut self) -> Option<char> {
        let first = self.parse_code_unit()?;
        if (0xd800..0xdc00).contains(&first) {
            let rest = self.0;
            if self.eat("\\u").is_some() {
                let units = [first, self.parse_code_unit()?];
                if let Some(Ok(c)) = char::decode_utf16(units).next() {
                    return Some(c);
                }
            }
            self.0 = rest;
        }
        Some(char::from_u32(first.into()).unwrap_or(char::REPLACEMENT_CHARACTER))
    }

    fn parse_code_unit(&mut self) -> Option<u16> {
        let digits = self.0.get(..4)?;
        let is_valid = digits.bytes().all(|b| b.is_ascii_hexdigit());
        self.0 = &self.0[4..];
        u16::from_str_radix(digits, 16).ok().filter(|_| is_valid)
    }
}

/// `inf`や`.5`のように、JSONでは書けないものは`None`になる
fn parse_number(word: &str) -> Option<f64> {
    let digits = word.strip_prefix('-').unwrap_or(word);
    let number = word.parse::<f64>().ok()?;
    (digits.starts_with(|c: char| c.is_ascii_digit()) && number.is_finite()).then_some(number)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn values() {
        let text = "\u{feff} { \"a\": [\"x\\u0041\\ud83d\\udc27\\n\\/\", [], {}, -1.5e3, null ] ,\r\n\"b\":{\"c\":\"d\"} } ";
        let json = Json::parse(text).unwrap();
        let items = json.get("a").unwrap().items();
        assert_eq!(items[0].as_str(), Some("xA🐧\n/"));
        assert_eq!(items[1..3], [Json::Array(vec![]), Json::Object(vec![])]);
        assert_eq!(items[3..], [Json::Number(-1500.0), Json::Null]);
        let nested = json.get("b").unwrap();
        assert_eq!(nested.entries()[0].0, "c");
        assert_eq!(nested.get("c").unwrap().as_str(), Some("d"));
        assert_eq!(nested.get("e"), None);
    }

    #[test]
    fn errors() {
        for text in [
            "",
            "{",
            "[1,]",
            "[1 2]",
            "{\"a\"}",
            "{\"a\":}",
            "{a:1}",
            "\"a",
            "\"\\",
            "\"\\x\"",
            "\"\\u12",
            "\"\\u+123\"",
            "\"\\u00あ\"",
            "\"\\ud800\\u",
            "nul",
            "inf",
            "NaN",
            ".5",
            "+1",
            "-",
            "1e999",
            "{} {}",
            &"[".repeat(1_000_000),
        ] {
            assert_eq!(Json::parse(text), None, "{:?}", text.get(..20));
        }
    }

    #[test]
    fn halves_of_surrogate_pairs() {
        for (text, expect) in [
            ("\"\\ud800\"", "\u{fffd}"),
            ("\"\\ud800\\u0041\"", "\u{fffd}A"),
            ("\"\\ud800\\n\"", "\u{fffd}\n"),
            ("\"\\ud83d\\ud83d\\udc27\"", "\u{fffd}🐧"),
            ("\"\\udc27\\ud83d\"", "\u{fffd}\u{fffd}"),
        ] {
            assert_eq!(Json::parse(text), Some(Json::from(expect)), "{text}");
        }
    }

    #[test]
    fn display() {
        let json = Json::object([
            ("text", "\"\\\r\n\0あ\u{7f}🐧".into()),
            ("numbers", Json::Array(vec![1usize.into(), (-0.5).into()])),
            ("empty", Json::Array(vec![])),
            ("object", Json::object([])),
            ("words", Json::Array(vec![true.into(), Json::Null])),
        ]);
        let text = json.to_string();
        let expect = "{\"text\":\"\\u0022\\u005c\\u000d\\u000a\\u0000あ\u{7f}🐧\",\"numbers\":[1,-0.5],\"empty\":[],\"object\":{},\"words\":[true,null]}";
        assert_eq!(text, expect);
        assert_eq!(Json::parse(&text), Some(json));
    }
}
