//! NuGetが書いたJSONの解析。`adelie`が使わない数などの値は、区別しない

/// 入れ子にできる深さの上限。壊れたファイルで、スタックがあふれるのを防ぐ
const MAX_DEPTH: usize = 100;

#[derive(Debug, PartialEq)]
pub enum Json {
    String(String),
    Array(Vec<Json>),
    Object(Vec<(String, Json)>),
    /// 数、`true`、`false`、`null`
    Other,
}

impl Json {
    pub fn parse(text: &str) -> Option<Json> {
        let mut parser = Parser(text.strip_prefix('\u{feff}').unwrap_or(text));
        let json = parser.parse(MAX_DEPTH)?;
        parser.skip_spaces();
        parser.0.is_empty().then_some(json)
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
                let is_valid =
                    matches!(word, "true" | "false" | "null") || word.parse::<f64>().is_ok();
                is_valid.then_some(Json::Other)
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

    /// `\u`の後ろ。`\ud83d\udc27`のような、2つで1つの文字を表すものも読む
    fn parse_unicode(&mut self) -> Option<char> {
        let first = self.parse_code_unit()?;
        let mut units = vec![first];
        if (0xd800..0xdc00).contains(&first) {
            self.eat("\\u")?;
            units.push(self.parse_code_unit()?);
        }
        let mut chars = char::decode_utf16(units);
        let c = chars.next()?.ok()?;
        chars.next().is_none().then_some(c)
    }

    fn parse_code_unit(&mut self) -> Option<u16> {
        let digits = self.0.get(..4)?;
        let is_valid = digits.bytes().all(|b| b.is_ascii_hexdigit());
        self.0 = &self.0[4..];
        u16::from_str_radix(digits, 16).ok().filter(|_| is_valid)
    }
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
        assert_eq!(items[3..], [Json::Other, Json::Other]);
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
            "\"\\ud800\"",
            "\"\\ud800\\u0041\"",
            "\"\\udc00\"",
            "nul",
            "{} {}",
            &"[".repeat(1_000_000),
        ] {
            assert_eq!(Json::parse(text), None, "{:?}", text.get(..20));
        }
    }
}
