//! ファイルの中の位置にある名前について、エディタが尋ねること
//!
//! 今の内容を調べ終わってから答える。文字を入力した直後に尋ねられると、前回の結果では、位置が合わない

use crate::doc::link::remove_page_links;
use crate::error::printable;
use crate::json::Json;
use crate::lsp::declaration::Description;
use crate::lsp::position::{self, Lines, Position};
use std::sync::Arc;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Kind {
    /// 型と説明の表示
    Hover,
    /// 定義への移動
    Definition,
    /// カーソルの位置に書けるものの一覧
    Completion,
    /// 関数の引数の表示
    Signature,
}

impl Kind {
    pub fn of(method: &str) -> Option<Self> {
        match method {
            "textDocument/hover" => Some(Kind::Hover),
            "textDocument/definition" => Some(Kind::Definition),
            "textDocument/completion" => Some(Kind::Completion),
            "textDocument/signatureHelp" => Some(Kind::Signature),
            _ => None,
        }
    }

    /// 書いている途中の場所についての要求か。前回の結果は使えないので、`assistant`に尋ねる
    pub fn is_asked(self) -> bool {
        match self {
            Kind::Completion | Kind::Signature => true,
            Kind::Hover | Kind::Definition => false,
        }
    }
}

/// エディタが、入力した直後に候補を尋ねる文字。`::`の場合は、2つ目の`:`
pub const COMPLETION_TRIGGERS: [&str; 2] = [".", ":"];

/// `initialize`の引数の、`textDocument`の`keys`に書いてある、エディタが対応しているもの
fn capability<'j>(params: &'j Json, keys: &[&str]) -> Option<&'j Json> {
    let mut keys = ["capabilities", "textDocument"].iter().chain(keys);
    keys.try_fold(params, |json, key| json.get(key))
}

/// まだ答えていない要求
pub struct Query {
    pub id: Json,
    pub kind: Kind,
    pub uri: String,
    pub position: Position,
    /// 要求が届いた時の、ファイルの内容
    pub text: Arc<str>,
    /// 入力した直後に尋ねた場合の、その文字
    pub trigger: Option<String>,
}

impl Query {
    /// 答える必要があるか。`a: i32`の`:`や、`1.5`と`0..<5`の`.`を入力した直後は、候補を表示しない
    pub fn is_needed(&self) -> bool {
        let (Kind::Completion, Some(trigger)) = (self.kind, &self.trigger) else {
            return true;
        };
        let offset = Lines::new(&self.text).offset(self.position);
        let Some(before) = self.text[..offset].strip_suffix(&**trigger) else {
            return true;
        };
        match &**trigger {
            ":" => before.ends_with(':'),
            "." => {
                let rest = before.trim_end_matches(is_name);
                let is_number = before[rest.len()..].starts_with(|c: char| c.is_ascii_digit());
                // `a.0.`の`0`は、タプルのフィールド
                !before.ends_with('.') && (!is_number || rest.ends_with('.'))
            }
            _ => true,
        }
    }

    /// ファイルの内容が`latest`に変わっても、答えを使えるか。候補は、同じ名前の続きを書いている場合だけ使える。
    /// 先に進んだ後で答えると、関係のない場所に候補を表示するエディタがある
    pub fn is_current(&self, latest: &str) -> bool {
        if self.kind != Kind::Completion {
            return true;
        }
        let offset = Lines::new(&self.text).offset(self.position);
        let (before, after) = self.text.split_at(offset);
        let rest = latest.strip_prefix(before.trim_end_matches(is_name));
        let name = rest.and_then(|rest| rest.strip_suffix(after.trim_start_matches(is_name)));
        name.is_some_and(|name| name.chars().all(is_name))
    }
}

fn is_name(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_'
}

/// エディタが表示できる形式
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Markup {
    #[default]
    PlainText,
    Markdown,
}

/// 要求ごとの、エディタが表示できる形式
#[derive(Clone, Copy, Debug, Default)]
pub struct Formats {
    pub hover: Markup,
    pub completion: Markup,
    pub signature: Markup,
    /// 引数の場所を、表示する文字列の中の位置で指定できるか
    pub has_label_offset: bool,
}

impl Formats {
    /// `initialize`の引数に書いてあるもの
    pub fn of(params: &Json) -> Self {
        let signature = ["signatureHelp", "signatureInformation"];
        let [feature, item] = signature;
        let offset = [feature, item, "parameterInformation", "labelOffsetSupport"];
        Formats {
            hover: Markup::of(params, &["hover", "contentFormat"]),
            completion: Markup::of(
                params,
                &["completion", "completionItem", "documentationFormat"],
            ),
            signature: Markup::of(params, &[feature, item, "documentationFormat"]),
            has_label_offset: capability(params, &offset) == Some(&Json::Bool(true)),
        }
    }
}

impl Markup {
    /// `initialize`の引数の、`textDocument`の`keys`に書いてある形式。エディタは、使ってほしい順番に並べる
    fn of(params: &Json, keys: &[&str]) -> Self {
        let formats = capability(params, keys);
        let first = formats.and_then(|formats| formats.items().first()?.as_str());
        match first {
            Some("markdown") => Markup::Markdown,
            _ => Markup::PlainText,
        }
    }

    pub fn to_json(self, text: &str) -> Json {
        Json::object([("kind", self.name().into()), ("value", text.into())])
    }

    fn name(self) -> &'static str {
        match self {
            Markup::PlainText => "plaintext",
            Markup::Markdown => "markdown",
        }
    }

    pub fn show(self, description: &Description) -> String {
        let (code, docs) = (printable(&description.code()), show_docs(description));
        let code = match self {
            Markup::PlainText => code,
            Markup::Markdown => {
                let fence = fence(&code);
                format!("{fence}adelie\n{code}\n{fence}")
            }
        };
        match &*docs {
            "" => code,
            _ => format!("{code}\n\n{docs}"),
        }
    }
}

/// 説明だけを表示する
pub fn show_docs(description: &Description) -> String {
    printable(&remove_page_links(&description.docs))
}

/// `code`の前後に書くもの。中にある`` ` ``の並びより長くする
fn fence(code: &str) -> String {
    let longest = code.split(|c| c != '`').map(str::len).max();
    "`".repeat(longest.unwrap_or(0).max(2) + 1)
}

pub fn hover(description: &Description, range: [Position; 2], markup: Markup) -> Json {
    let contents = markup.to_json(&markup.show(description));
    Json::object([
        ("contents", contents),
        ("range", position::range_to_json(range)),
    ])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn markups() {
        let of = |formats: &str| {
            let params = format!(
                r#"{{"capabilities":{{"textDocument":{{"hover":{{"contentFormat":{formats}}}}}}}}}"#
            );
            Formats::of(&Json::parse(&params).unwrap()).hover
        };
        assert_eq!(of(r#"["markdown","plaintext"]"#), Markup::Markdown);
        assert_eq!(of(r#"["plaintext","markdown"]"#), Markup::PlainText);
        assert_eq!(of("[]"), Markup::PlainText);
        assert_eq!(of("1"), Markup::PlainText);
        assert_eq!(Formats::of(&Json::Null).hover, Markup::PlainText);
    }

    #[test]
    fn changes() {
        let text = "a.len\n}";
        let query = |kind: Kind| Query {
            id: Json::Null,
            kind,
            uri: String::new(),
            position: Position {
                line: 0,
                character: 4,
            },
            text: text.into(),
            trigger: None,
        };
        let completion = query(Kind::Completion);
        for latest in [text, "a.le\n}", "a.\n}", "a.length_1\n}"] {
            assert!(completion.is_current(latest), "{latest}");
        }
        for latest in [
            "a.len(\n}",
            "a.len.\n}",
            "a\n}",
            "a.len\n}\n",
            "b.len\n}",
            "",
        ] {
            assert!(!completion.is_current(latest), "{latest}");
        }
        assert!(query(Kind::Signature).is_current("a.len(\n}"));
    }

    #[test]
    fn triggers() {
        let is_needed = |text: &str, trigger: Option<&str>| {
            let query = Query {
                id: Json::Null,
                kind: Kind::Completion,
                uri: String::new(),
                position: Lines::new(text).position(text.len()),
                text: text.into(),
                trigger: trigger.map(str::to_string),
            };
            query.is_needed()
        };
        for text in ["a.", "a1.", "f().", "a.0.", "\"a\".", "."] {
            assert!(is_needed(text, Some(".")), "{text}");
        }
        for text in ["1.", "(12.", "0..", "a.."] {
            assert!(!is_needed(text, Some(".")), "{text}");
            // 利用者が表示させた場合
            assert!(is_needed(text, None), "{text}");
        }
        assert!(is_needed("A::", Some(":")));
        assert!(!is_needed("a:", Some(":")));
    }

    #[test]
    fn descriptions() {
        let show = |markup: Markup, code: &str, docs: &str| {
            let [code, docs] = [code, docs].map(str::to_string);
            markup.show(&Description {
                docs,
                ..Description::new(String::new(), code)
            })
        };
        let (plain, markdown) = (Markup::PlainText, Markup::Markdown);
        assert_eq!(show(plain, "let a: i32", ""), "let a: i32");
        assert_eq!(show(plain, "fn f()", "Docs."), "fn f()\n\nDocs.");
        assert_eq!(
            show(markdown, "fn f()", "Docs."),
            "```adelie\nfn f()\n```\n\nDocs."
        );
        // `adelie doc`が作るページへのリンクは、開けない
        assert_eq!(
            show(markdown, "fn f()", "See [`g`](#g)."),
            "```adelie\nfn f()\n```\n\nSee `g`."
        );
        // プログラムに書いたもので、表示を崩せない
        let code = "const A: string = \"\n```\n````\";";
        assert_eq!(
            show(markdown, code, ""),
            format!("`````adelie\n{code}\n`````")
        );
        assert_eq!(show(plain, "a\u{1b}[31m\u{202e}", ""), "a␛[31m\u{fffd}");
    }
}
