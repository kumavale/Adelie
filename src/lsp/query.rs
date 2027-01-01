//! ファイルの中の位置にある名前について、エディタが尋ねること
//!
//! 今の内容を調べ終わってから答える。文字を入力した直後に尋ねられると、前回の結果では、位置が合わない

use crate::doc::link::remove_page_links;
use crate::error::printable;
use crate::json::Json;
use crate::lsp::declaration::Description;
use crate::lsp::position::{self, Position};
use std::sync::Arc;

#[derive(Clone, Copy, Debug)]
pub enum Kind {
    /// 型と説明の表示
    Hover,
    /// 定義への移動
    Definition,
}

impl Kind {
    pub fn of(method: &str) -> Option<Self> {
        match method {
            "textDocument/hover" => Some(Kind::Hover),
            "textDocument/definition" => Some(Kind::Definition),
            _ => None,
        }
    }
}

/// まだ答えていない要求
pub struct Query {
    pub id: Json,
    pub kind: Kind,
    pub uri: String,
    pub position: Position,
    /// 要求が届いた時の、ファイルの内容
    pub text: Arc<str>,
}

/// エディタが表示できる形式
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Markup {
    #[default]
    PlainText,
    Markdown,
}

impl Markup {
    /// `initialize`の引数に書いてある、`feature`で使う形式。エディタは、使ってほしい順番に並べる
    pub fn of(params: &Json, feature: &str) -> Self {
        let keys = ["capabilities", "textDocument", feature, "contentFormat"];
        let formats = keys.iter().try_fold(params, |json, key| json.get(key));
        let first = formats.and_then(|formats| formats.items().first()?.as_str());
        match first {
            Some("markdown") => Markup::Markdown,
            _ => Markup::PlainText,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Markup::PlainText => "plaintext",
            Markup::Markdown => "markdown",
        }
    }

    fn show(self, Description { code, docs }: &Description) -> String {
        let (code, docs) = (printable(code), printable(&remove_page_links(docs)));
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

/// `code`の前後に書くもの。中にある`` ` ``の並びより長くする
fn fence(code: &str) -> String {
    let longest = code.split(|c| c != '`').map(str::len).max();
    "`".repeat(longest.unwrap_or(0).max(2) + 1)
}

pub fn hover(description: &Description, range: [Position; 2], markup: Markup) -> Json {
    let contents = Json::object([
        ("kind", markup.name().into()),
        ("value", (&*markup.show(description)).into()),
    ]);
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
            Markup::of(&Json::parse(&params).unwrap(), "hover")
        };
        assert_eq!(of(r#"["markdown","plaintext"]"#), Markup::Markdown);
        assert_eq!(of(r#"["plaintext","markdown"]"#), Markup::PlainText);
        assert_eq!(of("[]"), Markup::PlainText);
        assert_eq!(of("1"), Markup::PlainText);
        assert_eq!(Markup::of(&Json::Null, "hover"), Markup::PlainText);
    }

    #[test]
    fn descriptions() {
        let show = |markup: Markup, code: &str, docs: &str| {
            let [code, docs] = [code, docs].map(str::to_string);
            markup.show(&Description { code, docs })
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
