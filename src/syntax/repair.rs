//! 書きかけのファイルの、対応していない括弧を補う。エディタで、残りの部分の型などを表示するために使う
//!
//! 閉じていない場所は、字下げと、行の先頭にある語から推測する

use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::rc::Rc;

/// 閉じていない括弧
struct Opened {
    delimiter: Delimiter,
    /// 括弧がある行の、先頭のトークンの位置
    indent: usize,
}

/// `tokens`の括弧が全て対応するように、閉じ括弧を加えるか、余分なものを取り除く。`tokens`の最後は`Eof`
pub fn close_delimiters(tokens: Vec<Token>) -> Vec<Token> {
    let mut result: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut opened: Vec<Opened> = vec![];
    let mut line = 0;
    let mut indent = 0;
    for token in tokens {
        let is_line_start = token.line != line;
        if is_line_start {
            (line, indent) = (token.line, token.cur.start);
        }
        let Some(count) = kept_count(&opened, &token, is_line_start) else {
            continue;
        };
        for unclosed in opened.drain(count..).rev() {
            let closing = closing_token(unclosed.delimiter, result.last().unwrap_or(&token));
            result.push(closing);
        }
        match token.kind {
            TokenKind::OpenDelim(delimiter) => opened.push(Opened { delimiter, indent }),
            TokenKind::CloseDelim(_) => _ = opened.pop(),
            _ => (),
        }
        result.push(token);
    }
    result
}

/// `opened`のうち、`next`の前で閉じなくてよい括弧の数。`next`が閉じ括弧の場合は、対応する括弧までの数になる。
/// 対応する括弧がない場合は`None`
fn kept_count(opened: &[Opened], next: &Token, is_line_start: bool) -> Option<usize> {
    let indent = next.cur.start;
    // `{ }`の中にある`( )`と`[ ]`だけを閉じる場合の数
    let block = (opened.iter())
        .rposition(|opened| opened.delimiter == Delimiter::Brace)
        .map_or(0, |i| i + 1);
    Some(match &next.kind {
        TokenKind::Eof => 0,
        TokenKind::CloseDelim(delimiter) => {
            let is_pair = |opened: &Opened| opened.delimiter == *delimiter;
            // 行の先頭の`}`は、同じ字下げの行にある`{`と対応する
            let same_indent = (is_line_start && *delimiter == Delimiter::Brace)
                .then(|| {
                    (opened.iter()).rposition(|opened| is_pair(opened) && opened.indent == indent)
                })
                .flatten();
            let nearest = || opened.iter().rposition(is_pair);
            same_indent.or_else(nearest)? + 1
        }
        TokenKind::Keyword(Keyword::Let) if is_line_start => block,
        TokenKind::Semi if opened.last().is_some_and(is_parenthesis) => block,
        // 関数の中などの、字下げの浅い場所に、次の項目がある
        kind if is_line_start && is_item_start(kind) => (opened.iter())
            .position(|opened| opened.indent >= indent)
            .unwrap_or(opened.len()),
        _ => opened.len(),
    })
}

fn is_parenthesis(opened: &Opened) -> bool {
    opened.delimiter == Delimiter::Parenthesis
}

/// 行の先頭にある場合に、項目の始まりになるものか
pub fn is_item_start(kind: &TokenKind) -> bool {
    match kind {
        TokenKind::Identifier(name) => matches!(name.as_str(), "const" | "type"),
        TokenKind::Pound => true,
        TokenKind::Keyword(keyword) => matches!(
            keyword,
            Keyword::Enum
                | Keyword::Extern
                | Keyword::Fn
                | Keyword::Impl
                | Keyword::Mod
                | Keyword::Pub
                | Keyword::Struct
                | Keyword::Trait
                | Keyword::Use
        ),
        _ => false,
    }
}

/// `last`の直後にある、長さが0の閉じ括弧
fn closing_token(delimiter: Delimiter, last: &Token) -> Token {
    Token {
        kind: TokenKind::CloseDelim(delimiter),
        cur: last.cur.end..last.cur.end,
        line: last.line,
        file: Rc::clone(&last.file),
        bytes: last.bytes.end..last.bytes.end,
    }
}

#[cfg(test)]
mod tests {
    use crate::source::{SourceFile, tokenize_broken};
    use crate::syntax::token::{Token, TokenKind};
    use std::rc::Rc;

    /// `text`を直すと、`expect`と同じトークンになるか
    #[track_caller]
    fn check(text: &str, expect: &str) {
        let tokenize = |text: &str| {
            let file = SourceFile::new("main.ad".to_string(), text.to_string());
            tokenize_broken(Rc::new(file)).tokens
        };
        let kinds = |tokens: Vec<Token>| {
            let kinds = tokens.into_iter().map(|token| token.kind);
            kinds.collect::<Vec<TokenKind>>()
        };
        assert_eq!(kinds(tokenize(text)), kinds(tokenize(expect)), "{text}");
    }

    #[test]
    fn delimiters() {
        check(
            "fn f() {\n    g(1, (2;\n    h();\n}",
            "fn f() { g(1, (2)); h(); }",
        );
        check(
            "fn f() {\n    g(a[\n}\nfn h() {}",
            "fn f() { g(a[]) } fn h() {}",
        );
        check(
            "fn f() {\n    g(\n    let x = 1;\n}",
            "fn f() { g() let x = 1; }",
        );
        check(
            "fn f() {\n    if a {\n        b();\n}\n\nfn g() {}",
            "fn f() { if a { b(); } } fn g() {}",
        );
        check(
            "impl A {\n    fn f() {\n        b(\n\n    fn g() {}\n}",
            "impl A { fn f() { b() } fn g() {} }",
        );
        check(
            "struct A {\n    x: i32,\n\npub fn f() {}",
            "struct A { x: i32, } pub fn f() {}",
        );
        check("fn f() {\n    a);\n    b]}\n}", "fn f() { a; b }");
        check("fn f() { a) }", "fn f() { a }");
        check("}}", "");
        check("fn f() {", "fn f() {}");
        check("(", "()");
        // 正しいものは変えない
        check(
            "let a = [1; 2];\nf(|x| {\nlet y = x; y });",
            "let a = [1; 2]; f(|x| { let y = x; y });",
        );
    }

    #[test]
    fn strings() {
        check(
            "fn f() {\n    g(\"a);\n}\nfn h() { k(\"b\"); }",
            "fn f() { g(\"\") } fn h() { k(\"b\"); }",
        );
        check("f(\"a\n  b\");", "f(\"a\n  b\");");
    }
}
