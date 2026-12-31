//! トークンと書式文字列の、文字の並び

use crate::error::Errors;
use crate::source;
use crate::syntax::grammar::corpus::{self, Random};
use crate::syntax::grammar::matcher::{Machine, Matcher};
use crate::syntax::grammar::{find_differences, read_grammar, token_name};
use crate::syntax::lexer::is_variable_name;
use crate::syntax::parser::check_format;
use crate::syntax::token::{Token, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// 1つのトークンになる規則。`TUPLE_INDEX`は、`.`の後ろだけで使う
const TOKENS: [&str; 11] = [
    "IDENTIFIER",
    "KEYWORD",
    "LABEL",
    "INTEGER",
    "FLOAT",
    "INTEGER_TYPE",
    "FLOAT_TYPE",
    "CHAR",
    "BYTE",
    "STRING",
    "TUPLE_INDEX",
];

/// `text`の全体に当てはまる、トークンの規則
fn find_tokens(machine: &Machine, text: &str) -> Vec<&'static str> {
    let mut matcher = Matcher::new(machine, machine.read_chars(text));
    let is_match = |name: &&str| {
        let is_reserved = *name == "IDENTIFIER" && !is_variable_name(text);
        !is_reserved && matcher.is_match(machine.grammar.rule(name))
    };
    TOKENS.into_iter().filter(is_match).collect()
}

/// `text`の全体が、空白とコメントか
fn is_trivia(machine: &Machine, text: &str) -> bool {
    let comment = machine.grammar.rule("COMMENT");
    let mut matcher = Matcher::new(machine, machine.read_chars(text));
    let chars = text.chars().collect::<Vec<_>>();
    let mut is_reached = vec![false; chars.len() + 1];
    is_reached[0] = true;
    for (i, c) in chars.iter().enumerate() {
        if !is_reached[i] {
            continue;
        }
        is_reached[i + 1] |= c.is_whitespace();
        let ends = matcher.find_ends_of(comment, i);
        let is_line = chars[i..].starts_with(&['/', '/']);
        // `//`は、行の終わりまで続く
        for end in ends.iter().skip(if is_line { ends.len() - 1 } else { 0 }) {
            is_reached[*end] = true;
        }
    }
    is_reached[chars.len()]
}

/// コンパイラの字句解析の結果。エラーがある場合は`None`を返す
fn tokenize(text: &str) -> Option<Vec<Token>> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let source = source::tokenize("test.ad".to_string(), text.to_string(), &errors);
    (!errors.borrow().any_deny()).then_some(source.tokens)
}

/// リポジトリにある、全てのプログラムのトークンと、その間のコメント
#[test]
fn programs() {
    let programs = corpus::programs();
    let differences = find_differences(&programs, |judge, (place, code)| {
        let machine = Machine::for_chars(judge.machine.grammar);
        let mut differences = vec![];
        let mut end = 0;
        for token in tokenize(code).unwrap_or_default() {
            let gap = &code[end..token.bytes.start];
            if !is_trivia(&machine, gap) {
                differences.push(format!("{place}\nnot a comment: {gap}"));
            }
            end = token.bytes.end;
            let text = &code[token.bytes.clone()];
            if let Some(name) = token_name(&token.kind).filter(|name| TOKENS.contains(name))
                && !find_tokens(&machine, text).contains(&name)
            {
                differences.push(format!("{place}\nnot `{name}`: {text}"));
            }
        }
        differences
    });
    assert!(differences.is_empty(), "{}", differences.join("\n\n"));
}

/// 数字や引用符などを、無作為に並べたもの
#[test]
fn random_texts() {
    const TEXTS: usize = 20_000;
    const PARTS: [&[&str]; 4] = [
        &[
            "0", "1", "9", "_", ".", "e", "E", "+", "-", "x", "b", "o", "a", "F", "i",
        ],
        &[
            "'", "'", "\"", "\"", "\\", "\\n", "\\x4", "\\x8", "\\u{", "}", "1", "a", "r", "b",
            "#", "\n", " ", "あ",
        ],
        &["/", "*", "/*", "*/", "//", "\n", " ", "a"],
        &["a", "Z", "_", "0", "'", "é", "fn", "i32", "ctor"],
    ];

    let seeds = (0..TEXTS).collect::<Vec<_>>();
    let seeds = seeds.chunks(500).collect::<Vec<_>>();
    let differences = find_differences(&seeds, |judge, seeds| {
        let machine = Machine::for_chars(judge.machine.grammar);
        let differences = seeds.iter().filter_map(|seed| {
            let mut random = Random::new(*seed);
            let parts = random.choose(&PARTS);
            let parts = (0..=random.next(8)).map(|_| *random.choose(parts));
            compare(&machine, &parts.collect::<String>())
        });
        differences.collect()
    });
    assert!(differences.is_empty(), "{}", differences.join("\n"));
}

/// `text`が、1つのトークンか、コメントになるかを、コンパイラと文法で比べる
fn compare(machine: &Machine, text: &str) -> Option<String> {
    let tokens = tokenize(text).unwrap_or_default();
    let compiler = match &tokens[..] {
        [token, _] if token.bytes == (0..text.len()) => token_name(&token.kind),
        _ => None,
    };
    let is_comment = matches!(&tokens[..], [token] if token.kind == TokenKind::Eof);
    let mut grammar = find_tokens(machine, text);
    grammar.retain(|name| *name != "TUPLE_INDEX");
    // 文字の並びの長さと、`b`の後ろの文字の範囲と、括弧の対応は、EBNFでは表していない
    let count = |s: &str| text.matches(s).count();
    let ends_earlier = match compiler {
        None if text.starts_with('r') => count("\"") > 2,
        None if text.starts_with('b') => !text.is_ascii(),
        _ => false,
    };
    if !ends_earlier && grammar != Vec::from_iter(compiler) {
        return Some(format!(
            "{text:?}: {compiler:?} is {grammar:?} in the grammar"
        ));
    }
    let may_end_earlier = !is_comment && (count("/*") > 1 || count("*/") > 1);
    let is_same = is_trivia(machine, text) == is_comment;
    (!may_end_earlier && !is_same).then(|| format!("{text:?}: is it a comment? {is_comment}"))
}

/// 書式文字列。式が入っているものは、文法では調べない
#[test]
fn format_strings() {
    const FORMATS: usize = 20_000;
    const PARTS: [&str; 24] = [
        "{", "}", "{", "}", "{:", "{:", ":", "a", "0", "5", "12", "$", ".", "<", "^", ">", "+",
        "#", "?", "x", "X", "é", "😀", "self",
    ];

    let grammar = read_grammar();
    let machine = Machine::for_chars(&grammar);
    let rule = grammar.rule("FORMAT_STRING");
    let mut accepted = 0;
    for seed in 0..FORMATS {
        let mut random = Random::new(seed);
        let parts = (0..random.next(10)).map(|_| *random.choose(&PARTS));
        let format = parts.collect::<String>();
        // 大きすぎる幅は、文法ではなく、値の誤りになる
        let mut numbers = format.split(|c: char| !c.is_ascii_digit());
        if numbers.any(|digits| digits.len() > 4) {
            continue;
        }
        let Some(compiler) = check_format(&format) else {
            continue;
        };
        let is_match = Matcher::new(&machine, machine.read_chars(&format)).is_match(rule);
        assert_eq!(compiler, is_match, "{format}");
        accepted += usize::from(compiler);
    }
    assert!(accepted > FORMATS / 20, "{accepted}");
}
