//! 文法のページ(`docs/src/syntax/grammar.md`)と、コンパイラの字句解析と構文解析が、合っているかを確認する
//!
//! 同じプログラムを、ページに書いたEBNFと、コンパイラの両方で調べて、どちらか片方だけが受け付けた場合に失敗する。
//! 構文を変えた時に、このテストが失敗したら、ページも直す

pub mod corpus;
mod ebnf;
mod generator;
mod matcher;
mod precedence;
mod tokens;

use crate::error::{Code, Errors};
use crate::package::layout::Layout;
use crate::source::{self, Source};
use crate::syntax::ast::BUILTINS;
use crate::syntax::grammar::corpus::Random;
use crate::syntax::grammar::ebnf::{Grammar, Terminal};
use crate::syntax::grammar::generator::Generator;
use crate::syntax::grammar::matcher::{Machine, Matcher};
use crate::syntax::keyword::{KEYWORDS, Keyword};
use crate::syntax::parser::Parser;
use crate::syntax::token::{LiteralKind, Primitive, Token, TokenKind};
use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::ops::Range;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::rc::Rc;
use std::thread;

/// 字句以外の、他の規則から使われていない規則
const ROOTS: [&str; 3] = ["Program", "COMMENT", "FORMAT_STRING"];

/// 正しい構文だけを集めた、見本のプログラムの項目
fn read_sample() -> Vec<String> {
    corpus::split_items(&corpus::read("src/syntax/grammar/sample.ad"))
}

fn read_grammar() -> Grammar {
    let page = corpus::read("docs/src/syntax/grammar.md");
    Grammar::from_page(&page)
}

/// コンパイラか文法が、プログラムを調べた結果
#[derive(Debug, PartialEq)]
enum Judgement {
    Accepted,
    /// 構文のエラー
    Rejected(String),
    /// 構文解析で見つけた、構文以外のエラー。文法がどちらであってもよい
    OtherError(String),
}

/// 構文の誤りを表す番号か。`OtherLanguageSyntax`は、`f(x = 1)`のように、文法には合うものにも使う
fn is_syntax_error(code: Code) -> bool {
    matches!(
        code,
        Code::UnexpectedToken
            | Code::UnclosedDelimiter
            | Code::InvalidLiteral
            | Code::AmbiguousRange
    )
}

/// 文法で、プログラムを調べる
struct Judge<'g> {
    machine: Machine<'g>,
    texts: HashMap<&'g str, Terminal>,
}

impl<'g> Judge<'g> {
    fn new(grammar: &'g Grammar) -> Judge<'g> {
        let texts = grammar.texts.iter().enumerate();
        Judge {
            machine: Machine::for_tokens(grammar),
            texts: texts
                .map(|(i, text)| (&**text, Terminal::Text(i)))
                .collect(),
        }
    }

    fn token(&self, name: &str) -> Terminal {
        Terminal::Token(self.machine.grammar.rule(name))
    }

    /// `tokens`のそれぞれの位置に当てはまるもの。最後は`Eof`
    fn read(&self, tokens: &[Token]) -> Vec<Vec<(Terminal, usize)>> {
        let tokens = (0..tokens.len()).map(|i| self.read_token(tokens, i));
        tokens.collect()
    }

    fn read_token(&self, tokens: &[Token], i: usize) -> Vec<(Terminal, usize)> {
        let token = &tokens[i];
        let text = &token.file.text[token.bytes.clone()];
        let is_unknown = matches!(token.kind, TokenKind::Eof | TokenKind::Unknown(_));
        // `1 u8`のように、数字から離して書くことはできない
        let is_separated = matches!(
            token.kind,
            TokenKind::Type(Primitive::Numeric(_) | Primitive::Float(_))
        ) && i > 0
            && is_number(&tokens[i - 1])
            && tokens[i - 1].bytes.end != token.bytes.start;
        if is_unknown || is_separated {
            return vec![];
        }
        let name = token_name(&token.kind);
        let mut found = vec![];
        found.extend(name.map(|name| (self.token(name), 1)));
        if name == Some("IDENTIFIER") && text.starts_with(|c: char| c.is_ascii_uppercase()) {
            found.push((self.token("UPPER_IDENTIFIER"), 1));
        }
        found.extend(self.texts.get(text).map(|terminal| (*terminal, 1)));
        if text == ">" {
            // `>>`や`>=`は、空白を挟まない、2つ以上のトークンになる
            for symbol in [">>", ">=", ">>="] {
                let end = token.bytes.start + symbol.len();
                let is_joined = token.file.text[token.bytes.start..].starts_with(symbol)
                    && tokens
                        .get(i + symbol.len() - 1)
                        .is_some_and(|last| last.bytes.end == end);
                if is_joined {
                    found.push((self.texts[symbol], symbol.len()));
                }
            }
        }
        found
    }

    /// 1つの項目の構文を調べる。構文のエラーは、読めなかったトークンを表す
    fn judge(&self, tokens: &[Token]) -> Judgement {
        let tokens = &split_ctor(tokens)[..];
        let mut matcher = Matcher::new(&self.machine, self.read(tokens));
        if matcher.is_match(self.machine.grammar.rule("Program")) {
            return Judgement::Accepted;
        }
        let token = &tokens[matcher.furthest.min(tokens.len() - 1)];
        Judgement::Rejected(show_error(&format!("unexpected `{}`", token.kind), token))
    }
}

/// `kind`を表す規則の名前。記号の場合は`None`を返す
fn token_name(kind: &TokenKind) -> Option<&'static str> {
    Some(match kind {
        TokenKind::Identifier(name) if name.starts_with(|c: char| c.is_ascii_digit()) => {
            "TUPLE_INDEX"
        }
        TokenKind::Identifier(_) => "IDENTIFIER",
        TokenKind::Keyword(Keyword::Ctor) => return None,
        TokenKind::Keyword(_) => "KEYWORD",
        TokenKind::Label(_) => "LABEL",
        TokenKind::Literal(LiteralKind::Char(_)) => "CHAR",
        TokenKind::Literal(LiteralKind::String(_)) => "STRING",
        TokenKind::Literal(LiteralKind::Byte(_)) => "BYTE",
        TokenKind::Literal(LiteralKind::Integer(_)) => "INTEGER",
        TokenKind::Literal(LiteralKind::Float(_)) => "FLOAT",
        TokenKind::Type(Primitive::Numeric(_)) => "INTEGER_TYPE",
        TokenKind::Type(Primitive::Float(_)) => "FLOAT_TYPE",
        _ => return None,
    })
}

/// 字句解析では`.ctor`を1つのトークンにするが、文法では`.`と`ctor`の2つになる
fn split_ctor(tokens: &[Token]) -> Vec<Token> {
    let split = |token: &Token| {
        if token.kind != TokenKind::Keyword(Keyword::Ctor) {
            return vec![token.clone()];
        }
        let mut dot = token.clone();
        let mut name = token.clone();
        dot.kind = TokenKind::Dot;
        dot.bytes.end = dot.bytes.start + 1;
        name.kind = TokenKind::Identifier("ctor".to_string());
        name.bytes.start += 1;
        vec![dot, name]
    };
    tokens.iter().flat_map(split).collect()
}

/// エラーの内容と、その行
fn show_error(message: &str, token: &Token) -> String {
    let line = token.file.text.lines().nth(token.line - 1);
    let line = line.unwrap_or_default().trim();
    format!("{message} in line {}: {line}", token.line)
}

fn is_number(token: &Token) -> bool {
    matches!(
        token.kind,
        TokenKind::Literal(LiteralKind::Integer(_) | LiteralKind::Float(_))
    )
}

/// コンパイラの構文解析だけを行う
fn parse(source: &Source, errors: &Rc<RefCell<Errors>>) -> Judgement {
    let std = source::tokenize("std".to_string(), String::new(), errors);
    let layout = Layout::of_file(&source.file.path);
    let mut parser = Parser::new(&layout, source, &std, Rc::clone(errors));
    parser.include_tests();
    // 続けられないエラーは、`FatalError`になる
    let result = catch_unwind(AssertUnwindSafe(|| parser.check_syntax()));
    let errors = errors.borrow();
    let Some((code, message, bytes)) = errors.first() else {
        assert!(result.is_ok(), "the parser panicked: {}", source.file.text);
        return Judgement::Accepted;
    };
    // 書式文字列の中の式は、文法では、文字列の中の並びになる
    let is_embedded = source.tokens.iter().any(|token| {
        matches!(token.kind, TokenKind::Literal(LiteralKind::String(_)))
            && token.bytes.start < bytes.start
            && bytes.start < token.bytes.end
    });
    let mut tokens = source.tokens.iter();
    let token = tokens.rfind(|token| token.bytes.start <= bytes.start);
    let token = token.unwrap_or(&source.tokens[0]);
    let message = show_error(&format!("{code}: {message}"), token);
    if is_syntax_error(code) && !is_embedded {
        Judgement::Rejected(message)
    } else {
        Judgement::OtherError(message)
    }
}

/// `code`を、コンパイラと文法の両方で調べる。字句解析のエラーになる場合は`None`を返す
fn judge_both(judge: &Judge, code: &str) -> Option<[Judgement; 2]> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let source = source::tokenize("test.ad".to_string(), code.to_string(), &errors);
    if errors.borrow().any_deny() {
        return None;
    }
    Some([parse(&source, &errors), judge.judge(&source.tokens)])
}

/// 片方だけが受け付けた場合に、その内容を返す
fn find_difference(judge: &Judge, code: &str) -> Option<String> {
    let (compiler, grammar) = match judge_both(judge, code)?.into() {
        (Judgement::Accepted, Judgement::Rejected(message)) => ("accepted".to_string(), message),
        (Judgement::Rejected(message), Judgement::Accepted) => (message, "accepted".to_string()),
        _ => return None,
    };
    Some(format!("compiler: {compiler}\ngrammar: {grammar}"))
}

/// `items`を分担して、それぞれの違いを集める。構文の深いプログラムのために、大きいスタックを使う
fn find_differences<T: Sync>(
    items: &[T],
    find: impl Fn(&Judge, &T) -> Vec<String> + Sync,
) -> Vec<String> {
    let count = thread::available_parallelism().map_or(1, usize::from);
    let work = |items: Vec<&T>| {
        let grammar = read_grammar();
        let judge = Judge::new(&grammar);
        let found = items.into_iter().flat_map(|item| find(&judge, item));
        found.collect::<Vec<_>>()
    };
    let work = &work;
    thread::scope(|scope| {
        let threads = (0..count).map(|i| {
            let items = items.iter().skip(i).step_by(count).collect();
            thread::Builder::new()
                .stack_size(64 << 20)
                .spawn_scoped(scope, move || work(items))
                .unwrap()
        });
        let threads = threads.collect::<Vec<_>>();
        let found = threads
            .into_iter()
            .flat_map(|thread| thread.join().unwrap());
        found.collect()
    })
}

/// 違いがないことを確認する。同じ種類の違いは、最も短いものだけを表示する
#[track_caller]
fn assert_same(mut differences: Vec<String>) {
    differences.sort_by_key(String::len);
    let mut kinds = HashSet::new();
    let mut shown = differences.clone();
    shown.retain(|difference| {
        let messages = difference.split(" in line ").take(2);
        let kind = messages.map(|message| message.rsplit('\n').next().unwrap_or_default());
        kinds.insert(kind.map(str::to_string).collect::<Vec<_>>())
    });
    shown.truncate(20);
    assert!(
        differences.is_empty(),
        "docs/src/syntax/grammar.md does not match the compiler in {} programs:\n\n{}",
        differences.len(),
        shown.join("\n\n")
    );
}

/// 全ての規則が使われていて、予約語などが、コンパイラと同じか
#[test]
fn rules() {
    let grammar = read_grammar();
    let reachable = grammar.reachable(&ROOTS);
    let unused = (0..grammar.rules.len()).filter(|rule| !reachable.contains(rule));
    let unused = unused.map(|rule| &*grammar.rules[rule].name);
    assert_eq!(unused.collect::<Vec<_>>(), Vec::<&str>::new());

    let texts = |name: &str| grammar.texts_in(grammar.rule(name));
    let keywords = KEYWORDS.iter().map(|(name, _)| *name);
    assert_eq!(texts("KEYWORD"), keywords.collect::<BTreeSet<_>>());
    let builtins = BUILTINS.iter().map(|(name, _)| *name);
    let builtins = builtins.filter(|name| *name != "matches");
    assert_eq!(texts("BuiltinName"), builtins.collect::<BTreeSet<_>>());
}

/// リポジトリにある、全てのプログラム。間違ったプログラムも含む
#[test]
fn programs() {
    let programs = corpus::programs();
    assert!(programs.len() > 3000, "{}", programs.len());
    let differences = find_differences(&programs, |judge, (place, code)| {
        let difference = find_difference(judge, code);
        Vec::from_iter(difference.map(|difference| format!("{place}\n{difference}")))
    });
    assert_same(differences);
}

/// 見本に、文法の全ての部分があるか
#[test]
fn sample() {
    let grammar = read_grammar();
    let judge = Judge::new(&grammar);
    let mut used = HashSet::new();
    let mut wrong = vec![];
    for item in read_sample() {
        let judgements = judge_both(&judge, &item).unwrap();
        wrong.extend(
            judgements
                .into_iter()
                .filter(|it| *it != Judgement::Accepted),
        );
        let errors = Rc::new(RefCell::new(Errors::new()));
        let source = source::tokenize("test.ad".to_string(), item, &errors);
        let input = judge.read(&split_ctor(&source.tokens));
        let mut matcher = Matcher::new(&judge.machine, input);
        matcher.find_tree(grammar.rule("Program"), &mut used);
    }
    assert!(wrong.is_empty(), "{wrong:#?}");
    let mut missing = vec![];
    for rule in grammar.reachable(&["Program"]) {
        if grammar.is_syntax(rule) {
            let rule = &grammar.rules[rule];
            rule.expr.visit(&mut |expr| {
                if !used.contains(&expr.id) {
                    missing.push(format!("{}: {}", rule.name, grammar.show(expr)));
                }
            });
        }
    }
    assert!(
        missing.is_empty(),
        "add them to src/syntax/grammar/sample.ad:\n{}",
        missing.join("\n")
    );
}

/// 文法から作ったものと、そのトークンを1つだけ変えたもの
#[test]
fn generated() {
    const PROGRAMS: usize = 10_000;
    // プログラムのどこに、どの規則を書くか
    const PLACES: [(&str, &str, &str); 8] = [
        ("", "Item", ""),
        ("fn main()", "Block", ""),
        ("fn main() { a =", "Expression", "; }"),
        ("fn main() {", "Assignment", "; }"),
        ("fn main() { match a {", "Pattern", "=> {} } }"),
        ("fn main() { let a: ", "Type", "; }"),
        ("", "Trait", ""),
        ("", "Implementation", ""),
    ];

    let seeds = (0..PROGRAMS).collect::<Vec<_>>();
    let seeds = seeds.chunks(500).collect::<Vec<_>>();
    let differences = find_differences(&seeds, |judge, seeds| {
        let grammar = judge.machine.grammar;
        let generator = Generator::new(grammar);
        let differences = seeds.iter().filter_map(|seed| {
            let mut random = Random::new(*seed);
            let (before, rule, after) = random.choose(&PLACES);
            let mut code = before.to_string();
            generator.generate(&mut random, grammar.rule(rule), &mut code);
            code.push_str(after);
            if seed % 2 == 1 {
                let ranges = corpus::token_ranges(&code);
                code = corpus::change_token(&mut random, &code, &ranges);
            }
            let difference = find_difference(judge, &code)?;
            Some(format!("{difference}\n{code}"))
        });
        differences.collect()
    });
    assert_same(differences);
}

/// 見本のトークンを、1つだけ変えたもの
#[test]
fn changed_tokens() {
    const CHANGES: usize = 20_000;

    let items = read_sample();
    let items = items.iter().map(|item| (item, corpus::token_ranges(item)));
    let items = items.collect::<Vec<(&String, Vec<Range<usize>>)>>();
    let seeds = (0..CHANGES).collect::<Vec<_>>();
    let differences = find_differences(&seeds, |judge, seed| {
        let mut random = Random::new(*seed);
        let (item, ranges) = random.choose(&items);
        let code = corpus::change_token(&mut random, item, ranges);
        let difference = find_difference(judge, &code);
        Vec::from_iter(difference.map(|difference| format!("{difference}\n{code}")))
    });
    assert_same(differences);
}
