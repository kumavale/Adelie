//! 文法のページに書いた、[W3CのEBNF](https://www.w3.org/TR/xml/#sec-notation)を読む

use std::collections::{BTreeSet, HashMap};
use std::iter::Peekable;
use std::ops::RangeInclusive;
use std::str::Chars;

/// 規則の右側の一部
#[derive(Clone, Debug)]
pub struct Expr {
    /// 文法全体で重ならない番号
    pub id: usize,
    pub kind: ExprKind,
}

#[derive(Clone, Debug)]
pub enum ExprKind {
    /// `A B`
    Sequence(Vec<Expr>),
    /// `A | B`
    Choice(Vec<Expr>),
    /// `A?`
    Optional(Box<Expr>),
    /// `A*`か`A+`
    Repeat {
        expr: Box<Expr>,
        can_omit: bool,
    },
    /// 規則の番号
    Rule(usize),
    Terminal(Terminal),
}

/// それ以上は分けられないもの
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Terminal {
    /// `'fn'`。`Grammar::texts`の中の番号
    Text(usize),
    /// `[a-z]`。`Grammar::classes`の中の番号
    Class(usize),
    /// トークンの種類。規則の番号
    Token(usize),
}

/// `[a-z]`か`[^a-z]`
#[derive(Clone, Debug, PartialEq)]
pub struct Class {
    ranges: Vec<RangeInclusive<char>>,
    is_negated: bool,
}

impl Class {
    pub fn contains(&self, c: char) -> bool {
        self.ranges.iter().any(|range| range.contains(&c)) != self.is_negated
    }
}

#[derive(Clone, Debug)]
pub struct Rule {
    pub name: String,
    pub expr: Expr,
}

#[derive(Clone, Debug, Default)]
pub struct Grammar {
    pub rules: Vec<Rule>,
    pub texts: Vec<String>,
    pub classes: Vec<Class>,
}

/// EBNFの字句
#[derive(Clone, Debug, PartialEq)]
enum Word {
    Name(String),
    Text(String),
    Class(Class),
    /// `::=`
    Define,
    Symbol(char),
}

impl Grammar {
    /// `page`の中の、EBNFのコードブロックを全て読む。誤りがあれば`panic!`する
    pub fn from_page(page: &str) -> Grammar {
        let mut code = String::new();
        let mut is_ebnf = false;
        for line in page.lines() {
            match line {
                "```ebnf" => is_ebnf = true,
                "```" => is_ebnf = false,
                _ if is_ebnf => code.extend([line, "\n"]),
                _ => (),
            }
        }
        Reader::new(&code).read()
    }

    /// `name`の規則の番号
    pub fn rule(&self, name: &str) -> usize {
        let position = self.rules.iter().position(|rule| rule.name == name);
        position.unwrap_or_else(|| panic!("`{name}` is not defined"))
    }

    /// 文字の並びではなく、トークンの並びを表す規則か。トークンの名前は、全て大文字になる
    pub fn is_syntax(&self, rule: usize) -> bool {
        self.rules[rule].name.contains(char::is_lowercase)
    }

    /// `roots`から使われている、全ての規則の番号
    pub fn reachable(&self, roots: &[&str]) -> BTreeSet<usize> {
        let mut found = BTreeSet::new();
        let mut rest = roots.iter().map(|name| self.rule(name)).collect::<Vec<_>>();
        while let Some(rule) = rest.pop() {
            if found.insert(rule) {
                self.rules[rule].expr.visit(&mut |expr| {
                    if let ExprKind::Rule(rule) = expr.kind {
                        rest.push(rule);
                    }
                });
            }
        }
        found
    }

    /// `rule`に直接書いた、`'`で囲んだ文字の並び
    pub fn texts_in(&self, rule: usize) -> BTreeSet<&str> {
        let mut texts = BTreeSet::new();
        self.rules[rule].expr.visit(&mut |expr| {
            if let ExprKind::Terminal(Terminal::Text(text)) = expr.kind {
                texts.insert(&*self.texts[text]);
            }
        });
        texts
    }

    /// EBNFに戻す。エラーの表示に使う
    pub fn show(&self, expr: &Expr) -> String {
        let join = |exprs: &[Expr], separator: &str| {
            let exprs = exprs.iter().map(|expr| self.show(expr));
            exprs.collect::<Vec<_>>().join(separator)
        };
        match &expr.kind {
            ExprKind::Sequence(exprs) => format!("( {} )", join(exprs, " ")),
            ExprKind::Choice(exprs) => format!("( {} )", join(exprs, " | ")),
            ExprKind::Optional(expr) => format!("{}?", self.show(expr)),
            ExprKind::Repeat { expr, can_omit } => {
                format!("{}{}", self.show(expr), if *can_omit { '*' } else { '+' })
            }
            ExprKind::Rule(rule) | ExprKind::Terminal(Terminal::Token(rule)) => {
                self.rules[*rule].name.clone()
            }
            ExprKind::Terminal(Terminal::Text(text)) => format!("'{}'", self.texts[*text]),
            ExprKind::Terminal(Terminal::Class(class)) => format!("{:?}", self.classes[*class]),
        }
    }
}

impl Expr {
    /// 自身と、含まれる全ての式について、`f`を呼び出す
    pub fn visit(&self, f: &mut impl FnMut(&Expr)) {
        f(self);
        match &self.kind {
            ExprKind::Sequence(exprs) | ExprKind::Choice(exprs) => {
                exprs.iter().for_each(|expr| expr.visit(f));
            }
            ExprKind::Optional(expr) | ExprKind::Repeat { expr, .. } => expr.visit(f),
            ExprKind::Rule(_) | ExprKind::Terminal(_) => (),
        }
    }
}

struct Reader {
    words: Vec<Word>,
    idx: usize,
    grammar: Grammar,
    names: HashMap<String, usize>,
    last_id: usize,
}

impl Reader {
    fn new(code: &str) -> Reader {
        let mut words = vec![];
        let mut chars = code.chars().peekable();
        while let Some(c) = chars.next() {
            words.push(match c {
                ' ' | '\n' => continue,
                '#' => {
                    let c = read_code_point(&mut chars);
                    Word::Class(Class {
                        ranges: std::iter::once(c..=c).collect(),
                        is_negated: false,
                    })
                }
                '\'' | '"' => Word::Text(chars.by_ref().take_while(|other| *other != c).collect()),
                '[' => Word::Class(read_class(&mut chars)),
                ':' => {
                    assert!(chars.next() == Some(':') && chars.next() == Some('='));
                    Word::Define
                }
                c if c.is_ascii_alphabetic() => {
                    let mut name = c.to_string();
                    while let Some(c) = chars.next_if(|c| c.is_ascii_alphanumeric() || *c == '_') {
                        name.push(c);
                    }
                    Word::Name(name)
                }
                '(' | ')' | '|' | '?' | '*' | '+' => Word::Symbol(c),
                _ => panic!("unexpected character in the grammar: `{c}`"),
            });
        }
        Reader {
            words,
            idx: 0,
            grammar: Grammar::default(),
            names: HashMap::new(),
            last_id: 0,
        }
    }

    fn read(mut self) -> Grammar {
        for pair in self.words.windows(2) {
            if let [Word::Name(name), Word::Define] = pair {
                let found = self.names.insert(name.clone(), self.names.len());
                assert!(found.is_none(), "`{name}` is defined twice");
            }
        }
        while let Some(word) = self.words.get(self.idx).cloned() {
            let Word::Name(name) = word else {
                panic!("expected the name of a rule, found {word:?}");
            };
            assert_eq!(self.words[self.idx + 1], Word::Define, "after `{name}`");
            self.idx += 2;
            let expr = self.read_choice();
            self.grammar.rules.push(Rule { name, expr });
        }
        self.grammar
    }

    fn new_expr(&mut self, kind: ExprKind) -> Expr {
        self.last_id += 1;
        Expr {
            id: self.last_id,
            kind,
        }
    }

    fn eat(&mut self, symbol: char) -> bool {
        let is_matched = self.words.get(self.idx) == Some(&Word::Symbol(symbol));
        self.idx += usize::from(is_matched);
        is_matched
    }

    fn read_choice(&mut self) -> Expr {
        let mut exprs = vec![self.read_sequence()];
        while self.eat('|') {
            exprs.push(self.read_sequence());
        }
        match exprs.len() {
            1 => exprs.remove(0),
            _ => self.new_expr(ExprKind::Choice(exprs)),
        }
    }

    fn read_sequence(&mut self) -> Expr {
        let mut exprs = vec![];
        while let Some(word) = self.words.get(self.idx)
            && !matches!(word, Word::Symbol('|' | ')'))
            && self.words.get(self.idx + 1) != Some(&Word::Define)
        {
            exprs.push(self.read_repeat());
        }
        match exprs.len() {
            0 => panic!("the right side of a rule is empty"),
            1 => exprs.remove(0),
            _ => self.new_expr(ExprKind::Sequence(exprs)),
        }
    }

    fn read_repeat(&mut self) -> Expr {
        let mut expr = self.read_term();
        loop {
            let kind = if self.eat('?') {
                ExprKind::Optional(expr.into())
            } else if self.eat('*') {
                let expr = expr.into();
                ExprKind::Repeat {
                    expr,
                    can_omit: true,
                }
            } else if self.eat('+') {
                let expr = expr.into();
                ExprKind::Repeat {
                    expr,
                    can_omit: false,
                }
            } else {
                return expr;
            };
            expr = self.new_expr(kind);
        }
    }

    fn read_term(&mut self) -> Expr {
        if self.eat('(') {
            let expr = self.read_choice();
            assert!(self.eat(')'), "`)` is missing in the grammar");
            return expr;
        }
        let word = self.words[self.idx].clone();
        self.idx += 1;
        let kind = match word {
            Word::Name(name) => {
                let rule = self.names.get(&name);
                ExprKind::Rule(*rule.unwrap_or_else(|| panic!("`{name}` is not defined")))
            }
            Word::Text(text) => {
                assert!(!text.is_empty(), "an empty text in the grammar");
                ExprKind::Terminal(Terminal::Text(find_or_push(&mut self.grammar.texts, text)))
            }
            Word::Class(class) => {
                let class = find_or_push(&mut self.grammar.classes, class);
                ExprKind::Terminal(Terminal::Class(class))
            }
            word => panic!("unexpected {word:?} in the grammar"),
        };
        self.new_expr(kind)
    }
}

fn find_or_push<T: PartialEq>(items: &mut Vec<T>, item: T) -> usize {
    let found = items.iter().position(|other| *other == item);
    found.unwrap_or_else(|| {
        items.push(item);
        items.len() - 1
    })
}

/// `[a-z]`の、`[`より後ろ
fn read_class(chars: &mut Peekable<Chars>) -> Class {
    let is_negated = chars.next_if_eq(&'^').is_some();
    let mut ranges = vec![];
    while chars.next_if_eq(&']').is_none() {
        let begin = read_class_char(chars);
        let mut end = begin;
        // `[+-]`の`-`は、範囲ではなく文字になる
        if chars.peek() == Some(&'-') && chars.clone().nth(1) != Some(']') {
            chars.next();
            end = read_class_char(chars);
        }
        ranges.push(begin..=end);
    }
    Class { ranges, is_negated }
}

/// 文字か、`#xA`のような文字の番号
fn read_class_char(chars: &mut Peekable<Chars>) -> char {
    let c = chars.next().expect("`]` is missing in the grammar");
    if c == '#' && chars.peek() == Some(&'x') {
        read_code_point(chars)
    } else {
        c
    }
}

/// `#xA`の、`#`より後ろ
fn read_code_point(chars: &mut Peekable<Chars>) -> char {
    assert_eq!(chars.next(), Some('x'), "after `#` in the grammar");
    let mut code = 0;
    while let Some(digit) = chars.peek().and_then(|c| c.to_digit(16)) {
        chars.next();
        code = code * 16 + digit;
    }
    char::from_u32(code).expect("an invalid code point in the grammar")
}
