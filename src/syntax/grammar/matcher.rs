//! トークンか文字の並びが、文法の規則に当てはまるかを調べる
//!
//! 規則ごとに、当てはまる場合の終わりの位置を全て求める。結果を覚えておくので、同じ場所を何度も調べることはない

use crate::syntax::grammar::ebnf::{Expr, ExprKind, Grammar, Terminal};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::rc::Rc;

/// 調べ方。文字の並びを調べるか、トークンの並びを調べるかによって、別のものを作る
pub struct Machine<'g> {
    pub grammar: &'g Grammar,
    /// トークンの種類の名前を、中身を調べずに、1つのトークンとして扱うか
    is_syntax: bool,
    /// それぞれの規則の、先頭になるもの
    starts: Vec<Start>,
    special: Option<Special>,
}

/// 規則の先頭になるもの
#[derive(Clone, Debug, Default, PartialEq)]
struct Start {
    terminals: HashSet<Terminal>,
    /// 空の並びにも当てはまるか
    is_nullable: bool,
}

/// EBNFでは表せない規則。文法のページでは、文章で説明している
struct Special {
    /// 構造体の式を、括弧の中にしか書けない規則
    headers: [usize; 3],
    struct_expr: usize,
    /// ブロックのある式で始まる場合は、その後ろに`.`か`?`が必要になる規則
    without_block: usize,
    with_block: usize,
    /// `with_block`の後ろに続けられるもの
    continues: [Terminal; 2],
    open: [Terminal; 3],
    close: [Terminal; 3],
}

impl Special {
    fn new(grammar: &Grammar) -> Special {
        let text = |text: &str| {
            let position = grammar.texts.iter().position(|other| other == text);
            Terminal::Text(position.expect("the text must be in the grammar"))
        };
        Special {
            headers: ["HeaderExpression", "HeaderCondition", "HeaderOperand"]
                .map(|name| grammar.rule(name)),
            struct_expr: grammar.rule("StructExpression"),
            without_block: grammar.rule("ExpressionWithoutBlock"),
            with_block: grammar.rule("ExpressionWithBlock"),
            continues: [".", "?"].map(text),
            open: ["(", "[", "{"].map(text),
            close: [")", "]", "}"].map(text),
        }
    }
}

impl<'g> Machine<'g> {
    /// 文字の並びを調べる
    pub fn for_chars(grammar: &'g Grammar) -> Machine<'g> {
        Machine::new(grammar, false)
    }

    /// トークンの並びを調べる
    pub fn for_tokens(grammar: &'g Grammar) -> Machine<'g> {
        Machine::new(grammar, true)
    }

    fn new(grammar: &'g Grammar, is_syntax: bool) -> Machine<'g> {
        let mut machine = Machine {
            grammar,
            is_syntax,
            starts: vec![Start::default(); grammar.rules.len()],
            special: is_syntax.then(|| Special::new(grammar)),
        };
        // 規則は互いに使い合うので、変わらなくなるまで繰り返す
        loop {
            let find = |(i, _)| machine.find_start_of_rule(i);
            let starts = grammar.rules.iter().enumerate().map(find).collect();
            if starts == machine.starts {
                return machine;
            }
            machine.starts = starts;
        }
    }

    fn is_token(&self, rule: usize) -> bool {
        self.is_syntax && !self.grammar.is_syntax(rule)
    }

    fn find_start_of_rule(&self, rule: usize) -> Start {
        if !self.is_syntax && self.grammar.is_syntax(rule) {
            // 文字の並びの中の構文は、調べられないので、何にも当てはまらないことにする
            return Start::default();
        }
        if self.is_token(rule) {
            return Start {
                terminals: HashSet::from([Terminal::Token(rule)]),
                is_nullable: false,
            };
        }
        self.find_start(&self.grammar.rules[rule].expr)
    }

    fn find_start(&self, expr: &Expr) -> Start {
        match &expr.kind {
            ExprKind::Terminal(terminal) => Start {
                terminals: HashSet::from([*terminal]),
                is_nullable: false,
            },
            ExprKind::Rule(rule) => self.starts[*rule].clone(),
            ExprKind::Optional(expr) => Start {
                is_nullable: true,
                ..self.find_start(expr)
            },
            ExprKind::Repeat { expr, can_omit } => {
                let start = self.find_start(expr);
                Start {
                    is_nullable: start.is_nullable || *can_omit,
                    ..start
                }
            }
            ExprKind::Choice(exprs) => {
                let mut all = Start::default();
                for start in exprs.iter().map(|expr| self.find_start(expr)) {
                    all.terminals.extend(start.terminals);
                    all.is_nullable |= start.is_nullable;
                }
                all
            }
            ExprKind::Sequence(exprs) => {
                let mut all = Start::default();
                for start in exprs.iter().map(|expr| self.find_start(expr)) {
                    all.terminals.extend(start.terminals);
                    if !start.is_nullable {
                        return all;
                    }
                }
                all.is_nullable = true;
                all
            }
        }
    }

    /// 文字の並び`text`の、それぞれの位置に当てはまるもの
    pub fn read_chars(&self, text: &str) -> Vec<Vec<(Terminal, usize)>> {
        let chars = text.chars().collect::<Vec<_>>();
        let found = (0..chars.len()).map(|i| {
            let texts = self.grammar.texts.iter().enumerate();
            let texts = texts.filter_map(|(id, text)| {
                let mut others = chars[i..].iter();
                let is_matched = text.chars().all(|c| others.next() == Some(&c));
                is_matched.then(|| (Terminal::Text(id), text.chars().count()))
            });
            let classes = self.grammar.classes.iter().enumerate();
            let classes = classes.filter(|(_, class)| class.contains(chars[i]));
            texts
                .chain(classes.map(|(id, _)| (Terminal::Class(id), 1)))
                .collect()
        });
        found.chain([vec![]]).collect()
    }
}

/// 規則に当てはまった並び
#[derive(Debug)]
pub struct Tree {
    pub rule: usize,
    /// 含まれる規則か、並びの中の位置
    pub children: Vec<Child>,
}

#[derive(Debug)]
pub enum Child {
    Tree(Tree),
    Terminal(usize),
}

/// 1つの並びを調べる
pub struct Matcher<'m, 'g> {
    machine: &'m Machine<'g>,
    /// それぞれの位置に当てはまるものと、その長さ。最後の位置では空になる
    input: Vec<Vec<(Terminal, usize)>>,
    /// 規則と、始まりの位置と、構造体の式を書けない場所かどうかの組から求めた、終わりの位置
    known: HashMap<(usize, usize, bool), Rc<Vec<usize>>>,
    /// 当てはまった、最も後ろの位置。ここにあるものが、規則に合わない
    pub furthest: usize,
}

impl<'m, 'g> Matcher<'m, 'g> {
    pub fn new(machine: &'m Machine<'g>, input: Vec<Vec<(Terminal, usize)>>) -> Self {
        Matcher {
            machine,
            input,
            known: HashMap::new(),
            furthest: 0,
        }
    }

    /// 全体が`rule`に当てはまるか
    pub fn is_match(&mut self, rule: usize) -> bool {
        let end = self.input.len() - 1;
        self.find_rule_ends(rule, 0, false).contains(&end)
    }

    /// `begin`から`rule`が当てはまる場合の、終わりの位置
    pub fn find_ends_of(&mut self, rule: usize, begin: usize) -> Rc<Vec<usize>> {
        self.find_rule_ends(rule, begin, false)
    }

    fn is_at(&self, position: usize, terminal: Terminal) -> bool {
        let found = self.input[position].iter();
        found.into_iter().any(|(other, _)| *other == terminal)
    }

    /// `begin`から`rule`が当てはまる場合の、終わりの位置。`is_header`は、構造体の式を書けない場所か
    fn find_rule_ends(&mut self, rule: usize, begin: usize, is_header: bool) -> Rc<Vec<usize>> {
        let start = &self.machine.starts[rule];
        let is_start = |(terminal, _): &(Terminal, usize)| start.terminals.contains(terminal);
        if !start.is_nullable && !self.input[begin].iter().any(is_start) {
            return Rc::default();
        }
        if self.machine.is_token(rule) {
            let ends = self.find_terminal_ends(Terminal::Token(rule), begin);
            return Rc::new(ends);
        }
        if let Some(ends) = self.known.get(&(rule, begin, is_header)) {
            return Rc::clone(ends);
        }
        let ends = if self.is_forbidden(rule, begin, is_header) {
            vec![]
        } else {
            let is_header = is_header || self.is_header(rule);
            let machine = self.machine;
            self.find_ends(&machine.grammar.rules[rule].expr, &[begin], is_header)
        };
        let ends = Rc::new(ends);
        self.known
            .insert((rule, begin, is_header), Rc::clone(&ends));
        ends
    }

    fn is_header(&self, rule: usize) -> bool {
        let special = self.machine.special.as_ref();
        special.is_some_and(|special| special.headers.contains(&rule))
    }

    /// EBNFで表せない決まりによって、`begin`から`rule`を書けないか
    fn is_forbidden(&mut self, rule: usize, begin: usize, is_header: bool) -> bool {
        let Some(special) = &self.machine.special else {
            return false;
        };
        if rule == special.struct_expr {
            return is_header;
        }
        if rule != special.without_block {
            return false;
        }
        let ends = self.find_rule_ends(special.with_block, begin, is_header);
        ends.last().is_some_and(|end| {
            let mut continues = special.continues.iter();
            !continues.any(|terminal| self.is_at(*end, *terminal))
        })
    }

    fn find_terminal_ends(&mut self, terminal: Terminal, begin: usize) -> Vec<usize> {
        let found = self.input[begin].iter();
        let found = found.filter(|(other, _)| *other == terminal);
        let ends = found.map(|(_, len)| begin + len).collect::<Vec<_>>();
        self.furthest = ends.iter().fold(self.furthest, |a, b| a.max(*b));
        ends
    }

    /// `begins`のどれかから`expr`が当てはまる場合の、終わりの位置。小さい順に並べる
    fn find_ends(&mut self, expr: &Expr, begins: &[usize], is_header: bool) -> Vec<usize> {
        let mut ends = BTreeSet::new();
        match &expr.kind {
            ExprKind::Terminal(terminal) => {
                for begin in begins {
                    ends.extend(self.find_terminal_ends(*terminal, *begin));
                }
            }
            ExprKind::Rule(rule) => {
                for begin in begins {
                    ends.extend(self.find_rule_ends(*rule, *begin, is_header).iter());
                }
            }
            ExprKind::Optional(expr) => {
                ends.extend(begins);
                ends.extend(self.find_ends(expr, begins, is_header));
            }
            ExprKind::Repeat { expr, can_omit } => {
                let mut rest = begins.to_vec();
                while !rest.is_empty() {
                    rest = self.find_ends(expr, &rest, is_header);
                    rest.retain(|end| ends.insert(*end));
                }
                if *can_omit {
                    ends.extend(begins);
                }
            }
            ExprKind::Choice(exprs) => {
                for expr in exprs {
                    ends.extend(self.find_ends(expr, begins, is_header));
                }
            }
            ExprKind::Sequence(exprs) => {
                let mut current = begins.to_vec();
                for (expr, is_header) in exprs.iter().zip(self.headers_in(exprs, is_header)) {
                    if current.is_empty() {
                        break;
                    }
                    current = self.find_ends(expr, &current, is_header);
                }
                return current;
            }
        }
        ends.into_iter().collect()
    }

    /// `exprs`のそれぞれが、構造体の式を書けない場所か。括弧の中では書ける
    fn headers_in(&self, exprs: &[Expr], is_header: bool) -> Vec<bool> {
        let Some(special) = self.machine.special.as_ref().filter(|_| is_header) else {
            return vec![false; exprs.len()];
        };
        let mut depth = 0;
        let headers = exprs.iter().map(|expr| {
            if let ExprKind::Terminal(terminal) = &expr.kind {
                depth += usize::from(special.open.contains(terminal));
                depth -= usize::from(special.close.contains(terminal));
            }
            depth == 0
        });
        headers.collect()
    }

    /// 全体が`rule`に当てはまる場合に、当てはまり方の1つを求める。使った式の番号を、`used`に加える
    pub fn find_tree(&mut self, rule: usize, used: &mut HashSet<usize>) -> Option<Tree> {
        let end = self.input.len() - 1;
        self.is_match(rule)
            .then(|| self.build_tree(rule, 0..end, false, used))
    }

    fn build_tree(
        &mut self,
        rule: usize,
        range: std::ops::Range<usize>,
        is_header: bool,
        used: &mut HashSet<usize>,
    ) -> Tree {
        let mut tree = Tree {
            rule,
            children: vec![],
        };
        if self.machine.is_token(rule) {
            tree.children.push(Child::Terminal(range.start));
            return tree;
        }
        let machine = self.machine;
        let expr = &machine.grammar.rules[rule].expr;
        let is_header = is_header || self.is_header(rule);
        self.build_children(expr, range, is_header, used, &mut tree.children);
        tree
    }

    /// `range`が`expr`に当てはまることが、分かっている場合の当てはまり方
    fn build_children(
        &mut self,
        expr: &Expr,
        range: std::ops::Range<usize>,
        is_header: bool,
        used: &mut HashSet<usize>,
        children: &mut Vec<Child>,
    ) {
        used.insert(expr.id);
        match &expr.kind {
            ExprKind::Terminal(_) => children.push(Child::Terminal(range.start)),
            ExprKind::Rule(rule) => {
                let tree = self.build_tree(*rule, range, is_header, used);
                children.push(Child::Tree(tree));
            }
            ExprKind::Optional(expr) => {
                if !range.is_empty() {
                    self.build_children(expr, range, is_header, used, children);
                }
            }
            ExprKind::Choice(exprs) => {
                let begins = [range.start];
                let mut exprs = exprs.iter();
                let expr = exprs
                    .find(|expr| {
                        self.find_ends(expr, &begins, is_header)
                            .contains(&range.end)
                    })
                    .expect("one of the choices must match");
                self.build_children(expr, range, is_header, used, children);
            }
            ExprKind::Repeat { expr, .. } => {
                // それぞれの位置の、1つ前の位置
                let mut previous = HashMap::new();
                let mut rest = vec![range.start];
                while let Some(begin) = rest.pop() {
                    for end in self.find_ends(expr, &[begin], is_header) {
                        if end > begin && !previous.contains_key(&end) {
                            previous.insert(end, begin);
                            rest.push(end);
                        }
                    }
                }
                let mut ranges = vec![];
                let mut end = range.end;
                while end != range.start {
                    let begin = previous[&end];
                    ranges.push(begin..end);
                    end = begin;
                }
                for range in ranges.into_iter().rev() {
                    self.build_children(expr, range, is_header, used, children);
                }
            }
            ExprKind::Sequence(exprs) => {
                let headers = self.headers_in(exprs, is_header);
                let mut begins = vec![vec![range.start]];
                for (expr, is_header) in exprs.iter().zip(&headers) {
                    let ends = self.find_ends(expr, &begins[begins.len() - 1], *is_header);
                    begins.push(ends);
                }
                // 後ろから順に、`end`で終わる始まりの位置を選ぶ
                let mut ranges = vec![];
                let mut end = range.end;
                for (i, expr) in exprs.iter().enumerate().rev() {
                    let begin = begins[i].iter().copied().find(|begin| {
                        let ends = self.find_ends(expr, &[*begin], headers[i]);
                        ends.contains(&end)
                    });
                    let begin = begin.expect("one of the positions must match");
                    ranges.push(begin..end);
                    end = begin;
                }
                for (i, range) in ranges.into_iter().rev().enumerate() {
                    self.build_children(&exprs[i], range, headers[i], used, children);
                }
            }
        }
    }
}
