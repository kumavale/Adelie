//! 文法から、プログラムを作る

use crate::syntax::grammar::corpus::Random;
use crate::syntax::grammar::ebnf::{Expr, ExprKind, Grammar, Terminal};

/// 1つのプログラムに使う、規則の深さ。超えた後は、最も浅くなるものを選ぶ
const MAX_DEPTH: usize = 12;

pub struct Generator<'g> {
    grammar: &'g Grammar,
    /// それぞれの規則の、最も浅い場合の深さ
    depths: Vec<usize>,
}

impl<'g> Generator<'g> {
    pub fn new(grammar: &'g Grammar) -> Generator<'g> {
        let mut generator = Generator {
            grammar,
            depths: vec![usize::MAX; grammar.rules.len()],
        };
        loop {
            let depths = grammar.rules.iter().map(|rule| {
                let depth = generator.depth(&rule.expr);
                depth.saturating_add(1)
            });
            let depths = depths.collect::<Vec<_>>();
            if depths == generator.depths {
                return generator;
            }
            generator.depths = depths;
        }
    }

    fn depth(&self, expr: &Expr) -> usize {
        let depths = |exprs: &'_ [Expr]| {
            exprs
                .iter()
                .map(|expr| self.depth(expr))
                .collect::<Vec<_>>()
        };
        match &expr.kind {
            ExprKind::Terminal(_) | ExprKind::Optional(_) => 0,
            ExprKind::Repeat { can_omit: true, .. } => 0,
            ExprKind::Repeat { expr, .. } => self.depth(expr),
            ExprKind::Rule(rule) if !self.grammar.is_syntax(*rule) => 0,
            ExprKind::Rule(rule) => self.depths[*rule],
            ExprKind::Sequence(exprs) => depths(exprs).into_iter().max().unwrap_or(0),
            ExprKind::Choice(exprs) => depths(exprs).into_iter().min().unwrap_or(0),
        }
    }

    /// `rule`に当てはまるプログラムを作って、`code`の後ろに加える
    pub fn generate(&self, random: &mut Random, rule: usize, code: &mut String) {
        self.write_rule(random, rule, 0, code);
    }

    fn write_rule(&self, random: &mut Random, rule: usize, depth: usize, code: &mut String) {
        let name = &*self.grammar.rules[rule].name;
        if self.grammar.is_syntax(rule) {
            return self.write(random, &self.grammar.rules[rule].expr, depth + 1, code);
        }
        let examples: &[&str] = match name {
            "IDENTIFIER" => &["a", "b", "c", "T", "Point"],
            "UPPER_IDENTIFIER" => &["A", "None"],
            "KEYWORD" => &["in", "type"],
            "LABEL" => &["'a"],
            "TUPLE_INDEX" => &["0", "1"],
            "INTEGER" => &["1", "0x1F"],
            "FLOAT" => &["1.5"],
            "INTEGER_TYPE" => &["i32", "u8"],
            "FLOAT_TYPE" => &["f64"],
            "CHAR" => &["'x'"],
            "BYTE" => &["b'x'"],
            "STRING" => &["\"s\""],
            _ => panic!("no examples of `{name}`"),
        };
        // `1u8`のように、数字と型の間には、空白を書けない
        if !name.ends_with("_TYPE") || !code.ends_with(|c: char| c.is_ascii_hexdigit()) {
            code.push(' ');
        }
        code.push_str(random.choose(examples));
    }

    fn write(&self, random: &mut Random, expr: &Expr, depth: usize, code: &mut String) {
        let is_deep = depth > MAX_DEPTH;
        match &expr.kind {
            ExprKind::Terminal(Terminal::Text(text)) => {
                code.push(' ');
                code.push_str(&self.grammar.texts[*text]);
            }
            ExprKind::Terminal(_) => panic!("a token cannot be in a syntactic rule"),
            ExprKind::Rule(rule) => self.write_rule(random, *rule, depth, code),
            ExprKind::Sequence(exprs) => {
                exprs
                    .iter()
                    .for_each(|expr| self.write(random, expr, depth, code));
            }
            ExprKind::Choice(exprs) if is_deep => {
                let shallow = exprs.iter().min_by_key(|expr| self.depth(expr));
                self.write(random, shallow.unwrap(), depth, code);
            }
            ExprKind::Choice(exprs) => {
                let expr = random.choose(exprs);
                self.write(random, expr, depth, code);
            }
            ExprKind::Optional(expr) => {
                if !is_deep && random.next(3) == 0 {
                    self.write(random, expr, depth, code);
                }
            }
            ExprKind::Repeat { expr, can_omit } => {
                let count = if is_deep { 0 } else { random.next(3) };
                for _ in 0..count.max(usize::from(!can_omit)) {
                    self.write(random, expr, depth, code);
                }
            }
        }
    }
}
