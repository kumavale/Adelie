//! 演算子の優先順位と、結合する向き

use crate::error::Errors;
use crate::package::layout::Layout;
use crate::source;
use crate::syntax::ast::{Node, NodeKind, ShortCircuitOpKind};
use crate::syntax::grammar::matcher::{Child, Matcher, Tree};
use crate::syntax::grammar::{Judge, read_grammar};
use crate::syntax::item::ItemKind;
use crate::syntax::parser::Parser;
use std::cell::RefCell;
use std::collections::HashSet;
use std::rc::Rc;

const PREFIXES: [&str; 7] = ["", "-", "!", "*", "&", "&mut ", "&&"];
const SUFFIXES: [&str; 8] = [
    "",
    ".b",
    "[b]",
    "?",
    "()",
    ".b()",
    " as i32",
    " as i32 as u8",
];

/// 優先順位を表す規則に書いた、2つの値の間の演算子
fn binary_operators(judge: &Judge) -> Vec<String> {
    let grammar = judge.machine.grammar;
    let rules = [
        "AssignmentOperator",
        "Range",
        "Or",
        "And",
        "Equality",
        "Comparison",
        "BitOr",
        "BitXor",
        "BitAnd",
        "Shift",
        "Sum",
        "Product",
    ];
    let texts = rules
        .iter()
        .flat_map(|rule| grammar.texts_in(grammar.rule(rule)));
    texts.map(str::to_string).collect()
}

/// 文法での、値の組み合わせ方。1つの演算子ごとに、`( )`で囲む
fn show_tree(judge: &Judge, tree: &Tree, texts: &[&str]) -> String {
    let mut parts = vec![];
    let mut terminals = vec![];
    for child in &tree.children {
        match child {
            Child::Terminal(i) => terminals.push(texts[*i]),
            Child::Tree(tree) => parts.push(tree),
        }
    }
    let show = |tree: &Tree| show_tree(judge, tree, texts);
    let wrap = |count| (0..count).fold(show(parts[0]), |value, _| format!("({value})"));
    match &*judge.machine.grammar.rules[tree.rule].name {
        "IDENTIFIER" => "a".to_string(),
        // `&&a`は、`&(&a)`になる
        "Unary" if terminals.first() == Some(&"&&") => wrap(2),
        "Unary" => wrap(terminals.len().min(1)),
        "Cast" => wrap(terminals.len()),
        // `?`以外は、`Member`などの規則になる
        "Postfix" => wrap(parts.len() - 1 + terminals.len()),
        "Assignment" if parts.len() == 3 => format!("({} {})", show(parts[0]), show(parts[2])),
        // どちらから組み合わせても、同じ意味になる
        "Or" | "And" if parts.len() > 1 => {
            let parts = parts.iter().map(|tree| show(tree));
            format!("({})", parts.collect::<Vec<_>>().join(" "))
        }
        _ => {
            let rest = parts.iter().skip(1).map(|tree| show(tree));
            rest.fold(show(parts[0]), |left, right| format!("({left} {right})"))
        }
    }
}

/// コンパイラでの、値の組み合わせ方。`v[f()] = g()`のように、別の式に置き換えたものは調べられないので、`None`を返す
fn show_node(node: &Node) -> Option<String> {
    let operands: Vec<&Node> = match &node.kind {
        NodeKind::Semi { expr } => return show_node(expr),
        NodeKind::Block { stmts } if stmts.len() == 1 => return show_node(&stmts[0]),
        NodeKind::ShortCircuitOp { kind, .. } => find_operands(node, *kind),
        NodeKind::BinaryOp { lhs, rhs, .. } | NodeKind::Assign { lhs, rhs } => vec![&**lhs, rhs],
        NodeKind::Range { begin, end, .. } => vec![begin, end],
        NodeKind::UnaryOp { expr, .. }
        | NodeKind::Cast { expr, .. }
        | NodeKind::Try { expr, .. }
        | NodeKind::Field { expr, .. }
        | NodeKind::Method { expr, .. }
        | NodeKind::ArrayRef { expr, .. } => vec![expr],
        NodeKind::Path { .. } => return Some("a".to_string()),
        NodeKind::Call { .. } => return Some("(a)".to_string()),
        _ => return None,
    };
    let operands = operands.into_iter().map(show_node);
    let operands = operands.collect::<Option<Vec<_>>>()?;
    Some(format!("({})", operands.join(" ")))
}

/// `a && b && c`のように、同じ演算子で続けた値
fn find_operands<'n, 'a>(node: &'n Node<'a>, operator: ShortCircuitOpKind) -> Vec<&'n Node<'a>> {
    match &node.kind {
        NodeKind::ShortCircuitOp { kind, lhs, rhs } if *kind == operator => {
            let mut operands = find_operands(lhs, operator);
            operands.extend(find_operands(rhs, operator));
            operands
        }
        _ => vec![node],
    }
}

/// `expr`の値の組み合わせ方を、コンパイラと文法で比べる。比べられない場合は`false`を返す
fn compare(judge: &Judge, expr: &str) -> bool {
    let code = format!("const A: bool = {expr};");
    let errors = Rc::new(RefCell::new(Errors::new()));
    let source = source::tokenize("test.ad".to_string(), code.clone(), &errors);
    let std = source::tokenize("std".to_string(), String::new(), &errors);
    let layout = Layout::of_file(&source.file.path);
    let mut parser = Parser::new(&layout, &source, &std, Rc::clone(&errors));
    let items = parser.check_syntax();
    if errors.borrow().any_deny() {
        return false;
    }
    let ItemKind::Fn(constant) = &items[0].kind else {
        panic!("{code}");
    };

    let Some(compiler) = show_node(&constant.statements.borrow()) else {
        return false;
    };
    let input = judge.read(&source.tokens);
    let program = judge.machine.grammar.rule("Program");
    let tree = Matcher::new(&judge.machine, input).find_tree(program, &mut HashSet::new());
    let tree = tree.unwrap_or_else(|| panic!("{code}"));
    let texts = source.tokens.iter();
    let texts = texts.map(|token| &code[token.bytes.clone()]);
    let texts = texts.collect::<Vec<_>>();
    let expression = find_expression(judge, &tree).expect("the constant has a value");
    assert_eq!(compiler, show_tree(judge, expression, &texts), "{expr}");
    true
}

/// 最も外側の`Expression`
fn find_expression<'t>(judge: &Judge, tree: &'t Tree) -> Option<&'t Tree> {
    if judge.machine.grammar.rules[tree.rule].name == "Expression" {
        return Some(tree);
    }
    let mut trees = tree.children.iter().filter_map(|child| match child {
        Child::Tree(tree) => Some(tree),
        Child::Terminal(_) => None,
    });
    trees.find_map(|tree| find_expression(judge, tree))
}

#[test]
fn precedence() {
    let grammar = read_grammar();
    let judge = Judge::new(&grammar);
    let operators = binary_operators(&judge);
    let mut compared = 0;
    let mut compare = |expr: String| compared += usize::from(compare(&judge, &expr));
    for first in &operators {
        for second in &operators {
            compare(format!("a {first} a {second} a"));
        }
        for prefix in PREFIXES {
            for suffix in SUFFIXES {
                compare(format!("{prefix}a{suffix} {first} a"));
                compare(format!("a {first} {prefix}a{suffix}"));
            }
        }
    }
    assert!(compared > 2000, "{compared}");
}
