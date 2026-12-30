//! 構文木の、`match`などのパターン

use crate::program::class::EnumDef;
use crate::program::constant::Constant;
use crate::program::object::{EnumObject, Object};
use crate::syntax::ast::{FieldName, Node, Path};
use crate::syntax::token::{Delimiter, Token};
use std::cell::RefCell;
use std::rc::Rc;

/// `match`に変換する前の書き方。`match`以外は、当てはまらない場合の分岐を、`_`の分岐として追加している
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MatchKind {
    Match,
    IfLet {
        has_else: bool,
        /// `&&`の後ろに書いたか
        is_chained: bool,
    },
    WhileLet,
    /// `matches!`
    Matches,
    /// `else`のある`let`
    LetElse,
    /// `for`、`let`、代入、仮引数の分岐は1つだけ
    For,
    Let,
    Assign,
    Param,
}

impl MatchKind {
    /// `else`のある`if let`のように、当てはまらない場合の値があるか
    pub fn is_if_let_with_else(self) -> bool {
        matches!(
            self,
            MatchKind::IfLet { has_else: true, .. } | MatchKind::Matches
        )
    }

    /// `else`のない`if let`か
    pub fn is_if_let_without_else(self) -> bool {
        matches!(
            self,
            MatchKind::IfLet {
                has_else: false,
                ..
            }
        )
    }
}

/// `match`の分岐
#[derive(Clone, Debug, PartialEq)]
pub struct Arm<'a> {
    pub pattern: Pattern<'a>,
    /// `if`の後ろに書いた条件
    pub guard: Option<Node<'a>>,
    pub body: Node<'a>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Pattern<'a> {
    pub kind: PatternKind<'a>,
    pub token: &'a [Token],
}

#[derive(Clone, Debug, PartialEq)]
pub enum PatternKind<'a> {
    /// `_`
    Wildcard,
    /// `()`
    Unit,
    /// 値を入れる変数。`A(x) | B(x)`のように、同じ変数を複数の場所に書くこともある
    Variable(Rc<RefCell<Object>>),
    /// `n @ 1..<=9`。右側に当てはまった値の全体を、左側の変数に入れる。右側に変数はない
    At(Box<Pattern<'a>>, Box<Pattern<'a>>),
    /// `NodeKind::Integer`、`NodeKind::Float`、`NodeKind::String`のいずれか
    Literal(Box<Node<'a>>),
    /// `1..<=9`や`1..`。両端は、`NodeKind::Integer`か`NodeKind::Float`か、定数を表す`NodeKind::Path`
    Range {
        begin: Option<Box<Node<'a>>>,
        end: Option<Box<Node<'a>>>,
        is_inclusive: bool,
    },
    /// `Color::Red`や`Point { x, .. }`のような、`enum`の値か構造体か、`(a, b)`のようなタプルか、
    /// `[a, ..]`のような配列か`Vec`
    Constructor {
        /// タプルと、配列か`Vec`の場合は`None`
        path: Option<Path>,
        fields: Option<PatternFields<'a>>,
        /// 型検査で決まる
        found: Rc<RefCell<Option<Constructor>>>,
    },
    /// `A | B`
    Or(Vec<Pattern<'a>>),
}

impl<'a> Arm<'a> {
    /// パターンの後ろにある式
    pub fn children_mut(&mut self) -> impl Iterator<Item = &mut Node<'a>> {
        self.guard.iter_mut().chain([&mut self.body])
    }
}

/// フィールドのパターン。`( )`の場合は宣言した順番に、`{ }`の場合は名前で対応する。`[ ]`の場合は要素になる
#[derive(Clone, Debug, PartialEq)]
pub struct PatternFields<'a> {
    pub delimiter: Delimiter,
    pub patterns: Vec<Pattern<'a>>,
    /// `{ }`の場合は、それぞれのパターンの、フィールドの名前
    pub names: Vec<FieldName<'a>>,
    /// `..`を書いた場所
    pub rest: Option<usize>,
    /// `[first, rest @ ..]`の、`rest`
    pub rest_variable: Option<Box<Pattern<'a>>>,
    /// それぞれのパターンが、何番目のフィールドに対応するか。型検査で決まる
    pub indexes: Rc<RefCell<Vec<usize>>>,
    /// `&[T]`の要素を調べる場合に、それぞれの要素への参照を入れる変数の名前。型検査で決まる
    pub items: Rc<RefCell<Vec<String>>>,
}

/// パターンに書いた名前が指すもの
#[derive(Clone, Debug, PartialEq)]
pub enum Constructor {
    /// 構造体かタプル
    Struct,
    /// フィールドのない`enum`の値
    Value(Rc<EnumDef>, EnumObject),
    /// フィールドのある`enum`の、値の番号
    Variant(usize),
    /// 配列か`Vec`
    List(ListShape),
    /// `const`で宣言した、数値や文字列など
    Constant(Rc<Constant>),
}

/// 配列か`Vec`のパターンが調べる要素
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ListShape {
    /// 先頭から順番に調べる要素の数
    pub front: usize,
    /// 末尾にある、`..`より後ろの要素の数
    pub back: usize,
    /// `..`があるか。`front`と`back`の間に、他の要素がいくつあってもよい
    pub has_rest: bool,
}

impl ListShape {
    pub fn exact(len: usize) -> Self {
        ListShape {
            front: len,
            back: 0,
            has_rest: false,
        }
    }

    /// 調べる要素の数
    pub fn count(self) -> usize {
        self.front + self.back
    }

    /// `[..]`のように、どの長さの値にも当てはまるか
    pub fn accepts_any(self) -> bool {
        self.accepts(0) && self.has_rest
    }

    /// 長さが`len`の値に当てはまるか
    pub fn accepts(self, len: usize) -> bool {
        self.count() == len || self.has_rest && self.count() < len
    }
}

impl<'a> Pattern<'a> {
    /// パターンの中で宣言した変数
    pub fn variables(&self) -> Vec<&Rc<RefCell<Object>>> {
        match &self.kind {
            PatternKind::Variable(obj) => vec![obj],
            PatternKind::At(variable, _) => variable.variables(),
            PatternKind::Constructor {
                fields: Some(fields),
                ..
            } => fields
                .patterns
                .iter()
                .chain(fields.rest_variable.as_deref())
                .flat_map(Pattern::variables)
                .collect(),
            PatternKind::Or(patterns) => patterns.iter().flat_map(Pattern::variables).collect(),
            _ => vec![],
        }
    }

    /// `Some(x) | Other(x)`のように、`|`で区切ったパターンの中に変数があるか
    pub fn has_variable_in_alternatives(&self) -> bool {
        match &self.kind {
            PatternKind::Or(_) => !self.variables().is_empty(),
            PatternKind::Constructor {
                fields: Some(fields),
                ..
            } => fields
                .patterns
                .iter()
                .any(Pattern::has_variable_in_alternatives),
            _ => false,
        }
    }

    /// 変数のある`|`を含まないパターンに分ける。`limit`より多くなる場合は`None`
    pub fn expand(&self, limit: usize) -> Option<Vec<Pattern<'a>>> {
        if !self.has_variable_in_alternatives() {
            return Some(vec![self.clone()]);
        }
        let mut expanded = vec![];
        match &self.kind {
            PatternKind::Or(patterns) => {
                for pattern in patterns {
                    expanded.extend(pattern.expand(limit)?);
                }
            }
            PatternKind::Constructor {
                path,
                fields: Some(fields),
                found,
            } => {
                let mut rows = vec![vec![]];
                for pattern in &fields.patterns {
                    let patterns = pattern.expand(limit)?;
                    if rows.len() * patterns.len() > limit {
                        return None;
                    }
                    rows = rows
                        .iter()
                        .flat_map(|row| {
                            patterns
                                .iter()
                                .map(|p| [&row[..], std::slice::from_ref(p)].concat())
                        })
                        .collect();
                }
                expanded.extend(rows.into_iter().map(|patterns| Pattern {
                    kind: PatternKind::Constructor {
                        path: path.clone(),
                        fields: Some(PatternFields {
                            patterns,
                            ..fields.clone()
                        }),
                        found: Rc::clone(found),
                    },
                    token: self.token,
                }));
            }
            _ => unreachable!(),
        }
        (expanded.len() <= limit).then_some(expanded)
    }

    /// `|`で区切った、それぞれのパターン
    pub fn alternatives(&self) -> &[Pattern<'a>] {
        match &self.kind {
            PatternKind::Or(patterns) => patterns,
            _ => std::slice::from_ref(self),
        }
    }
}

impl<'a> PatternFields<'a> {
    pub fn new(delimiter: Delimiter) -> Self {
        PatternFields {
            delimiter,
            patterns: vec![],
            names: vec![],
            rest: None,
            rest_variable: None,
            indexes: Default::default(),
            items: Default::default(),
        }
    }

    /// `[ ]`の場合に、調べる要素
    pub fn list_shape(&self) -> ListShape {
        let front = self.rest.unwrap_or(self.patterns.len());
        ListShape {
            front,
            back: self.patterns.len() - front,
            has_rest: self.rest.is_some(),
        }
    }

    /// 宣言した順番に並んでいる`fields`のうち、`..`で省略していないものと、そのパターンの組
    pub fn zip<'p, T: Clone>(&'p self, fields: &[T]) -> Vec<(T, &'p Pattern<'a>)> {
        self.indexes
            .borrow()
            .iter()
            .zip(&self.patterns)
            .filter_map(|(index, pattern)| Some((fields.get(*index)?.clone(), pattern)))
            .collect()
    }
}
