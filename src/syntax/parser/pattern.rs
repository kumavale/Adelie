//! パターン

use crate::error::{Code, Location, expected_token, report_error};
use crate::program::names::Context;
use crate::program::object::Object;
use crate::program::resolve::suggest::NameUse;
use crate::program::types::{RRType, Type};
use crate::syntax::ast::{FieldName, Node, NodeKind, Path};
use crate::syntax::builder::{new_bool_node, new_float_node, new_num_node, new_path_node};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::{MAX_LIST_PATTERN, Parser};
use crate::syntax::pattern::{Pattern, PatternFields, PatternKind};
use crate::syntax::token::{Delimiter, LiteralKind, Token, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// パターンの中で宣言した変数
pub(super) type Variable = Rc<RefCell<Object>>;

impl<'a> Parser<'a> {
    /// `|`で区切ったパターンと、その中で宣言した変数。`known`は、同じ分岐の、`|`より前のパターンで宣言した変数。
    /// 構文エラーの場合は`None`を返す
    pub(super) fn parse_pattern(
        &mut self,
        known: &[Variable],
    ) -> Option<(Pattern<'a>, Vec<Variable>)> {
        self.nested(|this| this.parse_or_pattern(known))
    }

    fn parse_or_pattern(&mut self, known: &[Variable]) -> Option<(Pattern<'a>, Vec<Variable>)> {
        let begin = self.idx;
        self.eat(TokenKind::Or);
        let (first, variables) = self.parse_pattern_without_or(known)?;
        let mut patterns = vec![first];
        let known = [known, &variables].concat();
        while self.eat(TokenKind::Or) {
            let (pattern, others) = self.parse_pattern_without_or(&known)?;
            let is_in = |variables: &[Variable], name: &str| {
                variables.iter().any(|other| other.borrow().name == name)
            };
            let is_missing = |variable: &&Variable| {
                let name = &variable.borrow().name;
                !is_in(&variables, name) || !is_in(&others, name)
            };
            if let Some(variable) = variables.iter().chain(&others).find(is_missing) {
                let at = Location::new(&self.errors, pattern.token);
                report_error(
                    at,
                    Code::InconsistentPatterns,
                    &format!(
                        "the variable `{}` is not declared in all the patterns separated by `|`",
                        variable.borrow().name
                    ),
                );
                if matches!(patterns.last(), Some(last) if matches!(last.kind, PatternKind::At(..)))
                {
                    at.help("write `( )` around the patterns after `@`: `n @ (1 | 2)`");
                }
            }
            patterns.push(pattern);
        }
        if self.check(TokenKind::OrOr) {
            report_error(
                self.here(),
                Code::OtherLanguageSyntax,
                "unexpected `||` in a pattern",
            );
            self.here().help("use a single `|` to separate patterns");
            return None;
        }
        let pattern = if patterns.len() == 1 {
            patterns.remove(0)
        } else {
            Pattern {
                kind: PatternKind::Or(patterns),
                token: &self.tokens[begin..self.idx],
            }
        };
        Some((pattern, variables))
    }

    /// 変数の名前だけではないパターンが、次にあるか
    pub(super) fn is_destructuring(&self) -> bool {
        match self.token_kind() {
            TokenKind::Identifier(_)
            | TokenKind::Keyword(
                Keyword::Crate | Keyword::SelfLower | Keyword::SelfUpper | Keyword::Super,
            ) => matches!(
                self.tokens[self.idx + 1].kind,
                TokenKind::PathSep
                    | TokenKind::OpenDelim(_)
                    | TokenKind::At
                    | TokenKind::DotDot
                    | TokenKind::DotDotLt
                    | TokenKind::DotDotLe
            ),
            TokenKind::Keyword(Keyword::Mut) => match self.tokens[self.idx + 1].kind {
                TokenKind::OpenDelim(_) => true,
                TokenKind::Identifier(_) => self.tokens[self.idx + 2].kind == TokenKind::At,
                _ => false,
            },
            TokenKind::OpenDelim(_)
            | TokenKind::Literal(_)
            | TokenKind::Type(_)
            | TokenKind::Minus
            | TokenKind::DotDotLt
            | TokenKind::DotDotLe
            | TokenKind::Keyword(Keyword::True | Keyword::False) => true,
            _ => false,
        }
    }

    /// `let`か仮引数の変数の名前`name`が、`None`のような`enum`の値の名前ではないかを、後で調べる
    pub(super) fn check_variable_name(&mut self, name: &str, token: &'a [Token]) {
        if name.starts_with(char::is_uppercase) {
            let path = self.path(vec![name.to_string()]);
            self.uppercase_variables.push((path, token));
        }
    }

    /// `let`か仮引数のパターンと、その中で宣言した変数。変数は、`declare_variables`で使えるようにする
    pub(super) fn parse_destructuring(&mut self) -> Option<(Pattern<'a>, Vec<Variable>)> {
        let symbol_table = Rc::clone(&self.current_fn().symbol_table);
        symbol_table.borrow_mut().enter_scope();
        let outer = std::mem::replace(&mut self.is_declaring, true);
        let pattern = self.nested(|this| this.parse_pattern_without_or(&[]));
        self.is_declaring = outer;
        symbol_table.borrow_mut().leave_scope();
        pattern
    }

    /// `parse_destructuring`で宣言した変数を、今のスコープで使えるようにする
    pub(super) fn declare_variables(&mut self, variables: Vec<Variable>) {
        let mut symbol_table = self.current_fn_mut().symbol_table.borrow_mut();
        if let Some(scope) = symbol_table.scopes.last_mut() {
            scope.extend(variables);
        }
    }

    fn parse_pattern_without_or(
        &mut self,
        known: &[Variable],
    ) -> Option<(Pattern<'a>, Vec<Variable>)> {
        let begin = self.idx;
        let mut variables = vec![];
        let kind = match self.token_kind() {
            _ if self.eat_unit() => PatternKind::Unit,
            TokenKind::OpenDelim(Delimiter::Parenthesis) => {
                self.bump();
                let mut fields =
                    self.parse_pattern_fields(Delimiter::Parenthesis, known, &mut variables)?;
                // `(a)`は、`a`と同じ意味になる。`(a,)`は、値が1つのタプルになる
                let has_comma = self.tokens[self.idx - 2].kind == TokenKind::Comma;
                if fields.patterns.len() == 1 && fields.rest.is_none() && !has_comma {
                    return Some((fields.patterns.remove(0), variables));
                }
                self.check_tuple_len(begin, fields.patterns.len());
                PatternKind::Constructor {
                    path: None,
                    fields: Some(fields),
                    found: Default::default(),
                }
            }
            TokenKind::OpenDelim(Delimiter::Bracket) => {
                self.bump();
                let fields =
                    self.parse_pattern_fields(Delimiter::Bracket, known, &mut variables)?;
                self.check_list_len(begin, fields.patterns.len());
                PatternKind::Constructor {
                    path: None,
                    fields: Some(fields),
                    found: Default::default(),
                }
            }
            TokenKind::Underscore => {
                self.bump();
                PatternKind::Wildcard
            }
            TokenKind::Keyword(Keyword::Mut) => {
                self.bump();
                if matches!(self.token_kind(), TokenKind::OpenDelim(_)) {
                    report_error(
                        self.prev(),
                        Code::InvalidPattern,
                        "`mut` must be written before each variable in the pattern",
                    );
                    self.prev()
                        .help("write it in the pattern, such as `(mut a, b)`");
                    return None;
                }
                let name = self.expect_variable_name(true);
                if name.is_empty() {
                    return None;
                }
                self.declare_pattern_variable(name, true, false, known, &mut variables)
            }
            // 大文字で始まる名前は、`enum`の値、構造体、定数になる
            TokenKind::Identifier(name) if !self.is_pattern_path(self.idx) => {
                self.bump();
                // 新しい変数の名前を書いている場合は、補完する必要がない
                if self.is_cursor(begin) && (!self.is_declaring || self.is_range_operator()) {
                    let path = self.path(vec![name.to_string()]);
                    self.note_path(&path, &[begin], NameUse::Pattern);
                    self.note_context(begin, |_| Context::Alternative(known.to_vec()));
                }
                self.declare_pattern_variable(name.to_string(), false, false, known, &mut variables)
            }
            _ if self.is_pattern_path(self.idx) => {
                let path = self.parse_pattern_path()?;
                if self.is_range_operator() {
                    let node = new_path_node(path, &self.tokens[begin..self.idx]);
                    let kind = self.parse_range_pattern(Some(node))?;
                    let token = &self.tokens[begin..self.idx];
                    return Some((Pattern { kind, token }, variables));
                }
                let delimiter = [Delimiter::Parenthesis, Delimiter::Brace]
                    .into_iter()
                    .find(|delimiter| self.eat(TokenKind::OpenDelim(*delimiter)));
                let fields = match delimiter {
                    Some(delimiter) => {
                        Some(self.parse_pattern_fields(delimiter, known, &mut variables)?)
                    }
                    None => None,
                };
                PatternKind::Constructor {
                    path: Some(path),
                    fields,
                    found: Default::default(),
                }
            }
            TokenKind::Literal(_)
            | TokenKind::Minus
            | TokenKind::DotDot
            | TokenKind::DotDotLt
            | TokenKind::DotDotLe
            | TokenKind::DotDotEq
            | TokenKind::Keyword(Keyword::True | Keyword::False) => self.parse_literal_pattern()?,
            TokenKind::And | TokenKind::AndAnd => {
                report_error(
                    self.here(),
                    Code::InvalidPattern,
                    "a reference cannot be written in a pattern",
                );
                self.here().help("write only the pattern of the value: the variables in it refer to the parts of the value");
                return None;
            }
            kind => {
                report_error(
                    self.here(),
                    Code::UnexpectedToken,
                    &format!("expected a pattern, found `{kind}`"),
                );
                return None;
            }
        };
        let mut pattern = Pattern {
            kind,
            token: &self.tokens[begin..self.idx],
        };
        if matches!(pattern.kind, PatternKind::Variable(_)) && self.eat(TokenKind::At) {
            if self.is_rest(self.idx) {
                report_error(
                    self.here(),
                    Code::InvalidPattern,
                    "the rest of the values cannot be stored in a variable",
                );
                self.here().help(
                    "only the rest of the elements in `[ ]` can be stored: `[first, rest @ ..]`",
                );
                return None;
            }
            let (content, others) = self.nested(|this| this.parse_pattern_without_or(&[]))?;
            if let Some(variable) = others.first() {
                let name = &variable.borrow().name;
                let at = Location::new(&self.errors, content.token);
                report_error(
                    at,
                    Code::InvalidPattern,
                    &format!("the variable `{name}` cannot be declared in the pattern after `@`"),
                );
                at.help("match on the whole value again to get its parts");
                return None;
            }
            pattern = Pattern {
                kind: PatternKind::At(Box::new(pattern), Box::new(content)),
                token: &self.tokens[begin..self.idx],
            };
        }
        Some((pattern, variables))
    }

    /// `begin`から始まる配列か`Vec`のパターンの、要素の数を調べる
    pub(super) fn check_list_len(&self, begin: usize, len: usize) {
        if len > MAX_LIST_PATTERN {
            let message = format!(
                "a pattern can have at most {MAX_LIST_PATTERN} elements, but this has {len}"
            );
            report_error(self.at(begin..self.idx), Code::LimitExceeded, &message);
        }
    }

    /// `..`を2回書いたことを報告する
    pub(super) fn report_second_rest(&self, delimiter: Delimiter) {
        let place = match delimiter {
            Delimiter::Bracket => "`[ ]`",
            _ => "the fields",
        };
        let message = format!("`..` can be used only once in {place}");
        report_error(self.prev(), Code::InvalidPattern, &message);
    }

    /// `idx`から、`enum`の値、構造体、定数のパスが始まるか
    fn is_pattern_path(&self, idx: usize) -> bool {
        match &self.tokens[idx].kind {
            TokenKind::Identifier(name) => match self.tokens[idx + 1].kind {
                TokenKind::PathSep | TokenKind::OpenDelim(_) => true,
                TokenKind::At => false,
                _ => name.starts_with(|c: char| c.is_ascii_uppercase()),
            },
            TokenKind::Keyword(Keyword::SelfUpper) => matches!(
                self.tokens[idx + 1].kind,
                TokenKind::PathSep | TokenKind::OpenDelim(_)
            ),
            // `self`だけでは、何の値も表さない
            TokenKind::Type(_)
            | TokenKind::Keyword(Keyword::Crate | Keyword::SelfLower | Keyword::Super) => {
                self.tokens[idx + 1].kind == TokenKind::PathSep
            }
            _ => false,
        }
    }

    /// パターンに書いた、`enum`の値、構造体、定数のパス
    fn parse_pattern_path(&mut self) -> Option<Path> {
        let first = self.token_kind();
        self.bump();
        let path = match first {
            TokenKind::Keyword(Keyword::SelfUpper) => {
                self.note_self_type(self.idx - 1);
                self.self_type()?.path.clone()
            }
            // `i32::MAX`
            TokenKind::Type(ty) => Path {
                base: Some(RRType::new((*ty).into())),
                ..self.path(vec![ty.to_string()])
            },
            _ => self.path(vec![first.to_string()]),
        };
        let path = self.parse_path_rest(path, NameUse::Pattern);
        if self.tokens[self.idx - 1].kind == TokenKind::Keyword(Keyword::Super) {
            expected_token(self.here(), TokenKind::PathSep);
            return None;
        }
        Some(path)
    }

    /// `known`に同じ名前の変数がある場合は、同じ変数にする
    fn declare_pattern_variable(
        &mut self,
        name: String,
        is_mutable: bool,
        is_field_shorthand: bool,
        known: &[Variable],
        variables: &mut Vec<Variable>,
    ) -> PatternKind<'a> {
        let obj = match known.iter().find(|variable| variable.borrow().name == name) {
            Some(obj) => {
                self.note_object(obj, self.idx - 1);
                Rc::clone(obj)
            }
            None => {
                let ty = RRType::new(Type::Unknown);
                let obj = self.declare_local(name.clone(), ty, is_mutable);
                self.note_declaration(&obj, self.idx - 1);
                let token = &self.tokens[self.idx - 1..self.idx];
                let order = self.variables.len();
                self.name_variable(order, &obj, token, is_field_shorthand);
                obj
            }
        };
        if obj.borrow().is_mutable() != is_mutable {
            report_error(
                self.prev(),
                Code::InconsistentPatterns,
                &format!(
                    "`mut` must be written for `{name}` in all the patterns separated by `|`, or in none of them"
                ),
            );
        }
        variables.push(Rc::clone(&obj));
        PatternKind::Variable(obj)
    }

    /// 開き括弧より後ろの、フィールドのパターン。宣言した変数を、`variables`に加える
    fn parse_pattern_fields(
        &mut self,
        delimiter: Delimiter,
        known: &[Variable],
        variables: &mut Vec<Variable>,
    ) -> Option<PatternFields<'a>> {
        let fields = self.parse_pattern_fields_inner(delimiter, known, variables);
        // 呼び出し元は、外側の`{ }`を読み飛ばす
        if fields.is_none() && delimiter == Delimiter::Brace {
            self.close_delimiter(delimiter);
        }
        fields
    }

    fn parse_pattern_fields_inner(
        &mut self,
        delimiter: Delimiter,
        known: &[Variable],
        variables: &mut Vec<Variable>,
    ) -> Option<PatternFields<'a>> {
        let mut fields = PatternFields::new(delimiter);
        while !self.eat_close(delimiter) {
            let has_variable = delimiter == Delimiter::Bracket && self.is_rest_variable();
            if has_variable || self.is_rest(self.idx) {
                if has_variable {
                    let begin = self.idx;
                    let is_mutable = self.eat(TokenKind::Keyword(Keyword::Mut));
                    let name = self.expect_ident();
                    let mut declared = vec![];
                    let kind = self.declare_pattern_variable(
                        name,
                        is_mutable,
                        false,
                        known,
                        &mut declared,
                    );
                    let token = &self.tokens[begin..self.idx];
                    self.add_variables(declared, token, variables);
                    self.eat(TokenKind::At);
                    fields.rest_variable = Some(Box::new(Pattern { kind, token }));
                }
                self.bump();
                if fields.rest.replace(fields.patterns.len()).is_some() {
                    self.report_second_rest(delimiter);
                } else if delimiter == Delimiter::Brace
                    && !self.check(TokenKind::CloseDelim(delimiter))
                {
                    report_error(
                        self.prev(),
                        Code::InvalidPattern,
                        "`..` must be at the end of the fields",
                    );
                    return None;
                }
            } else if delimiter == Delimiter::Brace
                && let Some(name) = self.eat_cursor_field()
            {
                fields.patterns.push(Pattern {
                    kind: PatternKind::Wildcard,
                    token: name.token,
                });
                fields.names.push(name);
                continue;
            } else {
                let (pattern, declared) = if delimiter == Delimiter::Brace {
                    let (name, pattern, declared) = self.parse_named_pattern(known)?;
                    fields.names.push(name);
                    (pattern, declared)
                } else {
                    self.parse_pattern(known)?
                };
                self.add_variables(declared, pattern.token, variables);
                fields.patterns.push(pattern);
            }
            if !self.eat(TokenKind::Comma) && !self.check(TokenKind::CloseDelim(delimiter)) {
                expected_token(self.here(), TokenKind::CloseDelim(delimiter));
                return None;
            }
        }
        Some(fields)
    }

    /// `idx`にあるトークンが、残りの値を表す`..`か。`..5`は、`..<5`か`..<=5`の書き間違いになる
    fn is_rest(&self, idx: usize) -> bool {
        self.tokens[idx].kind == TokenKind::DotDot && !self.is_range_end(idx + 1)
    }

    /// 次にあるのが、`rest @ ..`か`mut rest @ ..`か
    fn is_rest_variable(&self) -> bool {
        let is_mutable = self.check(TokenKind::Keyword(Keyword::Mut));
        let idx = self.idx + usize::from(is_mutable);
        matches!(&self.tokens[idx].kind, TokenKind::Identifier(_))
            && !self.is_pattern_path(idx)
            && self.tokens[idx + 1].kind == TokenKind::At
            && self.is_rest(idx + 2)
    }

    /// `token`のパターンで宣言した変数`declared`を、`variables`に加える
    fn add_variables(
        &self,
        declared: Vec<Variable>,
        token: &[Token],
        variables: &mut Vec<Variable>,
    ) {
        for variable in declared {
            let name = variable.borrow().name.clone();
            if variables.iter().any(|other| other.borrow().name == name) {
                let message =
                    format!("the variable `{name}` is declared more than once in the same pattern");
                report_error(
                    Location::new(&self.errors, token),
                    Code::DuplicateName,
                    &message,
                );
            }
            variables.push(variable);
        }
    }

    /// `x: 0`や、`x: x`を省略した`x`
    fn parse_named_pattern(
        &mut self,
        known: &[Variable],
    ) -> Option<(FieldName<'a>, Pattern<'a>, Vec<Variable>)> {
        let begin = self.idx;
        let is_mutable = self.check(TokenKind::Keyword(Keyword::Mut)) && self.is_field_shorthand(1);
        if is_mutable {
            self.bump();
        }
        let is_shorthand = self.is_field_shorthand(0);
        let Some(field) = self.parse_field_name() else {
            report_error(
                self.here(),
                Code::UnexpectedToken,
                "expected the name of a field",
            );
            self.here().help(
                "write the name of the field before the pattern: `name: pattern`, or `..` for the rest of the fields",
            );
            return None;
        };
        if !is_shorthand {
            let (pattern, declared) = self.parse_pattern(known)?;
            return Some((field, pattern, declared));
        }
        self.bump();
        let mut variables = vec![];
        let name = field.name.clone();
        let pattern = Pattern {
            kind: self.declare_pattern_variable(name, is_mutable, true, known, &mut variables),
            token: &self.tokens[begin..self.idx],
        };
        Some((field, pattern, variables))
    }

    /// 値か、値の範囲を表すパターン
    fn parse_literal_pattern(&mut self) -> Option<PatternKind<'a>> {
        let begin = if self.is_range_operator() {
            None
        } else {
            Some(self.parse_pattern_literal()?)
        };
        if !self.is_range_operator() {
            return begin.map(|node| PatternKind::Literal(Box::new(node)));
        }
        self.parse_range_pattern(begin)
    }

    /// `idx`にあるトークンから、値の範囲の終わりを表すリテラルか定数が始まるか
    fn is_range_end(&self, idx: usize) -> bool {
        matches!(
            self.tokens[idx].kind,
            TokenKind::Literal(_)
                | TokenKind::Minus
                | TokenKind::Keyword(Keyword::True | Keyword::False)
        ) || self.is_pattern_path(idx)
            || self.is_cursor(idx)
    }

    /// 値の範囲の、`..<`か`..<=`か`..`から後ろ。`begin`は、その前に書いた値
    fn parse_range_pattern(&mut self, begin: Option<Node<'a>>) -> Option<PatternKind<'a>> {
        let operator = self.idx;
        let is_open = self.eat(TokenKind::DotDot);
        if !is_open {
            self.bump();
        }
        let has_end = self.is_range_end(self.idx);
        if !has_end && (!is_open || begin.is_none()) {
            report_error(
                self.prev(),
                Code::UnexpectedToken,
                "the end of the range is missing",
            );
            return None;
        }
        // `1..`には終わりがない
        let is_inclusive = has_end && self.is_inclusive_range(operator);
        let end_idx = self.idx;
        let end = match self.token_kind() {
            _ if !has_end => None,
            TokenKind::Literal(_)
            | TokenKind::Minus
            | TokenKind::Keyword(Keyword::True | Keyword::False) => {
                Some(self.parse_pattern_literal()?)
            }
            _ => {
                let path = self.parse_pattern_path()?;
                Some(new_path_node(path, &self.tokens[end_idx..self.idx]))
            }
        };
        for node in begin.iter().chain(&end) {
            let is_ordered = match &node.kind {
                NodeKind::Integer { ty, .. } => ty.get_type() != Type::Bool,
                // 定数の型は、型検査で調べる
                NodeKind::Float { .. } | NodeKind::Path { .. } => true,
                _ => false,
            };
            if !is_ordered {
                report_error(
                    Location::new(&self.errors, node.token),
                    Code::InvalidPattern,
                    "only numbers and characters can be used in a range",
                );
                return None;
            }
        }
        Some(PatternKind::Range {
            begin: begin.map(Box::new),
            end: end.map(Box::new),
            is_inclusive,
        })
    }

    /// パターンに書いたリテラル。負の数も書ける
    fn parse_pattern_literal(&mut self) -> Option<Node<'a>> {
        let begin = self.idx;
        let is_negative = self.eat(TokenKind::Minus);
        let kind = self.token_kind();
        if is_negative
            && !matches!(
                kind,
                TokenKind::Literal(LiteralKind::Integer(_) | LiteralKind::Float(_))
            )
        {
            report_error(
                self.prev(),
                Code::UnexpectedToken,
                "`-` must be followed by a number in a pattern",
            );
            return None;
        }
        self.bump();
        let node = match kind {
            TokenKind::Literal(lit) => self.parse_lit(lit),
            _ => new_bool_node(
                *kind == TokenKind::Keyword(Keyword::True),
                &self.tokens[begin..self.idx],
            ),
        };
        if !is_negative {
            return Some(node);
        }
        let token = &self.tokens[begin..self.idx];
        match node.kind {
            NodeKind::Integer { ty, num } if let Type::Numeric(ty) = ty.get_type() => {
                Some(new_num_node(ty, -num, token))
            }
            NodeKind::Float { ty, num } => {
                Some(new_float_node(ty.get_type(), &format!("-{num}"), token))
            }
            _ => None,
        }
    }
}
