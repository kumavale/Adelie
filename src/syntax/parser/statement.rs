//! ブロックと文
//!
//! ```text
//! BlockExpression :
//!     `{` Statements ? `}`
//! Statements :
//!     Statement +
//!   | Statement + ExpressionWithoutBlock
//!   | ExpressionWithoutBlock
//! Statement :
//!     `;`
//!   | LocalItem
//!   | LetStatement
//!   | ExpressionStatement
//! LocalItem :
//!     OuterAttr * ( Function | ConstantItem | Struct | Enum | Trait | TypeAlias | Implementation )
//!   | UseDeclaration
//! LetStatement :
//!     `let` `mut` ? IDENTIFIER ( `:` Type ) ? ( `=` Expression ) ? `;`
//!   | `let` PatternWithoutOr ( `:` Type ) ? `=` Expression ( `else` BlockExpression ) ? `;`
//! ExpressionStatement :
//!     ExpressionWithoutBlock `;`
//!   | ExpressionWithBlock `;` ?
//! ReturnExpression :
//!     `return` Expression ?
//! ```

use crate::analysis::unused::NamedVariable;
use crate::error::{Code, Location, expected_token, report_error};
use crate::program::namespace::{Visibility, block_name, is_block};
use crate::program::object::{Object, ObjectKind};
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use crate::syntax::ast::Node;
use crate::syntax::builder::{
    new_block_node, new_break_node, new_continue_node, new_empty_node, new_let_node,
    new_let_pattern_node, new_return_node, new_semi_node,
};
use crate::syntax::keyword::Keyword;
use crate::syntax::parser::condition::new_exit_node;
use crate::syntax::parser::{Loop, Parser};
use crate::syntax::pattern::MatchKind;
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::cell::RefCell;
use std::rc::Rc;

/// ブロックにある項目の名前
#[derive(Default)]
struct LocalNames {
    /// 関数、定数、`struct Meters(f64);`のように、値として使える名前。外側の変数を隠す
    values: Vec<String>,
    has_use: bool,
}

impl<'a> Parser<'a> {
    /// `{`より後ろ
    pub(super) fn parse_block_expr(&mut self) -> Node<'a> {
        self.nested(Self::parse_block)
    }

    fn parse_block(&mut self) -> Node<'a> {
        let begin = self.idx - 1;
        let items = self.find_items();
        let has_items = items.is_some();
        if has_items {
            let name = block_name(&self.functions[0].func.name, crate::seq!());
            self.current_mod.push(name);
        }
        self.current_fn_mut()
            .symbol_table
            .borrow_mut()
            .enter_scope();
        if let Some(LocalNames { values, has_use }) = items {
            self.enter_item_block(values, has_use);
        }
        let stmts = self.with_struct_expr(true, |this| {
            let mut stmts = vec![];
            while !this.check(TokenKind::CloseDelim(Delimiter::Brace)) && !this.is_eof() {
                stmts.push(this.parse_stmt());
            }
            stmts
        });
        self.expect(TokenKind::CloseDelim(Delimiter::Brace));
        self.current_fn_mut()
            .symbol_table
            .borrow_mut()
            .leave_scope();
        if has_items {
            self.item_blocks.pop();
            self.current_mod.pop();
        }
        new_block_node(stmts, &self.tokens[begin..self.idx])
    }

    /// 解析を始めるブロックにある項目。項目と、取り込んだ名前は、それを書いた場所より前でも使える。項目がない場合は`None`
    fn find_items(&self) -> Option<LocalNames> {
        let mut names = LocalNames::default();
        let mut has_items = false;
        let mut depth = 0;
        for (i, token) in self.tokens.iter().enumerate().skip(self.idx) {
            match token.kind {
                TokenKind::CloseDelim(Delimiter::Brace) if depth == 0 => break,
                TokenKind::OpenDelim(Delimiter::Brace) => depth += 1,
                TokenKind::CloseDelim(Delimiter::Brace) => depth -= 1,
                _ if depth > 0 => (),
                TokenKind::Keyword(Keyword::Use) => {
                    has_items = true;
                    names.has_use = true;
                }
                _ if self.is_local_item(i) => {
                    has_items = true;
                    if self.declares_value(i) {
                        names.values.push(self.tokens[i + 1].kind.to_string());
                    }
                }
                _ => (),
            }
        }
        has_items.then_some(names)
    }

    /// `idx`番目のトークンが、`use`以外の、関数の中に書ける項目の始まりか
    fn is_local_item(&self, idx: usize) -> bool {
        match self.tokens[idx].kind {
            TokenKind::Pound
            | TokenKind::Keyword(
                Keyword::Pub
                | Keyword::Struct
                | Keyword::Class
                | Keyword::Enum
                | Keyword::Trait
                | Keyword::Impl,
            ) => true,
            TokenKind::Keyword(Keyword::Fn) => self.is_item_fn(idx),
            TokenKind::Identifier(_) => self.is_const(idx) || self.is_type_alias(idx),
            _ => false,
        }
    }

    /// `idx`番目のトークンから始まる項目の名前を、式の中で、値か関数として使えるか
    fn declares_value(&self, idx: usize) -> bool {
        match self.tokens[idx].kind {
            TokenKind::Keyword(Keyword::Fn) => true,
            // `struct Meters(f64);`
            TokenKind::Keyword(Keyword::Struct) => {
                let is_end = |token: &&Token| {
                    let kind = &token.kind;
                    matches!(kind, TokenKind::OpenDelim(_) | TokenKind::Semi)
                };
                let end = self.tokens[idx..].iter().find(is_end);
                end.is_some_and(|token| token.kind == TokenKind::OpenDelim(Delimiter::Parenthesis))
            }
            _ => self.is_const(idx),
        }
    }

    /// `idx`にある`fn`が、`fn(i32)`のような型ではなく、関数の宣言か
    fn is_item_fn(&self, idx: usize) -> bool {
        !matches!(
            self.tokens[idx + 1].kind,
            TokenKind::OpenDelim(Delimiter::Parenthesis)
        )
    }

    /// 関数の中に書いた項目。外側の関数の変数、型引数、`Self`は使えない
    fn parse_local_item(&mut self) -> Node<'a> {
        let begin = self.idx;
        let current_impl = self.current_impl.take();
        let item = self.isolated(Self::parse_item_with_attrs);
        self.current_impl = current_impl;
        if let Some(item) = item {
            self.local_items.push((self.current_mod.clone(), item));
        } else if self.idx == begin {
            self.bump();
        }
        Node {
            token: &self.tokens[begin..self.idx],
            ..new_empty_node()
        }
    }

    /// 解析中の項目が、関数の中に書いたものか
    pub(super) fn is_local(&self) -> bool {
        self.current_mod.last().is_some_and(|name| is_block(name))
    }

    fn parse_stmt(&mut self) -> Node<'a> {
        let begin = self.idx;
        if self.eat(TokenKind::Semi) {
            new_empty_node()
        } else if self.eat_keyword(Keyword::Let) || self.eat_var() {
            self.parse_let_stmt()
        } else if self.eat_keyword(Keyword::Return) {
            let has_value = !self.check(TokenKind::Semi)
                && !self.check(TokenKind::CloseDelim(Delimiter::Brace));
            let mut node = self.parse_return_expr(has_value);
            self.expect_end_of_jump();
            node.token = &self.tokens[begin..self.idx];
            node
        } else if self.eat_keyword(Keyword::Break) || self.eat_keyword(Keyword::Continue) {
            let node = self.parse_jump_expr();
            self.expect_end_of_jump();
            node
        } else if self.eat_keyword(Keyword::Use) {
            self.parse_item_use(&Visibility::within(&self.current_mod));
            new_empty_node()
        } else if self.is_local_item(self.idx) {
            self.parse_local_item()
        } else if self.is_unsupported_item() {
            self.skip_unsupported_item();
            new_empty_node()
        } else if self.eat_other_stmt() {
            new_empty_node()
        } else {
            // ブロックで終わる式は、`.`か`?`が続かなければ、そこで文が終わる。後ろの`-1`などは、次の文になる
            let err_count = self.errors.borrow().err_count();
            let is_decrement = self.is_prefix_decrement();
            let block = self.parse_leading_block();
            let is_block = block.is_some();
            let node = block.unwrap_or_else(|| self.parse_expr());
            if self.eat(TokenKind::Semi) {
                if is_decrement {
                    self.report_prefix_decrement(begin);
                }
                return new_semi_node(node, &self.tokens[begin..self.idx]);
            }
            if !is_block
                && !self.check(TokenKind::CloseDelim(Delimiter::Brace))
                && self.errors.borrow().err_count() == err_count
                && !self
                    .eat_other_tuple("to assign to multiple variables, write `(a, b) = (b, a);`")
            {
                expected_token(self.here(), TokenKind::Semi);
            }
            node
        }
    }

    /// C#の`var x = 1;`の`var`。`let`として扱う
    fn eat_var(&mut self) -> bool {
        let is_var = matches!(self.token_kind(), TokenKind::Identifier(name) if name == "var")
            && matches!(
                self.tokens[self.idx + 1].kind,
                TokenKind::Identifier(_) | TokenKind::Underscore
            );
        if is_var {
            report_error(
                self.here(),
                Code::OtherLanguageSyntax,
                "`var` is not used to declare a variable",
            );
            self.here()
                .help("write `let`, or `let mut` if the value changes");
            self.bump();
        }
        is_var
    }

    /// `return`などの文の終わり。ブロックの最後では、`;`を省略できる
    fn expect_end_of_jump(&mut self) {
        if !self.check(TokenKind::CloseDelim(Delimiter::Brace)) {
            self.expect(TokenKind::Semi);
        }
    }

    /// 次に、関数の中には書けない項目があるか
    pub(super) fn is_unsupported_item(&self) -> bool {
        matches!(
            self.token_kind(),
            TokenKind::Keyword(Keyword::Mod | Keyword::Extern)
        )
    }

    /// 関数の中には書けない項目を報告して、読み飛ばす
    pub(super) fn skip_unsupported_item(&mut self) {
        let message = format!("`{}` cannot be used in a function", self.token_kind());
        report_error(self.here(), Code::MisplacedItem, &message);
        self.here().help("move it out of the function");
        while !self.is_eof()
            && !self.check(TokenKind::Semi)
            && !self.check(TokenKind::OpenDelim(Delimiter::Brace))
            && !self.check(TokenKind::CloseDelim(Delimiter::Brace))
        {
            self.bump();
        }
        if self.eat(TokenKind::OpenDelim(Delimiter::Brace)) {
            self.close_delimiter(Delimiter::Brace);
        } else {
            self.eat(TokenKind::Semi);
        }
    }

    fn parse_let_stmt(&mut self) -> Node<'a> {
        if self.is_destructuring() {
            return self.parse_let_pattern();
        }
        if self.report_type_before_name("a variable") {
            self.bump();
        }
        let begin = self.idx;
        let is_mutable = self.eat_keyword(Keyword::Mut);
        let ident = self.expect_variable_name(is_mutable);
        let name = &self.tokens[self.idx - 1..self.idx];
        self.check_variable_name(&ident, name);
        let order = self.variables.len();
        let ty = self.parse_let_type();
        let token = &self.tokens[begin..self.idx];
        // 初期値の中では、まだこの変数を使えない
        let init = (self.eat(TokenKind::Assign)).then(|| self.parse_value());
        if init.is_some() && self.check(TokenKind::Keyword(Keyword::Else)) {
            report_error(
                self.here(),
                Code::UnreachablePattern,
                "a variable matches all of the values, so the `else` block is never used",
            );
            self.here()
                .help("write a pattern: `let Some(x) = .. else { return };`");
            self.bump();
            self.parse_braces();
        }
        let obj = self.declare_local(ident, ty, is_mutable);
        self.name_variable(order, &obj, name, false);
        if !self.eat_other_tuple("to declare multiple variables, write `let (x, y) = (1, 2);`") {
            self.expect(TokenKind::Semi);
        }
        new_let_node(obj, init, token)
    }

    /// `let (a, b) = t;`の、`let`より後ろ
    fn parse_let_pattern(&mut self) -> Node<'a> {
        let begin = self.idx;
        let Some((pattern, variables)) = self.parse_destructuring() else {
            self.skip_until(begin, |kind| *kind == TokenKind::Semi);
            self.eat(TokenKind::Semi);
            return new_empty_node();
        };
        let ty = self.parse_let_type();
        let token = &self.tokens[begin..self.idx];
        if !self.eat(TokenKind::Assign) {
            if self.check(TokenKind::Semi) {
                let at = Location::new(&self.errors, token);
                report_error(
                    at,
                    Code::UnexpectedToken,
                    "a pattern in `let` must have a value",
                );
                at.help("write the value after `=`, or declare each variable with its own `let`");
            } else {
                expected_token(self.here(), TokenKind::Assign);
            }
            self.skip_until(self.idx, |kind| *kind == TokenKind::Semi);
            self.eat(TokenKind::Semi);
            self.declare_variables(variables);
            return new_empty_node();
        }
        let init = self.parse_expr();
        // `else`の中では、パターンの変数を使えない
        let els = self.eat_keyword(Keyword::Else).then(|| self.parse_braces());
        self.declare_variables(variables);
        self.expect(TokenKind::Semi);
        let kind = if els.is_some() {
            MatchKind::LetElse
        } else {
            MatchKind::Let
        };
        new_let_pattern_node(kind, pattern, ty, init, els, token)
    }

    /// `let`の、変数の名前かパターンの後ろに書いた型
    fn parse_let_type(&mut self) -> RRType {
        self.eat(TokenKind::Colon)
            .then(|| self.inferred_type())
            .flatten()
            .unwrap_or_else(|| RRType::new(Type::Unknown))
    }

    /// 使っていない場合にエラーにする変数を、`order`番目に加える
    pub(super) fn name_variable(
        &mut self,
        order: usize,
        obj: &Rc<RefCell<Object>>,
        token: &'a [Token],
        is_field_shorthand: bool,
    ) {
        if obj.borrow().is_ignored()
            || obj.borrow().name.starts_with('_')
            || self.is_derived
            || is_std(&self.current_mod)
        {
            return;
        }
        let variable = NamedVariable {
            obj: Rc::clone(obj),
            token,
            is_field_shorthand,
        };
        self.variables.insert(order, variable);
    }

    pub(super) fn declare_local(
        &mut self,
        name: String,
        ty: RRType,
        is_mutable: bool,
    ) -> Rc<RefCell<Object>> {
        let mut symbol_table = self.current_fn_mut().symbol_table.borrow_mut();
        let offset = symbol_table.offset(ObjectKind::Local);
        let obj = Rc::new(RefCell::new(Object::new(
            name,
            offset,
            ObjectKind::Local,
            ty,
            is_mutable,
        )));
        symbol_table.push(Rc::clone(&obj));
        obj
    }

    /// `return`の後ろ
    pub(super) fn parse_return_expr(&mut self, has_value: bool) -> Node<'a> {
        let begin = self.idx - 1;
        let expr = has_value.then(|| self.parse_expr());
        new_return_node(
            expr,
            self.current_fn().rettype.clone(),
            &self.tokens[begin..self.idx],
        )
    }

    /// `break`か`continue`の後ろ。後ろの`;`は含まない
    pub(super) fn parse_jump_expr(&mut self) -> Node<'a> {
        let begin = self.idx - 1;
        let keyword = &self.tokens[begin].kind;
        let is_break = *keyword == TokenKind::Keyword(Keyword::Break);
        // `break 'a: loop { .. }`の`'a`は、後ろの繰り返しのラベルになる
        let is_target = self.tokens[self.idx + 1..]
            .first()
            .is_some_and(|token| token.kind != TokenKind::Colon);
        let label = if let TokenKind::Label(name) = self.token_kind()
            && is_target
        {
            self.bump();
            Some(name.as_str())
        } else {
            None
        };
        let token = &self.tokens[begin..self.idx];
        if label.is_none() && self.report_name_of_label(keyword) {
            return new_empty_node();
        }
        let has_value = !matches!(
            self.token_kind(),
            TokenKind::Semi | TokenKind::Comma | TokenKind::CloseDelim(_) | TokenKind::Eof
        );
        let value_begin = self.idx;
        let value = has_value.then(|| self.parse_expr());
        let value_token = &self.tokens[value_begin..self.idx];
        let is_target = |target: &Loop| label.is_none() || target.label == label;
        let Some(position) = self.loops.iter().rposition(is_target) else {
            let at = Location::new(&self.errors, token);
            match label {
                Some(label) => {
                    report_error(
                        at,
                        Code::InvalidJump,
                        &format!("cannot find the label `'{label}` in this scope"),
                    );
                    let labels = self
                        .loops
                        .iter()
                        .rev()
                        .filter_map(|target| Some(format!("`'{}`", target.label?)))
                        .collect::<Vec<_>>();
                    if !labels.is_empty() {
                        at.help(&format!(
                            "the labels of the enclosing loops: {}",
                            labels.join(", ")
                        ));
                    }
                }
                None => report_error(
                    at,
                    Code::InvalidJump,
                    &format!("cannot `{keyword}` outside of a loop"),
                ),
            }
            if self.functions.len() > 1 {
                Location::new(&self.errors, token).help(&format!(
                    "a closure cannot `{keyword}` a loop outside of it"
                ));
            }
            return new_empty_node();
        };
        let target = &self.loops[position];
        let loop_seq = target.loop_seq;
        if target.is_condition {
            report_error(
                Location::new(&self.errors, token),
                Code::InvalidJump,
                &format!("cannot `{keyword}` in the condition of a loop"),
            );
            return new_empty_node();
        }
        if has_value && !(is_break && target.is_endless) {
            let at = Location::new(&self.errors, value_token);
            if is_break {
                report_error(
                    at,
                    Code::InvalidJump,
                    "only `loop` can return a value with `break`",
                );
                at.help(
                    "`while` and `for` may also end without `break`: assign the value to a variable, or use `loop`",
                );
            } else {
                report_error(at, Code::InvalidJump, "`continue` cannot have a value");
            }
            return new_empty_node();
        }
        if !is_break {
            return new_continue_node(loop_seq, token);
        }
        self.loops[position].has_break = true;
        let Some(value) = value else {
            self.loops[position].plain_break.get_or_insert(token);
            return new_break_node(loop_seq, token);
        };
        let result = match &self.loops[position].result {
            Some(result) => Rc::clone(result),
            None => {
                let result = self.declare_operand();
                self.loops[position].result = Some(Rc::clone(&result));
                result
            }
        };
        new_exit_node(&result, value, loop_seq, &self.tokens[begin..self.idx])
    }

    /// `break`か`continue`の後ろに、ラベルの名前を`'`なしで書いた場合は、エラーを報告する
    fn report_name_of_label(&mut self, keyword: &TokenKind) -> bool {
        let TokenKind::Identifier(name) = self.token_kind() else {
            return false;
        };
        let is_label = self.loops.iter().any(|target| target.label == Some(name))
            && self.find_nearest_variable(name).is_none();
        if is_label {
            report_error(
                self.here(),
                Code::InvalidJump,
                &format!("expected a label, found `{name}`"),
            );
            self.here()
                .help(&format!("write the label with `'`: `{keyword} '{name}`"));
            self.bump();
        }
        is_label
    }
}
