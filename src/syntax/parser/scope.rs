//! 名前が、変数と、ブロックの中の関数や`use`のどちらを指すかを調べる
//!
//! 内側にあるものほど優先する。ブロックの中の関数と、`use`で取り込んだものは、そのブロックの外側の変数を隠す

use super::Parser;
use crate::error::{Code, Location, report_error};
use crate::program::Program;
use crate::program::object::Object;
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::collections::HashSet;
use std::rc::Rc;

/// 解析中の、関数か`use`が書いてあるブロック
#[derive(Debug)]
pub(super) struct ItemBlock {
    /// `Parser::functions`の中の番号と、その`SymbolTable::scopes`の中の番号
    position: (usize, usize),
    module: Vec<String>,
    functions: Vec<String>,
    has_use: bool,
}

/// `use`のあるブロックの中で使った、ブロックの外側の変数の名前
#[derive(Debug)]
pub(super) struct OuterName<'a> {
    name: String,
    module: Vec<String>,
    token: &'a [Token],
}

impl<'a> Parser<'a> {
    /// ブロックに入った時に呼び出す。`functions`は、ブロックにある関数と定数の名前
    pub(super) fn enter_item_block(&mut self, functions: Vec<String>, has_use: bool) {
        let scopes = self.current_fn().symbol_table.borrow().scopes.len();
        self.item_blocks.push(ItemBlock {
            position: (self.functions.len() - 1, scopes - 1),
            module: self.current_mod.clone(),
            functions,
            has_use,
        });
    }

    /// `name`という名前の、最も内側の変数か仮引数と、それを宣言した関数の番号
    pub(super) fn find_nearest_variable(
        &mut self,
        name: &str,
    ) -> Option<(usize, Rc<RefCell<Object>>)> {
        let (depth, scope, obj) =
            self.functions
                .iter()
                .enumerate()
                .rev()
                .find_map(|(depth, function)| {
                    let symbol_table = function.func.symbol_table.borrow();
                    let (scope, obj) = symbol_table.find_with_scope(name)?;
                    Some((depth, scope, Rc::clone(obj)))
                })?;
        let blocks = || {
            self.item_blocks
                .iter()
                .filter(|block| block.position > (depth, scope))
        };
        if blocks().any(|block| block.functions.iter().any(|func| func == name)) {
            return None;
        }
        // 取り込んだものが関数かどうかは、全てのモジュールを解析するまで分からないので、`check_outer_names`で調べる
        let token = &self.tokens[self.idx.saturating_sub(1)..self.idx];
        let used = blocks()
            .filter(|block| block.has_use)
            .map(|block| OuterName {
                name: name.to_string(),
                module: block.module.clone(),
                token,
            })
            .collect::<Vec<_>>();
        self.used_outer_names.extend(used);
        Some((depth, obj))
    }

    /// 関数の中に書いた項目を解析する。`parse`の中では、外側の関数の変数と型引数は使えない
    pub(super) fn isolated<T>(&mut self, parse: impl FnOnce(&mut Self) -> T) -> T {
        let outer_names = self.outer_names.clone();
        for scope in &self.functions {
            let symbol_table = scope.func.symbol_table.borrow();
            let variables = symbol_table.scopes.iter().flatten();
            self.outer_names
                .extend(variables.map(|obj| obj.borrow().name.clone()));
        }
        let assoc_types = std::mem::take(&mut self.assoc_types);
        let type_params = std::mem::take(&mut self.type_params);
        self.outer_names
            .extend(type_params.iter().map(|param| param.name.clone()));
        let type_param_count = self.type_param_places.len();
        let functions = std::mem::take(&mut self.functions);
        let loops = std::mem::take(&mut self.loops);
        let item_blocks = std::mem::take(&mut self.item_blocks);
        let result = parse(self);
        self.item_blocks = item_blocks;
        self.loops = loops;
        self.functions = functions;
        self.type_params = type_params;
        self.type_param_places.truncate(type_param_count);
        self.assoc_types = assoc_types;
        self.outer_names = outer_names;
        result
    }

    /// 外側の変数と同じ名前の関数などを、`use`で取り込んでいないかを調べる
    pub(super) fn check_outer_names(&mut self, program: &Program<'a>) {
        let mut names = std::mem::take(&mut self.used_outer_names);
        // 1つのブロックで何度使っても、1回だけ報告する
        let mut found = HashSet::new();
        names.retain(|other| found.insert((other.module.clone(), other.name.clone())));
        for OuterName {
            name,
            module,
            token,
        } in names
        {
            let Some(kind) = program.imported_value(&module, &name) else {
                continue;
            };
            let at = Location::new(&self.errors, token);
            report_error(
                at,
                Code::AmbiguousName,
                &format!(
                    "`{name}` is ambiguous: it is a variable outside of this block, and a {kind} imported in this block"
                ),
            );
            at.help(&format!(
                "rename the variable, or import the {kind} with another name: `use .. as name;`"
            ));
        }
    }
}
