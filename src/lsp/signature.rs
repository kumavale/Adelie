//! 書いている途中の、関数の引数の表示

use crate::error::Errors;
use crate::json::Json;
use crate::lsp::declaration::Description;
use crate::lsp::describe::Describer;
use crate::lsp::one_line;
use crate::lsp::query::{Capabilities, show_docs};
use crate::program::names::{Call, Symbol};
use crate::source;
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Delimiter, TokenKind};
use std::cell::RefCell;
use std::ops::Range;
use std::rc::Rc;

/// 関数の宣言
pub struct Signature {
    /// 1行にした宣言
    pub label: String,
    /// 引数として書く仮引数の、`label`での位置。`a.f(..)`の`self`は含まない
    pub params: Vec<Range<usize>>,
    description: Description,
}

/// カーソルの位置で呼び出している関数
pub struct Help {
    /// 同じ名前の関数が2つ以上ある場合は、全て含む
    pub signatures: Vec<Signature>,
    /// `signatures`の中で、書いている途中の引数を受け取るもの
    pub active: usize,
    /// 書いている途中の仮引数
    pub param: Option<usize>,
}

/// 内側の呼び出しから順番に、宣言が分かるものを探す
pub fn find(describer: &Describer) -> Option<Help> {
    let names = describer.program.names.as_ref()?.borrow();
    names.calls.iter().find_map(|call| {
        let mut symbols = names.symbols.iter();
        let symbols = symbols
            .by_ref()
            .filter(|(place, _)| Some(place) == call.name.as_ref())
            .map(|(_, symbol)| symbol)
            .collect::<Vec<&Symbol>>();
        let chosen = describer.resolve(&symbols).pop();
        let chosen = chosen.map(|found| found.description);
        let mut recorded = names.candidates.iter().rev();
        let candidates = recorded.find(|(place, _)| *place == call.begin);
        let mut found = vec![];
        for callee in candidates.into_iter().flat_map(|(_, callees)| callees) {
            let description = describer.of_callee(callee).map(|found| found.description);
            found.extend(description.filter(|description| !found.contains(description)));
        }
        if found.len() < 2 {
            found = chosen.iter().cloned().chain(found).take(1).collect();
        }
        let mut fitting = names.fitting.iter().rev();
        let fitting = fitting.find(|(place, _)| *place == call.begin);
        let fitting = fitting.and_then(|(_, callee)| describer.of_callee(callee));
        let fitting = fitting.map(|found| found.description);
        let expect = fitting.or(chosen);
        let active = found.iter().position(|one| Some(one) == expect.as_ref());
        let signatures = found
            .into_iter()
            .filter_map(|one| Signature::new(one, call));
        choose(signatures.collect(), active, call)
    })
}

/// `chosen`は、既に書いた引数の型から選んだ関数
fn choose(signatures: Vec<Signature>, chosen: Option<usize>, call: &Call) -> Option<Help> {
    let has_param = |signature: &Signature| signature.find(call).is_some();
    let chosen = chosen.filter(|i| signatures.get(*i).is_some_and(has_param));
    let active = chosen.or_else(|| signatures.iter().position(has_param));
    let active = active.unwrap_or(0);
    let signature = signatures.get(active)?;
    // 引数が多すぎる場合は、最後の仮引数を示す
    let last = || signature.params.len().checked_sub(1);
    Some(Help {
        param: signature.find(call).or_else(last),
        signatures,
        active,
    })
}

impl Signature {
    /// 関数の宣言ではない場合は`None`
    fn new(description: Description, call: &Call) -> Option<Self> {
        let label = one_line(&description.declaration);
        let mut params = find_params(&label)?;
        if call.is_method
            && params
                .first()
                .is_some_and(|param| is_self(&label[param.clone()]))
        {
            params.remove(0);
        }
        Some(Signature {
            label,
            params,
            description,
        })
    }

    /// `call`で書いている途中の引数を受け取る仮引数
    fn find(&self, call: &Call) -> Option<usize> {
        let text = |param: &Range<usize>| &self.label[param.clone()];
        let name_of = |param: &Range<usize>| {
            let (before, _) = text(param).split_once(':').unwrap_or_default();
            before.trim_start_matches("mut ")
        };
        if let Some(name) = &call.arg_name {
            return self.params.iter().position(|param| name_of(param) == name);
        }
        if call.index >= call.unnamed && !call.named.is_empty() {
            // 名前のある引数の後ろには、まだ書いていない仮引数の名前を書く
            let is_new =
                |param: &Range<usize>| !call.named.iter().any(|name| name_of(param) == name);
            let rest = self.params.get(call.unnamed..)?;
            return Some(call.unnamed + rest.iter().position(is_new)?);
        }
        let last = self.params.len().checked_sub(1)?;
        // `println!(..)`と、`...string`のように、好きな数の引数を受け取るもの
        let is_variadic = text(&self.params[last]).contains("..");
        (call.index <= last || is_variadic).then(|| call.index.min(last))
    }
}

/// 名前の後ろの`( )`にある仮引数の位置
fn find_params(label: &str) -> Option<Vec<Range<usize>>> {
    let errors = Rc::new(RefCell::new(Errors::new()));
    let tokens = source::tokenize(String::new(), label.to_string(), &errors).tokens;
    let mut params = vec![];
    let mut current: Option<Range<usize>> = None;
    // 型引数の`< >`と、外側の`( )`も含む、括弧の深さ
    let mut depth = 0i32;
    let mut is_open = false;
    let mut before = None;
    for token in &tokens {
        // `pub(crate)`の`( )`は含まない
        let is_pub = before.replace(&token.kind) == Some(&TokenKind::Keyword(Keyword::Pub));
        let change = match token.kind {
            TokenKind::OpenDelim(_) | TokenKind::Lt => 1,
            TokenKind::CloseDelim(_) | TokenKind::Gt => -1,
            TokenKind::Shr => -2,
            _ => 0,
        };
        if !is_open {
            let is_paren = token.kind == TokenKind::OpenDelim(Delimiter::Parenthesis);
            is_open = depth == 0 && is_paren && !is_pub;
            depth += if is_open { 0 } else { change };
            continue;
        }
        let is_end = depth == 0 && change < 0;
        if is_end || depth == 0 && token.kind == TokenKind::Comma {
            params.extend(current.take());
            if is_end {
                return Some(params);
            }
            continue;
        }
        depth += change;
        current = Some(match current {
            Some(param) => param.start..token.bytes.end,
            None => token.bytes.clone(),
        });
    }
    None
}

/// `self`か`&mut self`か、`self: Box<Self>`など
fn is_self(param: &str) -> bool {
    let (name, _) = param.split_once(':').unwrap_or((param, ""));
    let name = name.trim_start_matches('&').trim();
    name.trim_start_matches("mut ") == Keyword::SelfLower.to_string()
}

impl Help {
    pub fn to_json(&self, capabilities: &Capabilities) -> Json {
        let signatures = self.signatures.iter().map(|signature| {
            let label = &signature.label;
            let count = |end: usize| Json::from(label[..end].encode_utf16().count());
            let params = signature.params.iter().map(|param| {
                let label = match capabilities.has_label_offset {
                    true => Json::Array(vec![count(param.start), count(param.end)]),
                    false => label[param.clone()].into(),
                };
                Json::object([("label", label)])
            });
            let mut entries = vec![
                ("label", (&**label).into()),
                ("parameters", Json::Array(params.collect())),
            ];
            let docs = show_docs(&signature.description);
            if !docs.is_empty() {
                entries.push(("documentation", capabilities.signature.to_json(&docs)));
            }
            Json::object(entries)
        });
        let mut entries = vec![
            ("signatures", Json::Array(signatures.collect())),
            ("activeSignature", self.active.into()),
        ];
        if let Some(param) = self.param {
            entries.push(("activeParameter", param.into()));
        }
        Json::object(entries)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn params() {
        let params = |label: &str| {
            let params = find_params(label)?;
            let params = params.into_iter().map(|param| label[param].to_string());
            Some(params.collect::<Vec<_>>().join("|"))
        };
        let some = |text: &str| Some(text.to_string());
        assert_eq!(params("fn f()"), some(""));
        assert_eq!(
            params("pub fn f(a: i32, b: string) -> i32"),
            some("a: i32|b: string")
        );
        assert_eq!(
            params("fn f<T: Into<(i32, i32)>, U>(&self, a: Map<T, Vec<U>>, b: (i32, i32))"),
            some("&self|a: Map<T, Vec<U>>|b: (i32, i32)")
        );
        assert_eq!(
            params("let f: fn(i32, fn(i32) -> i32) -> i32"),
            some("i32|fn(i32) -> i32")
        );
        assert_eq!(params("pub(crate) fn f(a: i32)"), some("a: i32"));
        assert_eq!(params("pub(crate) a: i32"), None);
        assert_eq!(params("fn println!(..)"), some(".."));
        assert_eq!(params("Circle(f64)"), some("f64"));
        assert_eq!(params("let a: i32"), None);
        assert_eq!(params("fn f(a: i32"), None);
    }

    #[test]
    fn receivers() {
        for receiver in ["self", "&self", "&mut self", "mut self", "self: Box<Self>"] {
            assert!(is_self(receiver), "{receiver}");
        }
        for param in ["selfish: i32", "a: &self", "i32"] {
            assert!(!is_self(param), "{param}");
        }
    }
}
