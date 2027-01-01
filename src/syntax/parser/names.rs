//! 名前が指すものを、`Program::names`に記録する。記録しない場合は、何もしない

use super::Parser;
use crate::error::Place;
use crate::program::callee::CalleeCell;
use crate::program::class::ImplKind;
use crate::program::names::{CURSOR, Call, Context, NewArg, Scope, Symbol, is_cursor};
use crate::program::object::Object;
use crate::program::resolve::NameKind;
use crate::program::resolve::suggest::NameUse;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use crate::syntax::ast::{Args, FieldName, Path};
use crate::syntax::lexer::is_variable_name;
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::cell::RefCell;
use std::collections::HashSet;
use std::ops::Range;
use std::rc::Rc;

/// 関数の呼び出しの、トークンの位置
pub(super) struct CallSite {
    /// 式の始まり。メソッドの場合は、名前の位置
    pub(super) begin: usize,
    pub(super) name: Option<usize>,
    /// `(`の位置
    pub(super) open: usize,
    pub(super) is_method: bool,
}

impl<'a> Parser<'a> {
    /// `idx`にあるトークンの名前が指すもの
    pub(super) fn note(&mut self, idx: usize, symbol: impl FnOnce() -> Symbol) {
        if self.names.is_some()
            && let Some(place) = self.tokens.get(idx..=idx).and_then(Place::of)
        {
            self.note_at(place, symbol);
        }
    }

    fn note_at(&mut self, place: Place, symbol: impl FnOnce() -> Symbol) {
        if let Some(names) = &mut self.names
            && !is_std(&self.current_mod)
            && !self.is_derived
        {
            names.symbols.push((place, symbol()));
        }
    }

    /// `idx`で宣言した、変数か仮引数
    pub(super) fn note_declaration(&mut self, obj: &Rc<RefCell<Object>>, idx: usize) {
        if !obj.borrow().is_ignored() {
            obj.borrow_mut().declared_at = Place::of(&self.tokens[idx..=idx]);
            self.note_object(obj, idx);
        }
    }

    pub(super) fn note_object(&mut self, obj: &Rc<RefCell<Object>>, idx: usize) {
        self.note(idx, || Symbol::Object(Rc::clone(obj)));
    }

    /// `idx`で宣言した型引数
    pub(super) fn note_type_param(&mut self, idx: usize) {
        if self.names.is_some()
            && let TokenKind::Identifier(name) = &self.tokens[idx].kind
            && let Some(place) = Place::of(&self.tokens[idx..=idx])
        {
            self.type_param_places.push((name.clone(), place.clone()));
            self.note(idx, || Symbol::TypeParam(place));
        }
    }

    /// 解析中のモジュールにある、型などの名前`name`。`idx`に書いてある
    pub(super) fn note_type_name(&mut self, name: &str, idx: usize) {
        if self.names.is_some() {
            let path = self.path(vec![name.to_string()]);
            self.note_path(&path, &[idx], NameUse::Type);
        }
    }

    /// `idx`に書いた`Self`。トレイトの中では、何の型かが決まっていない
    pub(super) fn note_self_type(&mut self, idx: usize) {
        if self.names.is_some()
            && let Some(im) = &self.current_impl
            && im.kind != ImplKind::TraitDef
        {
            let path = im.path.clone();
            self.note_path(&path, &[idx], NameUse::Type);
        }
    }

    /// `path`の最後の部分の名前が、`written`のトークンに、順番に書いてある
    pub(super) fn note_path(&mut self, path: &Path, written: &[usize], usage: NameUse) {
        if self.names.is_none() || is_std(&self.current_mod) || self.is_derived {
            return;
        }
        let mut path = path.clone();
        if path.base.is_none()
            && let Some(param) = (self.type_params.iter())
                .find(|param| param.name == path.segments[0])
                .cloned()
        {
            let places = self.type_param_places.iter().rev();
            let place = places.clone().find(|(name, _)| *name == param.name);
            if let Some((_, place)) = place
                && let [idx, ..] = written
            {
                let place = place.clone();
                self.note(*idx, || Symbol::TypeParam(place));
            }
            if path.segments.len() == 1 {
                return;
            }
            path.base = Some(RRType::new(Type::Param(param)));
        }
        let path = Rc::new(path);
        let count = path.segments.len();
        let kind = usage.is_type().then_some(NameKind::Type);
        for (i, idx) in written.iter().rev().enumerate() {
            self.note_context(*idx, |this| Context::Path {
                path: Path::clone(&path),
                index: count.saturating_sub(i + 1),
                usage: if i == 0 { usage } else { NameUse::TypeOrTrait },
                scope: this.scope_at(written[0]),
            });
            let symbol = || Symbol::Path {
                path: Rc::clone(&path),
                len: count.saturating_sub(i),
                kind: if i == 0 { kind } else { Some(NameKind::Type) },
            };
            self.note(*idx, symbol);
        }
    }

    /// `idx`に、`CURSOR`を入れた名前がある場合は、そこに書けるもの
    pub(super) fn note_context(&mut self, idx: usize, context: impl FnOnce(&Self) -> Context) {
        if self.names.is_some() && self.is_cursor(idx) {
            let context = context(self);
            if let Some(names) = &mut self.names {
                names.contexts.push(context);
            }
        }
    }

    pub(super) fn is_cursor(&self, idx: usize) -> bool {
        let kind = self.tokens.get(idx).map(|token| &token.kind);
        matches!(kind, Some(TokenKind::Identifier(name)) if is_cursor(name))
    }

    /// 次が、値をまだ書いていない、`CURSOR`を入れたフィールドの名前の場合は、後ろの`,`も読む
    pub(super) fn eat_cursor_field(&mut self) -> Option<FieldName<'a>> {
        if !self.is_cursor(self.idx) || self.tokens[self.idx + 1].kind == TokenKind::Colon {
            return None;
        }
        let token = &self.tokens[self.idx..=self.idx];
        let name = token[0].kind.to_string();
        self.bump();
        self.eat(TokenKind::Comma);
        Some(FieldName { name, token })
    }

    /// 解析中の関数で使える変数。同じ名前のものは、内側にあるものだけを含む
    fn visible_variables(&self) -> Vec<Rc<RefCell<Object>>> {
        let mut variables: Vec<Rc<RefCell<Object>>> = vec![];
        let mut names = HashSet::new();
        for function in self.functions.iter().rev() {
            let symbol_table = function.func.symbol_table.borrow();
            for obj in symbol_table
                .scopes
                .iter()
                .rev()
                .flat_map(|scope| scope.iter().rev())
            {
                let name = obj.borrow().name.clone();
                if is_variable_name(&name) && !is_cursor(&name) && names.insert(name) {
                    variables.push(Rc::clone(obj));
                }
            }
        }
        variables
    }

    /// `idx`に1つの名前だけを書く場合に使えるもの
    pub(super) fn scope_at(&self, idx: usize) -> Scope {
        let type_params = self.type_params.iter().filter_map(|param| {
            let mut places = self.type_param_places.iter().rev();
            let (_, place) = places.find(|(name, _)| *name == param.name)?;
            Some(place.clone())
        });
        let before = idx.checked_sub(1).map(|idx| &self.tokens[idx].kind);
        let is_statement = matches!(
            before,
            Some(
                TokenKind::Semi
                    | TokenKind::OpenDelim(Delimiter::Brace)
                    | TokenKind::CloseDelim(Delimiter::Brace)
            )
        );
        Scope {
            variables: self.visible_variables(),
            type_params: type_params.collect(),
            has_self_type: self.current_impl.is_some(),
            is_statement: is_statement && !self.functions.is_empty(),
        }
    }

    /// `begin`から今の位置の前までに、`Program::focus`の位置があるか。間の空白も含む
    fn has_focus(&self, begin: usize) -> bool {
        let Some(focus) = &self.focus else {
            return false;
        };
        let Some(begin) = self.tokens.get(begin) else {
            return false;
        };
        begin.file.path == focus.path
            && (begin.bytes.start..=self.here_offset()).contains(&focus.offset)
    }

    /// 次のトークンの始まりか、補った閉じ括弧の次のトークンの始まり
    fn here_offset(&self) -> usize {
        let mut rest = self.tokens[self.idx.min(self.tokens.len())..].iter();
        let next = rest.find(|token| !token.bytes.is_empty() || token.kind == TokenKind::Eof);
        next.or(self.tokens.last())
            .map_or(0, |token| token.bytes.start)
    }

    /// 関数`name`の、`begin`から今の位置の前までの解析を終えた
    pub(super) fn note_function(&mut self, name: &[Token], begin: usize) {
        if self.has_focus(begin)
            && let Some(names) = &mut self.names
        {
            names.focused.extend(Place::of(name));
        }
    }

    /// 関数の引数`args`。`commas`は、それを区切る`,`の位置。今の位置は、`)`の次のトークン
    pub(super) fn note_args(&mut self, site: &CallSite, args: &Args, commas: &[usize]) {
        let Some(focus) = &self.focus else {
            return;
        };
        let offset = focus.offset;
        // `)`の後ろは含まない。補った`)`の場合は、次のトークンまで含む
        let close = self.idx.saturating_sub(1);
        let is_inside = match self.tokens.get(close) {
            Some(token) if !token.bytes.is_empty() => offset <= token.bytes.start,
            _ => offset <= self.here_offset(),
        };
        let Some(open) = (self.tokens.get(site.open))
            .filter(|token| token.kind == TokenKind::OpenDelim(Delimiter::Parenthesis))
        else {
            return;
        };
        if open.file.path != focus.path || offset < open.bytes.end || !is_inside {
            return;
        }
        // クロージャの`{ }`の中では、外側の関数の引数を書いているわけではない
        let mut depth = 0usize;
        for token in &self.tokens[site.open + 1..close.max(site.open + 1)] {
            if token.bytes.start >= offset {
                break;
            }
            match token.kind {
                TokenKind::OpenDelim(Delimiter::Brace) => depth += 1,
                TokenKind::CloseDelim(Delimiter::Brace) => depth = depth.saturating_sub(1),
                _ => (),
            }
        }
        if depth > 0 {
            return;
        }
        let is_before = |idx: &&usize| self.tokens[**idx].bytes.end <= offset;
        let index = commas.iter().take_while(is_before).count();
        // 名前のある引数は、名前のない引数より後ろに並ぶ
        let arg_name = (index + args.names.len()).checked_sub(args.values.len());
        let arg_name = arg_name.and_then(|i| args.names.get(i));
        let place = |idx: usize| self.tokens.get(idx..=idx).and_then(Place::of);
        let Some(begin) = place(site.begin) else {
            return;
        };
        let separators = [site.open].into_iter().chain(commas.iter().copied());
        let mut starts = separators.map(|idx| idx + 1);
        let new_arg = starts.find(|idx| self.is_cursor(*idx)).map(|idx| {
            match self.tokens.get(idx + 1).map(|token| &token.kind) {
                Some(TokenKind::Colon) => NewArg::Name,
                _ => NewArg::NameOrValue,
            }
        });
        let not_written = args.names.len() + usize::from(new_arg == Some(NewArg::NameOrValue));
        let named = args.names.iter().map(|field| field.name.clone());
        let call = Call {
            begin,
            name: site.name.and_then(place),
            is_method: site.is_method,
            index,
            arg_name: arg_name.map(|field| field.name.clone()),
            unnamed: args.values.len().saturating_sub(not_written),
            named: named.filter(|name| !is_cursor(name)).collect(),
            new_arg,
        };
        if let Some(names) = &mut self.names {
            names.calls.push(call);
        }
    }

    /// 書式文字列`token`の、`{name}`や`{:width$}`に書いた変数
    pub(super) fn note_format(&mut self, token: &[Token]) {
        if self.names.is_none() {
            return;
        }
        let Some(Place { file, bytes }) = Place::of(token) else {
            return;
        };
        let text = file.text.get(bytes.clone()).unwrap_or_default();
        if has_cursor_in_format(text) {
            let variables = self.visible_variables();
            if let Some(names) = &mut self.names {
                names.contexts.push(Context::Variable(variables));
            }
        }
        for range in variable_names(text) {
            let Some((_, obj)) = self.find_nearest_variable(&text[range.clone()]) else {
                continue;
            };
            let place = Place {
                file: Rc::clone(&file),
                bytes: bytes.start + range.start..bytes.start + range.end,
            };
            self.note_at(place, || Symbol::Object(obj));
        }
    }

    /// `path`のトークンに書いた関数の呼び出し
    pub(super) fn note_call(&mut self, callee: &CalleeCell, path: Range<usize>) {
        if let Some(idx) = self.last_name(path) {
            self.note(idx, || Symbol::Call(Rc::clone(callee)));
        }
    }

    /// `path`のトークンに書いた`f::<i32>`の、最後の名前`f`の位置
    pub(super) fn last_name(&self, mut path: Range<usize>) -> Option<usize> {
        let mut depth = 0;
        path.rfind(|idx| {
            match self.tokens[*idx].kind {
                TokenKind::Gt => depth += 1,
                TokenKind::Shr => depth += 2,
                TokenKind::Lt => depth -= 1,
                TokenKind::PathSep => (),
                _ => return depth == 0,
            }
            false
        })
    }
}

/// 書式文字列のソース`text`の、`{`の直後に、`CURSOR`を入れた名前があるか。`}`は、まだ書いていないこともある
fn has_cursor_in_format(text: &str) -> bool {
    let Some(at) = text.find(CURSOR) else {
        return false;
    };
    let is_name = |c: char| c.is_ascii_alphanumeric() || c == '_';
    let before = text[..at].trim_end_matches(is_name).trim_end();
    let count = before.len() - before.trim_end_matches('{').len();
    // `{{`は`{`を、`\u{61}`は文字を表す
    count % 2 == 1 && !before.ends_with("\\u{")
}

/// 書式文字列のソース`text`の中で、変数の名前だけを書いた場所
fn variable_names(text: &str) -> Vec<Range<usize>> {
    let mut names = vec![];
    let mut rest = 0;
    while let Some(begin) = text[rest..].find('{').map(|i| rest + i + 1) {
        rest = begin;
        // `{{`は`{`を、`\u{61}`は文字を表す
        if text[begin..].starts_with('{') {
            rest += 1;
            continue;
        }
        if text[..begin].ends_with("\\u{") {
            continue;
        }
        let end = text[begin..].find(['{', '}']).unwrap_or(text.len() - begin) + begin;
        // `:`より後ろの、幅と桁数
        let (argument, spec) =
            text[begin..end].split_at(text[begin..end].find(':').unwrap_or(end - begin));
        let counts = spec.match_indices('$').map(|(i, _)| {
            let is_end = |c: char| !c.is_ascii_alphanumeric() && c != '_';
            let name = spec[..i].rsplit(is_end).next().unwrap_or_default();
            // 前に0を並べることを表す`0`
            let name = name.strip_prefix('0').unwrap_or(name);
            let end = begin + argument.len() + i;
            end - name.len()..end
        });
        let indent = argument.len() - argument.trim_start().len();
        let name = begin + indent..begin + indent + argument.trim().len();
        names.extend([name].into_iter().chain(counts));
    }
    names.retain(|name| is_variable_name(&text[name.clone()]));
    names
}

#[cfg(test)]
mod tests {
    use super::variable_names;

    #[test]
    fn names_in_format() {
        let names = |text: &str| {
            let names = variable_names(text).into_iter();
            names
                .map(|name| format!("{}{}", &text[name.clone()], name.start))
                .collect::<Vec<_>>()
                .join(" ")
        };
        assert_eq!(names("{a} { b }{c:?}"), "a1 b6 c10");
        assert_eq!(names("{{a}} {{{b}}}"), "b9");
        assert_eq!(names("{} {0} {a.b} {a + 1} {"), "");
        assert_eq!(names("{x:>w$.prec$} {:w$}"), "x1 w4 prec7 w16");
        assert_eq!(names("\\u{a}{b}"), "b6");
        assert_eq!(names("{x:08} {x:0w$} {:、>w$}"), "x1 x8 w11 w21");
        // 名前に使える文字は、ASCIIだけ
        assert_eq!(names("あ{値}{:、幅$}{a"), "a19");
    }
}
