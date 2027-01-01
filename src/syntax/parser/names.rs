//! 名前が指すものを、`Program::names`に記録する。記録しない場合は、何もしない

use super::Parser;
use crate::error::Place;
use crate::program::callee::CalleeCell;
use crate::program::class::ImplKind;
use crate::program::names::Symbol;
use crate::program::object::Object;
use crate::program::resolve::NameKind;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use crate::syntax::ast::Path;
use crate::syntax::lexer::is_variable_name;
use crate::syntax::token::{Token, TokenKind};
use std::cell::RefCell;
use std::ops::Range;
use std::rc::Rc;

impl Parser<'_> {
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
            names.push((place, symbol()));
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

    /// 解析中のモジュールにある`name`。`idx`に書いてある
    pub(super) fn note_name(&mut self, name: &str, idx: usize, kind: NameKind) {
        if self.names.is_some() {
            let path = self.path(vec![name.to_string()]);
            self.note_path(&path, &[idx], Some(kind));
        }
    }

    /// `idx`に書いた`Self`。トレイトの中では、何の型かが決まっていない
    pub(super) fn note_self_type(&mut self, idx: usize) {
        if self.names.is_some()
            && let Some(im) = &self.current_impl
            && im.kind != ImplKind::TraitDef
        {
            let path = im.path.clone();
            self.note_path(&path, &[idx], Some(NameKind::Type));
        }
    }

    /// `path`の最後の部分の名前が、`written`のトークンに、順番に書いてある
    pub(super) fn note_path(&mut self, path: &Path, written: &[usize], kind: Option<NameKind>) {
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
        for (i, idx) in written.iter().rev().enumerate() {
            let symbol = || Symbol::Path {
                path: Rc::clone(&path),
                len: count.saturating_sub(i),
                kind: if i == 0 { kind } else { Some(NameKind::Type) },
            };
            self.note(*idx, symbol);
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
        // `f::<i32>`の、最後の名前
        let mut depth = 0;
        let name = path.rev().find(|idx| {
            match self.tokens[*idx].kind {
                TokenKind::Gt => depth += 1,
                TokenKind::Shr => depth += 2,
                TokenKind::Lt => depth -= 1,
                TokenKind::PathSep => (),
                _ => return depth == 0,
            }
            false
        });
        if let Some(idx) = name {
            self.note(idx, || Symbol::Call(Rc::clone(callee)));
        }
    }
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
