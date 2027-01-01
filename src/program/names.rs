//! プログラムに書いた名前が、それぞれ何を指すか。エディタに、型や定義の場所を表示するために記録する
//!
//! 構文解析で分かるものは`Parser`が、値の型で決まるものは型検査が記録する

use crate::error::Place;
use crate::program::Program;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::function::FunctionId;
use crate::program::object::Object;
use crate::program::resolve::NameKind;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use crate::syntax::ast::{Builtin, Path};
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// 名前が指すもの。型は、型検査が終わった後で決まる
#[derive(Clone, Debug)]
pub enum Symbol {
    /// 変数か仮引数か、フィールド
    Object(Rc<RefCell<Object>>),
    /// 型引数。宣言の場所
    TypeParam(Place),
    /// `impl`かトレイトの宣言に書いた、`type Item`の`Item`の場所
    AssocItem(Place),
    /// トレイトと、その関連型の名前
    AssocType(Type, String),
    /// パスの、`len`番目までの名前が指すもの。`kind`は、パスの全体が指すものの種類で、分からない場合は`None`
    Path {
        path: Rc<Path>,
        len: usize,
        kind: Option<NameKind>,
    },
    /// `f(..)`の`f`
    Call(CalleeCell),
    /// `a.f(..)`の`f`
    Method {
        receiver: RRType,
        name: String,
        callee: CalleeCell,
    },
    /// 引数に書いた、関数の仮引数の名前
    Param(FunctionId, String),
    /// `println!`など
    Macro(Builtin),
    /// `#[derive(..)]`に書いた名前
    Derive(StdTrait),
}

/// 名前の場所と、それが指すもの。同じ場所にあるものは、後に記録したものほど正しい
pub type Names = Vec<(Place, Symbol)>;

impl Program<'_> {
    /// `tokens`の最初のトークンの名前`name`が指すものを、`names`に加える。標準ライブラリの中の名前は含まない。
    /// `+`や`#[derive(..)]`から作った呼び出しのように、`name`が書かれていない場合は、何もしない
    pub fn note(&self, tokens: &[Token], name: &str, symbol: impl FnOnce() -> Symbol) {
        if let Some(names) = &self.names
            && !is_std(&self.current_mod.borrow())
            && let Some(place) = tokens.get(..1).and_then(Place::of)
            && place.text() == Some(name)
        {
            names.borrow_mut().push((place, symbol()));
        }
    }

    /// 型検査で決まった、呼び出す関数。1回だけ使うので取り出す。`names`からも使う場合は、残しておく
    pub fn use_callee(&self, callee: &CalleeCell) -> Option<Callee> {
        match self.names {
            Some(_) => callee.borrow().clone(),
            None => callee.take(),
        }
    }
}
