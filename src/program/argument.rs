//! 引数の渡し方。引数に名前を書いた場合と、既定値のある引数を省略した場合に、書いた引数を仮引数に対応させる

use crate::program::Program;
use crate::program::callee::{Callee, Variadic};
use crate::program::constant::Constant;
use crate::program::function::Function;
use crate::program::library::member::Constant as LibraryConstant;
use crate::program::object::Object;
use crate::program::resolve::Def;
use crate::syntax::ast::FieldName;
use std::rc::Rc;

/// 既定値を計算する定数の、名前の先頭。`<`は名前に使えないので、プログラムの中の定数と同じにならない
const DEFAULT_PREFIX: &str = "<default>";

/// 引数を省略した場合に渡す値
#[derive(Clone, Debug, PartialEq)]
pub enum DefaultValue {
    /// `size: i32 = 10`の`10`。関数を書いたモジュールに、`name`という名前の定数として登録している
    Constant { module: Vec<String>, name: String },
    /// .NETの関数の宣言にある値
    Library(LibraryConstant),
    /// .NETの、`null`か、全てのフィールドが`0`などの値
    Zero,
}

/// 仮引数の名前と既定値
#[derive(Clone, Debug, PartialEq)]
pub struct ParamDecl {
    /// 引数に書ける名前。`_`やパターンの場合は`None`
    pub name: Option<String>,
    pub default: Option<DefaultValue>,
}

/// 書いた引数と、仮引数の対応
#[derive(Clone, Debug, PartialEq)]
pub struct Arrangement {
    /// それぞれの仮引数に渡す、書いた引数の番号。引数を省略した場合は`None`
    pub sources: Vec<Option<usize>>,
    /// 引数を仮引数と違う順番に書いた場合に、書いた順番に計算した値を入れておく、一時的な変数の名前。
    /// 書いた引数の順番に並んでいる
    pub temporaries: Vec<String>,
}

/// 書いた引数を、仮引数に対応させられない理由
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ArrangeError {
    /// 引数が多すぎる
    TooMany,
    /// 省略できない引数が足りない。その仮引数の番号
    Missing(Vec<usize>),
    /// 名前を書けない関数
    Unnamed,
    /// `names`の、この番号の名前の仮引数はない
    Unknown(usize),
    /// `names`の、この番号の名前の仮引数には、他の引数を渡している
    Duplicated(usize),
}

/// 既定値を計算する定数の名前
pub fn default_name() -> String {
    format!("{DEFAULT_PREFIX}{}", crate::seq!())
}

/// 既定値を計算する定数か
pub fn is_default_name(name: &str) -> bool {
    name.starts_with(DEFAULT_PREFIX)
}

impl ParamDecl {
    /// Adelieの関数の仮引数
    pub fn new(param: &Object) -> Self {
        ParamDecl {
            // `_`とパターンの名前は`<`、`Some(..)`などのフィールドの名前は数字で始まる
            name: (!param
                .name
                .starts_with(|c: char| c == '<' || c.is_ascii_digit()))
            .then(|| param.name.clone()),
            default: param.default.as_deref().cloned(),
        }
    }
}

impl Arrangement {
    pub fn new(sources: Vec<Option<usize>>) -> Self {
        Arrangement {
            sources,
            temporaries: vec![],
        }
    }

    /// `written`番目に書いた引数を渡す、仮引数の番号
    pub fn target(&self, written: usize) -> Option<usize> {
        (self.sources.iter()).position(|source| *source == Some(written))
    }

    /// 仮引数の順番に引数を書いたか
    pub fn is_sorted(&self) -> bool {
        self.sources.iter().flatten().is_sorted()
    }

    /// 省略した引数があるか
    pub fn uses_defaults(&self) -> bool {
        self.sources.contains(&None)
    }
}

impl Callee {
    /// `argc`個の引数を渡せるように、仮引数に対応させる。`names`は、後ろの方の引数に書いた名前
    pub fn arrange(self, argc: usize, names: &[FieldName]) -> Result<Self, ArrangeError> {
        if names.is_empty() && self.accepts_argc(argc) {
            return Ok(self);
        }
        let has_name = self.decls.iter().any(|decl| decl.name.is_some());
        if !names.is_empty() && !has_name && !self.params.is_empty() {
            return Err(ArrangeError::Unnamed);
        }
        let positional = argc - names.len();
        // 要素を並べて渡す引数には、名前を書けない
        let begin = self.expanded().map(|(begin, _)| begin);
        let count = begin.unwrap_or(self.params.len());
        let mut sources = vec![None; self.params.len()];
        let is_filled = |index: usize| index < positional;
        for (i, name) in names.iter().enumerate() {
            let is_same = |decl: &ParamDecl| decl.name.as_ref() == Some(&name.name);
            let index = (self.decls.iter().position(is_same)).ok_or(ArrangeError::Unknown(i))?;
            if is_filled(index) || begin == Some(index) || sources[index].is_some() {
                return Err(ArrangeError::Duplicated(i));
            }
            sources[index] = Some(positional + i);
        }
        if positional > count {
            return Err(ArrangeError::TooMany);
        }
        for (i, source) in sources.iter_mut().take(positional).enumerate() {
            *source = Some(i);
        }
        let is_missing = |index: &usize| {
            let has_default = (self.decls.get(*index)).is_some_and(|decl| decl.default.is_some());
            sources[*index].is_none() && !has_default
        };
        let missing = (0..count).filter(is_missing).collect::<Vec<_>>();
        if !missing.is_empty() {
            return Err(ArrangeError::Missing(missing));
        }
        Ok(Callee {
            arrangement: Some(Arrangement::new(sources)),
            ..self
        })
    }

    /// 省略できない引数の数
    pub fn required(&self) -> usize {
        let count = self.params.len() - usize::from(self.variadic != Variadic::No);
        let defaults = self.decls.iter().filter(|decl| decl.default.is_some());
        count - defaults.count().min(count)
    }

    /// `index`番目の仮引数の、エラーに表示する名前
    pub fn param_name(&self, index: usize) -> Option<&str> {
        self.decls.get(index)?.name.as_deref()
    }
}

impl<'a> Program<'a> {
    /// `DefaultValue::Constant`の定数と、その値。計算できなかった場合は、エラーを報告しているので`None`になる
    pub fn default_constant(&self, module: &[String], name: &str) -> Option<Rc<Constant>> {
        let mut namespace = Rc::clone(&self.namespace);
        for name in module {
            let child = namespace.borrow().find_child(name)?;
            namespace = child;
        }
        let func: Rc<Function<'a>> = namespace.borrow().find_fn(name)?;
        let constant = self.constant(&func)?;
        self.reach(&Def::Fn(func));
        Some(constant)
    }
}
