//! プログラムに書いた名前が、それぞれ何を指すか。エディタに、型や定義の場所を表示するために記録する
//!
//! 構文解析で分かるものは`Parser`が、値の型で決まるものは型検査が記録する

use crate::error::Place;
use crate::program::Program;
use crate::program::callee::{Callee, CalleeCell};
use crate::program::function::FunctionId;
use crate::program::object::Object;
use crate::program::resolve::NameKind;
use crate::program::resolve::suggest::NameUse;
use crate::program::traits::StdTrait;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use crate::syntax::ast::{Builtin, Path};
use crate::syntax::keyword::Keyword;
use crate::syntax::token::{Token, TokenKind};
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

/// 補完の候補を調べる時に、エディタのカーソルの位置に入れる名前。途中まで書いた名前がある場合は、その中に入れる
pub const CURSOR: &str = "__adelie_cursor";

/// `name`が、`CURSOR`を入れた名前か
pub fn is_cursor(name: &str) -> bool {
    name.contains(CURSOR)
}

/// `CURSOR`を入れた場所に、何を書けるか
#[derive(Clone, Debug)]
pub enum Context {
    /// `a.f`の`f`。`a`の型と、それを書いたモジュール
    Member {
        receiver: RRType,
        scope: Vec<String>,
    },
    /// .NETの型の`Button { Text: .. }`の`Text`。`written`は、他に書いてある名前
    Property {
        owner: RRType,
        scope: Vec<String>,
        written: Vec<String>,
    },
    /// 構造体などの値かパターンの、`{ }`の中に書いたフィールドの名前。まだ書いていないフィールド
    Field(Vec<Rc<RefCell<Object>>>),
    /// パスの`index`番目の名前
    Path {
        path: Path,
        index: usize,
        usage: NameUse,
        scope: Scope,
    },
    /// 書式文字列の`{x}`の`x`。使える変数
    Variable(Vec<Rc<RefCell<Object>>>),
    /// 項目の始まり。`is_member`は、`impl`かトレイトの宣言の中か
    Item { is_member: bool },
    /// `#[derive(..)]`に書いたトレイト
    Derive,
    /// `println!`の`!`より前
    Macro,
    /// `T::Item`の`Item`。関連型の名前と、それが指すもの
    AssocType(Vec<(String, Symbol)>),
    /// `Iterator<Item = i32>`の`Item`。トレイトのパス。型引数の型も書ける
    AssocName(Path),
    /// `[x, 0] | [0, x]`の、2つ目の`x`。`|`より前で宣言した変数。`enum`の値なども書ける
    Alternative(Vec<Rc<RefCell<Object>>>),
}

impl Context {
    /// 同じ場所の、他の`Context`の候補にも加えるものか
    pub fn is_additional(&self) -> bool {
        matches!(self, Context::AssocName(_) | Context::Alternative(_))
    }
}

/// 1つの名前だけを書いた場所で使える、モジュールに属さないもの
#[derive(Clone, Debug, Default)]
pub struct Scope {
    /// 変数と仮引数。内側にあるものから順番に並べる
    pub variables: Vec<Rc<RefCell<Object>>>,
    /// 型引数の宣言
    pub type_params: Vec<Place>,
    /// `Self`を使えるか
    pub has_self_type: bool,
    /// 文の始まりか
    pub is_statement: bool,
}

/// エディタのカーソルの位置。この場所に関係するものだけを調べるために使う
#[derive(Clone, Debug)]
pub struct Focus {
    /// `SourceFile::path`
    pub path: String,
    /// ファイルの先頭からの、バイト単位の位置
    pub offset: usize,
}

/// `Focus`の位置を囲む、関数の呼び出しの`( )`
#[derive(Clone, Debug)]
pub struct Call {
    /// `a::f(..)`の`a`。メソッドの場合は、`name`と同じ
    pub begin: Place,
    /// 関数の名前。`f(1)(2)`のように、名前がない場合は`None`
    pub name: Option<Place>,
    /// メソッドの呼び出しか。`self`は、引数には書かない
    pub is_method: bool,
    /// カーソルの位置の引数の番号
    pub index: usize,
    /// `width: 3`のように、引数に付けた名前
    pub arg_name: Option<String>,
    /// 名前を付けずに書いた引数の数。`CURSOR`は含まない
    pub unnamed: usize,
    /// 既に書いた引数に付けた名前
    pub named: Vec<String>,
    /// 引数の始まりに、`CURSOR`を入れた場合
    pub new_arg: Option<NewArg>,
}

/// まだ書いていない引数。仮引数の名前から書き始めることができる
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NewArg {
    /// `area(a)`の`a`のように、名前か値を書く
    NameOrValue,
    /// `area(a: 1)`の`a`のように、名前だけを書く
    Name,
}

/// 記録したもの
#[derive(Debug, Default)]
pub struct Names {
    /// 名前の場所と、それが指すもの。同じ場所にあるものは、後に記録したものほど正しい
    pub symbols: Vec<(Place, Symbol)>,
    pub contexts: Vec<Context>,
    /// 外側にあるものほど、後に記録する
    pub calls: Vec<Call>,
    /// `Focus`の位置を含む関数の、名前の場所。外側にあるものほど、後に記録する
    pub focused: Vec<Place>,
    /// `focused`の関数の中で呼び出している関数の候補。キーは、`Call::begin`
    pub candidates: Vec<(Place, Vec<Callee>)>,
    /// `candidates`の中で、既に書いた引数を渡せるもの。引数が足りない場合などに記録する
    pub fitting: Vec<(Place, Callee)>,
}

impl Program<'_> {
    /// `tokens`の最初のトークンの名前`name`が指すものを、`names`に加える。標準ライブラリの中の名前は含まない。
    /// `+`や`#[derive(..)]`から作った呼び出しのように、`name`が書かれていない場合は、何もしない
    pub fn note(&self, tokens: &[Token], name: &str, symbol: impl FnOnce() -> Symbol) {
        if let Some(names) = &self.names
            && !is_std(&self.current_mod.borrow())
            && let Some(mut place) = tokens.get(..1).and_then(Place::of)
        {
            // 字句解析では、`a.ctor`の`.ctor`は1つのトークンになる
            if tokens[0].kind == TokenKind::Keyword(Keyword::Ctor) {
                place.bytes.start += ".".len();
            }
            if place.text() == Some(name) {
                names.borrow_mut().symbols.push((place, symbol()));
            }
        }
    }

    /// `name`が`CURSOR`を入れた名前の場合は、そこに書けるものを記録する
    pub fn note_context(&self, name: &str, context: impl FnOnce() -> Context) {
        if let Some(names) = &self.names
            && is_cursor(name)
        {
            names.borrow_mut().contexts.push(context());
        }
    }

    /// `tokens`から始まる式で呼び出す関数の候補を記録する
    pub fn note_candidates(&self, tokens: &[Token], candidates: &[Callee]) {
        if let Some(names) = &self.names
            && !names.borrow().calls.is_empty()
            && let Some(place) = tokens.get(..1).and_then(Place::of)
        {
            let candidates = candidates.to_vec();
            names.borrow_mut().candidates.push((place, candidates));
        }
    }

    /// `tokens`から始まる式で、最後まで書くと`callee`を呼び出しそうなことを記録する
    pub fn note_fitting(&self, tokens: &[Token], callee: impl FnOnce() -> Option<Callee>) {
        if let Some(names) = &self.names
            && !names.borrow().calls.is_empty()
            && let Some(place) = tokens.get(..1).and_then(Place::of)
            && let Some(callee) = callee()
        {
            names.borrow_mut().fitting.push((place, callee));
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
