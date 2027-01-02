//! 構文木の、式と文

use crate::program::callee::{Callee, CalleeCell, Derefs};
use crate::program::class::EnumDef;
use crate::program::constant::Constant;
use crate::program::library::member::StaticField;
use crate::program::object::{EnumObject, Object};
use crate::program::types::{ArrayLen, FloatLit, RRType, RefKind, Type};
use crate::syntax::builder::{new_field_node, new_unary_op_node};
use crate::syntax::pattern::{Arm, MatchKind, Pattern};
use crate::syntax::token::Token;
use std::borrow::Cow;
use std::cell::RefCell;
use std::fmt;
use std::rc::Rc;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum UnaryOpKind {
    Neg,   // -
    Not,   // !
    Deref, // *
    /// `&`か`&mut`
    Ref(RefKind),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BinaryOpKind {
    Add,    // +
    Sub,    // -
    Mul,    // *
    Div,    // /
    Rem,    // %
    BitXor, // ^
    BitAnd, // &
    BitOr,  // |
    Shl,    // <<
    Shr,    // >>
    Eq,     // ==
    Lt,     // <
    Le,     // <=
    Ne,     // !=
    Gt,     // >
    Ge,     // >=
}

impl BinaryOpKind {
    pub fn is_shift(self) -> bool {
        matches!(self, BinaryOpKind::Shl | BinaryOpKind::Shr)
    }

    pub fn is_arithmetic(self) -> bool {
        matches!(
            self,
            BinaryOpKind::Add
                | BinaryOpKind::Sub
                | BinaryOpKind::Mul
                | BinaryOpKind::Div
                | BinaryOpKind::Rem
        )
    }

    /// 結果が`bool`になる演算子か
    pub fn is_comparison(self) -> bool {
        matches!(
            self,
            BinaryOpKind::Eq
                | BinaryOpKind::Lt
                | BinaryOpKind::Le
                | BinaryOpKind::Ne
                | BinaryOpKind::Gt
                | BinaryOpKind::Ge
        )
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ShortCircuitOpKind {
    And, // &&
    Or,  // ||
}

/// 式の結果を、どのような形で使うか
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Access {
    /// 値を使う
    Value,
    /// 値を積むが、比較や表示に使うだけなので、移動しない。コード生成だけで使う
    Read,
    /// メソッドやフィールドの前にある式。値型の場合は、値ではなくアドレスを使う。
    /// `&T`と`&mut T`の場合は、参照先のアドレスを使う
    Receiver,
    /// `&`の後ろにある式。型に関わらず、アドレスを使う
    Address,
    /// トレイトのメソッドの前にある式と、参照先のアドレスを変数に入れる式。参照の場合は参照先の、それ以外の場合は式の値の
    /// アドレスを使う
    Reference,
}

/// .NETの型のコンストラクタの、ILでの名前
pub const CONSTRUCTOR: &str = ".ctor";

/// `x[i]`で呼び出す、`Index`の関数と、標準ライブラリの型の関数。参照を返す
pub const INDEX_METHOD: &str = "index";

/// `x[i] = 1`などの、値を変更する`x[i]`で呼び出す、`IndexMut`の関数と、標準ライブラリの型の関数
pub const INDEX_MUT_METHOD: &str = "index_mut";

/// `x[a..<b]`と`x[a..<=b]`で呼び出す、標準ライブラリの型の関数
pub const INDEX_RANGE_METHOD: &str = "index_range";

/// `x[a..]`で呼び出す、標準ライブラリの型の関数
pub const INDEX_FROM_METHOD: &str = "index_from";

impl Access {
    /// `ty`型の式の場合に、値ではなくアドレスを使うか。`&T`はILでは普通の値なので、参照先のアドレスを得るために、
    /// `&T`が入っている場所のアドレスを使う
    pub fn needs_address(self, ty: &Type) -> bool {
        match self {
            Access::Value | Access::Read => false,
            Access::Receiver => {
                ty.may_be_valuetype() || matches!(ty, Type::Ptr(RefKind::Shared, _))
            }
            Access::Address => *ty != Type::Never,
            Access::Reference => !matches!(ty, Type::Never | Type::Ptr(RefKind::Mut, _)),
        }
    }

    /// 参照を返す式の場合に、参照先のアドレスを使うか
    pub fn uses_target(self) -> bool {
        matches!(self, Access::Receiver | Access::Reference)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Node<'a> {
    pub kind: NodeKind<'a>,
    pub token: &'a [Token],
}

impl<'a> Node<'a> {
    /// 場所を表す式かどうか。それ以外の式の値は、アドレスを得るために一時変数に格納する必要がある
    pub fn is_place(&self) -> bool {
        self.place_test()()
    }

    /// `is_place`の結果を返す関数。`x[i]`と定数の結果は型検査で決まるので、型検査の後で使う
    pub fn place_test(&self) -> impl Fn() -> bool + use<> {
        let is_place = matches!(
            self.kind,
            NodeKind::Variable { .. } | NodeKind::Field { .. }
        );
        let callee = match &self.kind {
            NodeKind::ArrayRef { callee, .. } => Some(Rc::clone(callee)),
            _ => None,
        };
        let value = match &self.kind {
            NodeKind::Path { value, .. } => Some(Rc::clone(value)),
            _ => None,
        };
        move || {
            let is_shared = |value: &PathValue| matches!(value, PathValue::Constant(constant) if constant.is_aggregate());
            is_place
                || callee
                    .as_ref()
                    .is_some_and(|callee| callee.borrow().is_none())
                || value
                    .as_ref()
                    .is_some_and(|value| value.borrow().as_ref().is_some_and(is_shared))
        }
    }

    /// この式の中にある式。パターンに書いた値と、クロージャの本体は含まない
    pub fn children_mut(&mut self) -> Vec<&mut Self> {
        match &mut self.kind {
            NodeKind::Integer { .. }
            | NodeKind::Float { .. }
            | NodeKind::String { .. }
            | NodeKind::Lambda { .. }
            | NodeKind::Variable { .. }
            | NodeKind::Path { .. }
            | NodeKind::Break { .. }
            | NodeKind::Continue { .. }
            | NodeKind::Empty => vec![],
            NodeKind::Builtin { args: nodes, .. }
            | NodeKind::Array { items: nodes, .. }
            | NodeKind::Tuple { items: nodes }
            | NodeKind::Block { stmts: nodes } => nodes.iter_mut().collect(),
            NodeKind::Call { args, .. } => args.values.iter_mut().collect(),
            NodeKind::Let { init: expr, .. } | NodeKind::Return { expr, .. } => {
                expr.iter_mut().map(|node| &mut **node).collect()
            }
            NodeKind::LetPattern { init, els, .. } => {
                let els = els.iter_mut().map(|node| &mut **node);
                [&mut **init].into_iter().chain(els).collect()
            }
            NodeKind::Method { expr, args, .. } | NodeKind::CallValue { expr, args, .. } => {
                [&mut **expr].into_iter().chain(&mut args.values).collect()
            }
            NodeKind::Struct {
                args, values, base, ..
            } => {
                let args = args.iter_mut().flat_map(|args| &mut args.values);
                let base = base.iter_mut().map(|base| &mut base.expr);
                args.chain(values).chain(base).collect()
            }
            NodeKind::Field { expr, .. }
            | NodeKind::Repeat { value: expr, .. }
            | NodeKind::Loop { then: expr, .. }
            | NodeKind::Try { expr, .. }
            | NodeKind::Cast { expr, .. }
            | NodeKind::UnaryOp { expr, .. }
            | NodeKind::Semi { expr } => vec![expr],
            NodeKind::ArrayRef {
                expr: l, idx: r, ..
            }
            | NodeKind::While {
                cond: l, then: r, ..
            }
            | NodeKind::Range {
                begin: l, end: r, ..
            }
            | NodeKind::Assign { lhs: l, rhs: r }
            | NodeKind::BinaryOp { lhs: l, rhs: r, .. }
            | NodeKind::ShortCircuitOp { lhs: l, rhs: r, .. } => vec![l, r],
            NodeKind::If {
                cond, then, els, ..
            } => {
                let els = els.iter_mut().map(|node| &mut **node);
                [&mut **cond, &mut **then].into_iter().chain(els).collect()
            }
            NodeKind::Match { expr, arms, .. } => {
                let arms = arms.iter_mut().flat_map(Arm::children_mut);
                [&mut **expr].into_iter().chain(arms).collect()
            }
            NodeKind::For { iter, arm, .. } => [&mut **iter]
                .into_iter()
                .chain(arm.children_mut())
                .collect(),
        }
    }

    /// 定数の場合は、その定数。型検査の後で使う
    pub fn constant(&self) -> Option<Rc<Constant>> {
        let NodeKind::Path { value, .. } = &self.kind else {
            return None;
        };
        match value.borrow().as_ref()? {
            PathValue::Constant(constant) => Some(Rc::clone(constant)),
            _ => None,
        }
    }

    /// `*x`も含めて、変数か、その一部を表す式か。それ以外の式の値は、どこかに入れない限り、使い終わったことになる
    pub fn denotes_place(&self) -> bool {
        matches!(
            self.kind,
            NodeKind::Variable { .. }
                | NodeKind::Field { .. }
                | NodeKind::ArrayRef { .. }
                | NodeKind::UnaryOp {
                    kind: UnaryOpKind::Deref,
                    ..
                }
        )
    }

    /// 値の代わりに、参照先のアドレスが入っている変数か
    pub fn holds_address(&self) -> bool {
        matches!(&self.kind, NodeKind::Variable { obj } if obj.borrow().holds_address())
    }

    /// 変更できない変数か。`&T`型の場合は、変数を使い終わるまで、参照先のアドレスも変わらない
    pub fn is_fixed_variable(&self) -> bool {
        matches!(&self.kind, NodeKind::Variable { obj } if !obj.borrow().is_mutable())
    }

    /// `&a.b`のような、変数かその一部への参照か。その値を使い終わるまで、参照先は変わらないことを、借用の検査で調べるので、
    /// 参照先の値をコピーせずに、アドレスを使える
    pub fn is_place_reference(&self) -> bool {
        let NodeKind::UnaryOp {
            kind: UnaryOpKind::Ref(RefKind::Shared),
            expr,
        } = &self.kind
        else {
            return false;
        };
        match &expr.kind {
            // 参照先のアドレスが入っている変数には、参照の値がない
            NodeKind::Variable { obj } => !obj.borrow().is_address,
            _ => expr.denotes_place(),
        }
    }

    /// `match`で、値の代わりに、参照先のアドレスを使う式か。
    /// `arms`に条件がある場合は、条件を調べる間に参照先が変わることがあるので、変数だけで使う
    pub fn is_matched_in_place(&self, arms: &[Arm]) -> bool {
        self.is_fixed_variable()
            || self.is_place_reference() && arms.iter().all(|arm| arm.guard.is_none())
    }

    /// `map[&key]`と`grid[x, y]`の場合は、同じ意味の`*map.index(&key)`と`*grid.index((x, y))`を返す。
    /// 型が決まった後に使う
    pub fn index_call(&self) -> Option<Self> {
        let NodeKind::ArrayRef { expr, idx, callee } = &self.kind else {
            return None;
        };
        let ident = if callee.borrow().as_ref()?.takes_mut_self {
            INDEX_MUT_METHOD
        } else {
            INDEX_METHOD
        };
        let call = Node {
            kind: NodeKind::Method {
                expr: expr.clone(),
                ident: ident.to_string(),
                generics: None,
                args: vec![(**idx).clone()].into(),
                scope: Rc::from([]),
                callee: Rc::clone(callee),
                derefs: Derefs::default(),
            },
            token: self.token,
        };
        Some(new_unary_op_node(UnaryOpKind::Deref, call, self.token))
    }

    /// `for x in &deck`の`&deck`で、`iter`を呼び出す場合は、同じ意味の`(&deck).iter()`。`&`がない場合は、
    /// `iter`の代わりに`into_iter`を呼び出す。型が決まった後に使う
    pub fn iter_call(&self, call: &IterCall) -> Option<Self> {
        let ident = call.callee.borrow().as_ref()?.name.clone();
        Some(Node {
            kind: NodeKind::Method {
                expr: Box::new(self.clone()),
                ident,
                generics: None,
                args: vec![].into(),
                scope: Rc::clone(&call.scope),
                callee: Rc::clone(&call.callee),
                derefs: Rc::clone(&call.derefs),
            },
            token: self.token,
        })
    }

    /// `index`を呼び出して求めた場所か、その一部を表す式か。型が決まった後に使う
    pub fn uses_index_fn(&self) -> bool {
        match &self.kind {
            NodeKind::ArrayRef { expr, callee, .. } => {
                callee.borrow().is_some() || expr.uses_index_fn()
            }
            NodeKind::Field { expr, .. }
            | NodeKind::UnaryOp {
                kind: UnaryOpKind::Deref,
                expr,
            } => expr.uses_index_fn(),
            _ => false,
        }
    }

    /// `v[1..<3]`か。構文解析で、関数の呼び出しに置き換えている
    pub fn is_range_index(&self) -> bool {
        matches!(&self.kind, NodeKind::Method { ident, .. }
            if [INDEX_RANGE_METHOD, INDEX_FROM_METHOD].contains(&ident.as_str()))
    }

    /// `v[1..<3]`の値が、スライスになるか。`string`の場合は、新しい`string`になる。型が決まった後に使う
    pub fn is_slicing(&self) -> bool {
        self.is_range_index()
            && matches!(&self.kind, NodeKind::Method { callee, .. } if callee.borrow().as_ref()
                .is_some_and(|callee| callee.result_type().get_type().slice_item().is_some()))
    }

    /// `&v[1..<3]`の場合は、同じ意味の`v[1..<3]`。スライスは参照を表す値なので、`&`があっても、さらに参照にはしない。
    /// 型が決まった後に使う
    pub fn sliced(&self) -> Option<&Self> {
        match &self.kind {
            NodeKind::UnaryOp {
                kind: UnaryOpKind::Ref(_),
                expr,
            } if expr.is_slicing() => Some(expr),
            _ => None,
        }
    }

    /// `[1, 2]`のように、いつ計算しても同じ値になり、`Drop`も必要ない式か。参照を、値がなくなった後でも使える
    pub fn is_literal(&self) -> bool {
        match &self.kind {
            NodeKind::Integer { .. } | NodeKind::Float { .. } | NodeKind::String { .. } => true,
            NodeKind::Path { value, .. } => match value.borrow().as_ref() {
                Some(PathValue::Constant(constant)) => !constant.is_aggregate(),
                value => matches!(value, Some(PathValue::Variant(..))),
            },
            NodeKind::Array { items, .. } | NodeKind::Tuple { items } => {
                items.iter().all(Self::is_literal)
            }
            NodeKind::Repeat { value: expr, .. }
            | NodeKind::UnaryOp {
                kind: UnaryOpKind::Neg | UnaryOpKind::Not | UnaryOpKind::Ref(RefKind::Shared),
                expr,
            } => expr.is_literal(),
            _ => false,
        }
    }

    /// 式の途中の値を、コンパイラが作った変数に入れる文か。
    /// 元の式の一部なので、一時的な値は、この文の終わりではなく、元の式の終わりまで残る
    pub fn binds_operand(&self) -> bool {
        matches!(&self.kind, NodeKind::Let { obj, .. } if obj.borrow().is_operand())
    }

    /// 式の値になる式。エラーを報告する場所に使う
    pub fn result_token(&self) -> &'a [Token] {
        match &self.kind {
            NodeKind::Block { stmts } if !stmts.is_empty() => stmts.last().unwrap().token,
            NodeKind::Match {
                kind: MatchKind::WhileLet,
                arms,
                ..
            } => arms[0].body.result_token(),
            _ => self.token,
        }
    }

    /// 前に`derefs`個の`*`を付けた式
    pub fn into_dereferenced(self, derefs: &Derefs) -> Self {
        (0..derefs.get()).fold(self, |node, _| {
            let token = node.token;
            new_unary_op_node(UnaryOpKind::Deref, node, token)
        })
    }

    pub fn dereferenced(&self, derefs: &Derefs) -> Cow<'_, Self> {
        if derefs.get() == 0 {
            Cow::Borrowed(self)
        } else {
            Cow::Owned(self.clone().into_dereferenced(derefs))
        }
    }

    /// すぐに消える値の中の場所か。参照の先は含まない。
    /// 代入の左辺の途中にある式は、変数に入れてあるので、その変数の型で調べる。型が決まった後に使う
    pub fn is_in_temporary(&self) -> bool {
        match &self.kind {
            NodeKind::Variable { obj } => {
                let obj = obj.borrow();
                obj.is_operand()
                    && !obj.is_created_object()
                    && !matches!(obj.ty.get_type(), Type::Ptr(..))
            }
            NodeKind::Field { expr, .. } => expr.is_in_temporary(),
            _ => false,
        }
    }
}

/// `for x in &deck`の`&deck`のように、そのままでは繰り返せない値から呼び出す、`iter`か`into_iter`
#[derive(Clone, Debug, PartialEq)]
pub struct IterCall {
    /// `for`を書いたモジュール
    pub scope: Rc<[String]>,
    /// 型検査で決まる。呼び出さない場合は`None`
    pub callee: CalleeCell,
    pub derefs: Derefs,
}

/// `a::b::c`のような、変数ではない名前。何を指すのかは、`Program::resolve`で調べる
#[derive(Clone, Debug, PartialEq)]
pub struct Path {
    /// パスを書いたモジュール
    pub scope: Vec<String>,
    /// 1つ以上の名前
    pub segments: Vec<String>,
    /// `T::f`や`i32::f`のように、1つ目の名前が、モジュールの中から探すものではない場合は、それが表す型
    pub base: Option<RRType>,
    /// 式の中で、`Vec::<i32>::new`のように書いた型引数と、それが何番目の名前の後ろにあるか
    pub generics: Vec<(usize, Vec<RRType>)>,
    /// 関数の中に書いた関数で、1つ目の名前が、外側の関数の変数か型引数と同じか。使えない理由の説明に使う
    pub is_outer: bool,
}

impl Path {
    /// 1つ目の名前の前に、`name`を付ける
    pub fn push_front(&mut self, name: &str) {
        self.segments.insert(0, name.to_string());
        self.generics.iter_mut().for_each(|(index, _)| *index += 1);
    }

    /// 最後の名前
    pub fn name(&self) -> &str {
        self.segments.last().unwrap()
    }

    /// .NETの型のコンストラクタを指すか
    pub fn is_constructor(&self) -> bool {
        self.name() == CONSTRUCTOR
    }

    /// プログラムに書いた、最後の名前。コンストラクタの場合は、型の名前になる
    pub fn shown_name(&self) -> &str {
        match &self.segments[..] {
            [.., ty, _] if self.is_constructor() => ty,
            _ => self.name(),
        }
    }

    /// 後ろから`i`番目の名前に書いた型引数
    pub fn generics_from_end(&self, i: usize) -> Option<&Vec<RRType>> {
        self.generics
            .iter()
            .find(|(index, _)| index + i + 1 == self.segments.len())
            .map(|(_, args)| args)
    }
}

/// `Point { x: 1, ..base }`の、`..`の後ろ
#[derive(Clone, Debug, PartialEq)]
pub struct StructBase<'a> {
    /// 変数か、変数の中の場所
    pub expr: Node<'a>,
    /// 値を書いていないフィールドの名前。型検査で決まる
    pub rest: Rc<RefCell<Vec<String>>>,
}

impl<'a> StructBase<'a> {
    /// 値を書いていないフィールドの値になる、`base.y`のような式
    pub fn values(&self) -> Vec<Node<'a>> {
        let rest = self.rest.borrow();
        let values = rest.iter().map(|name| self.field(name));
        values.collect()
    }

    pub fn field(&self, name: &str) -> Node<'a> {
        new_field_node(self.expr.clone(), name.to_string(), self.expr.token)
    }
}

/// 呼び出しではないパスが表す値
#[derive(Clone, Debug, PartialEq)]
pub enum PathValue {
    Variant(Rc<EnumDef>, EnumObject),
    /// フィールドのある`enum`の、フィールドのない値を作る関数
    Constructor(Callee),
    StaticField(StaticField),
    Constant(Rc<Constant>),
    /// 値として使う関数と、その値の型。クロージャと同じように、型は型検査で決まる
    Function(Callee, RRType),
}

#[derive(Clone, Debug, PartialEq)]
pub enum NodeKind<'a> {
    Integer {
        ty: RRType,
        num: i128, // -?[1-9][0-9]*
    },
    Float {
        ty: RRType,
        num: FloatLit, // -?[1-9][0-9]*\.[0-9]+
    },
    String {
        ty: RRType,
        str: String, // ".*"
    },
    Builtin {
        kind: Builtin,
        args: Vec<Node<'a>>,
    },
    Let {
        obj: Rc<RefCell<Object>>,
        init: Option<Box<Node<'a>>>,
    },
    /// `let (a, b) = t;`のように、値の一部を変数に入れる文
    LetPattern {
        /// `let`か仮引数
        kind: MatchKind,
        pattern: Box<Pattern<'a>>,
        /// `init`の型。型検査で決まる
        ty: RRType,
        init: Box<Node<'a>>,
        /// 当てはまらない場合に実行するブロック。後ろの文には続かない
        els: Option<Box<Node<'a>>>,
    },
    Call {
        path: Path,
        args: Args<'a>,
        callee: CalleeCell,
    },
    Method {
        expr: Box<Node<'a>>,
        ident: String,
        /// `a.f::<i32>()`の`<i32>`
        generics: Option<Vec<RRType>>,
        args: Args<'a>,
        /// 式を書いたモジュール。使えるトレイトを調べるために使う
        scope: Rc<[String]>,
        /// 言語に組み込まれているメソッドの場合は、中身は`None`のままになる
        callee: CalleeCell,
        derefs: Derefs,
    },
    /// `f(..)`の形の、変数や式の値の呼び出し。`f.Invoke(..)`と同じ意味になる
    CallValue {
        expr: Box<Node<'a>>,
        /// 変数の場合は、その名前。変数の値を呼び出せない場合は、同じ名前の関数を呼び出す
        path: Option<Path>,
        args: Args<'a>,
        callee: CalleeCell,
    },
    /// クロージャの本体は、外側の関数の`closures`にある
    Lambda {
        name: String,
    },
    /// `Point { x: 1, y: 2 }`か`Shape::Circle { radius: 1.0 }`。フィールドの値は、書いた順番に計算する。
    /// .NETのオブジェクトを作る場合は、関数を処理する前に、`expand_objects`で別の式に置き換える
    Struct {
        /// 構造体の値を作るための、一時的な変数
        obj: Rc<RefCell<Object>>,
        path: Path,
        /// `Button(owner) { Text: "OK" }`の、`( )`の中の引数
        args: Option<Args<'a>>,
        names: Vec<FieldName<'a>>,
        values: Vec<Node<'a>>,
        base: Option<Box<StructBase<'a>>>,
        /// `enum`の値の場合は、値を作る関数。型検査で決まる
        constructor: CalleeCell,
    },
    Field {
        expr: Box<Node<'a>>,
        ident: String,
        derefs: Derefs,
    },
    Variable {
        obj: Rc<RefCell<Object>>,
    },
    /// `[a, b, c]`。`ty`は、要素の型
    Array {
        ty: RRType,
        items: Vec<Node<'a>>,
    },
    /// `(a, b)`
    Tuple {
        items: Vec<Node<'a>>,
    },
    /// `[value; len]`。`ty`は、要素の型
    Repeat {
        ty: RRType,
        value: Box<Node<'a>>,
        len: ArrayLen,
    },
    ArrayRef {
        expr: Box<Node<'a>>,
        idx: Box<Node<'a>>,
        /// `map[&key]`のように、標準ライブラリの型の`index`を呼び出す場合の関数。型検査で決まる
        callee: CalleeCell,
    },
    /// `enum`の値と、.NETの静的なフィールドと、呼び出さずに値として使う関数
    Path {
        path: Path,
        /// 型検査で決まる
        value: Rc<RefCell<Option<PathValue>>>,
    },
    Block {
        stmts: Vec<Node<'a>>,
    },
    If {
        cond: Box<Node<'a>>,
        then: Box<Node<'a>>,
        els: Option<Box<Node<'a>>>,
        /// 分岐の値を、それぞれ`dyn Shape`に変換する場合は、`dyn Shape`を含む型。型検査で決まる
        result: RRType,
    },
    Match {
        kind: MatchKind,
        expr: Box<Node<'a>>,
        /// `expr`の型。型検査で決まる
        ty: RRType,
        /// `If`の`result`と同じ
        result: RRType,
        arms: Vec<Arm<'a>>,
    },
    While {
        cond: Box<Node<'a>>,
        then: Box<Node<'a>>,
        loop_seq: usize,
    },
    Loop {
        then: Box<Node<'a>>,
        loop_seq: usize,
        has_break: bool,
    },
    /// `for pattern in iter { .. }`
    For {
        iter: Box<Node<'a>>,
        /// `iter`の値から呼び出すメソッド
        call: IterCall,
        /// パターンと、本体
        arm: Box<Arm<'a>>,
        loop_seq: usize,
    },
    /// `begin..<end`か`begin..<=end`
    Range {
        begin: Box<Node<'a>>,
        end: Box<Node<'a>>,
        is_inclusive: bool,
        /// 範囲の値を作る関数。`for`に直接書いた、整数と`char`の範囲では使わない
        callee: CalleeCell,
    },
    Assign {
        lhs: Box<Node<'a>>,
        rhs: Box<Node<'a>>,
    },
    Return {
        expr: Option<Box<Node<'a>>>,
        func_retty: RRType,
    },
    Break {
        loop_seq: usize,
    },
    Continue {
        loop_seq: usize,
    },
    /// `expr?`
    Try {
        expr: Box<Node<'a>>,
        /// `expr`の型。型検査で決まる
        ty: RRType,
        func_retty: RRType,
        /// エラーを変換する`From::from`
        conversion: CalleeCell,
    },
    Cast {
        ty: RRType,
        expr: Box<Node<'a>>,
    },
    UnaryOp {
        kind: UnaryOpKind,
        expr: Box<Node<'a>>,
    },
    BinaryOp {
        kind: BinaryOpKind,
        lhs: Box<Node<'a>>,
        rhs: Box<Node<'a>>,
    },
    ShortCircuitOp {
        kind: ShortCircuitOpKind,
        lhs: Box<Node<'a>>,
        rhs: Box<Node<'a>>,
    },
    Semi {
        expr: Box<Node<'a>>,
    },
    Empty,
}

impl fmt::Display for UnaryOpKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            UnaryOpKind::Neg => write!(f, "-"),
            UnaryOpKind::Not => write!(f, "!"),
            UnaryOpKind::Ref(kind) => write!(f, "{kind}"),
            UnaryOpKind::Deref => write!(f, "*"),
        }
    }
}

impl fmt::Display for BinaryOpKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            BinaryOpKind::Add => write!(f, "+"),
            BinaryOpKind::Sub => write!(f, "-"),
            BinaryOpKind::Mul => write!(f, "*"),
            BinaryOpKind::Div => write!(f, "/"),
            BinaryOpKind::Rem => write!(f, "%"),
            BinaryOpKind::BitXor => write!(f, "^"),
            BinaryOpKind::BitAnd => write!(f, "&"),
            BinaryOpKind::BitOr => write!(f, "|"),
            BinaryOpKind::Shl => write!(f, "<<"),
            BinaryOpKind::Shr => write!(f, ">>"),
            BinaryOpKind::Eq => write!(f, "=="),
            BinaryOpKind::Lt => write!(f, "<"),
            BinaryOpKind::Le => write!(f, "<="),
            BinaryOpKind::Ne => write!(f, "!="),
            BinaryOpKind::Gt => write!(f, ">"),
            BinaryOpKind::Ge => write!(f, ">="),
        }
    }
}

impl fmt::Display for ShortCircuitOpKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            ShortCircuitOpKind::And => write!(f, "&&"),
            ShortCircuitOpKind::Or => write!(f, "||"),
        }
    }
}

/// `Point { x: 1, y }`や、そのパターンに書いた、フィールドの名前。引数に書いた、仮引数の名前にも使う
#[derive(Clone, Debug, PartialEq)]
pub struct FieldName<'a> {
    pub name: String,
    pub token: &'a [Token],
}

/// 呼び出しの`( )`の中に書いた引数。書いた順番に並んでいる
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Args<'a> {
    pub values: Vec<Node<'a>>,
    /// `width: 3`の`width`。名前のある引数は、名前のない引数より後ろに書くので、最後の`names.len()`個の引数の名前になる
    pub names: Vec<FieldName<'a>>,
}

impl<'a> From<Vec<Node<'a>>> for Args<'a> {
    fn from(values: Vec<Node<'a>>) -> Self {
        Args {
            values,
            names: vec![],
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Builtin {
    Assert,
    AssertEq,
    AssertNe,
    /// 構文解析で、`Eprintln`を使う式に置き換える
    Dbg,
    Eprint,
    Eprintln,
    Format,
    /// `{:>8.2}`などで表示する値を、文字列に変換する。引数は、値、桁数、幅の順番に並ぶ。
    /// 桁数と幅は、`Count::Argument`の場合だけある
    Formatted(FormatSpec),
    IncludeBytes,
    IncludeDir,
    IncludeStr,
    /// 構文解析で、`match`に置き換える
    Matches,
    Panic,
    Print,
    Println,
    ReadLine,
}

/// 組み込み関数の名前。説明は、`library/std/builtin.ad`に書く
pub const BUILTINS: [(&str, Builtin); 15] = [
    ("assert", Builtin::Assert),
    ("assert_eq", Builtin::AssertEq),
    ("assert_ne", Builtin::AssertNe),
    ("dbg", Builtin::Dbg),
    ("eprint", Builtin::Eprint),
    ("eprintln", Builtin::Eprintln),
    ("format", Builtin::Format),
    ("include_bytes", Builtin::IncludeBytes),
    ("include_dir", Builtin::IncludeDir),
    ("include_str", Builtin::IncludeStr),
    ("matches", Builtin::Matches),
    ("panic", Builtin::Panic),
    ("print", Builtin::Print),
    ("println", Builtin::Println),
    ("read_line", Builtin::ReadLine),
];

/// 書式文字列の、`{:>8.2}`の`:`より後ろ
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct FormatSpec {
    pub kind: FormatKind,
    /// 幅に足りない部分を埋める、`char`型の文字
    pub fill: u16,
    /// 書いていない場合は、数値は右、他の値は左に寄せる
    pub align: Option<Align>,
    /// `+`
    pub has_plus: bool,
    /// `#`
    pub is_alternate: bool,
    /// `0`
    pub has_zeros: bool,
    pub width: Count,
    pub precision: Count,
}

impl Default for FormatSpec {
    fn default() -> Self {
        FormatSpec {
            kind: FormatKind::Display,
            fill: b' '.into(),
            align: None,
            has_plus: false,
            is_alternate: false,
            has_zeros: false,
            width: Count::None,
            precision: Count::None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FormatKind {
    Display,
    /// `{:?}`
    Debug,
    /// `{:b}`
    Binary,
    /// `{:o}`
    Octal,
    /// `{:x}`
    LowerHex,
    /// `{:X}`
    UpperHex,
}

/// 値は、`library/std/rt.ad`の`fmt`に渡す
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Align {
    Left,
    Center,
    Right,
}

/// 幅か桁数
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Count {
    None,
    Literal(i32),
    /// `{:width$}`のように、引数か変数で指定する
    Argument,
}

impl Builtin {
    /// `name!(..)`の`name`から探す
    pub fn from_name(name: &str) -> Option<Self> {
        let mut builtins = BUILTINS.into_iter();
        Some(builtins.find(|(other, _)| *other == name)?.1)
    }
}
