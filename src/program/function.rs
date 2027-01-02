//! 関数とクロージャ

use crate::program::assoc::{AssocType, is_assoc_name};
use crate::program::il_types::{il_name, il_type_args};
use crate::program::namespace::Visibility;
use crate::program::object::{FindSymbol, Object, SymbolTable};
use crate::program::traits::Bound;
use crate::program::types::{RRType, RefKind, Type, TypeParam};
use crate::syntax::ast::Node;
use crate::syntax::builder::new_block_node;
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

#[derive(Clone, Debug, PartialEq)]
pub struct Function<'a> {
    pub name: String,
    /// 関数を書いたモジュール
    pub path: Vec<String>,
    /// `fn f<T>`の`T`
    pub generics: Vec<TypeParam>,
    /// 型引数が満たさなければならない条件。ILでは、それぞれの実装を、`generics`の後ろの型引数で受け取る
    pub bounds: Vec<Bound>,
    /// トレイトの`impl`の関数の場合は、`impl`に書いた条件
    pub impl_bounds: Vec<Bound>,
    /// 宣言と本体に書いた、`I::Item`
    pub assoc_types: Vec<AssocType<'a>>,
    pub rettype: RRType,
    /// 本体。型検査をする前に、`expand_objects`で一部を置き換える
    pub statements: RefCell<Node<'a>>,
    /// トレイトの宣言の中で、本体を省略した場合と、本体が`std.il`にある場合は`false`
    pub has_body: bool,
    /// 関数の名前
    pub token: &'a [Token],
    pub symbol_table: Rc<RefCell<SymbolTable>>,
    pub is_static: bool,
    /// 最後の仮引数で、0個以上の値を受け取るか。中では`Vec`になる
    pub is_variadic: bool,
    pub is_ctor: bool,
    /// この関数の中にあるクロージャ。クロージャの中にあるものも含む
    pub closures: Vec<Rc<Closure<'a>>>,
    pub vis: Visibility,
    /// `enum`、言語に組み込まれている型、`impl Stack<i32>`のような特定の型だけの`impl`の関数の場合は、その型。
    /// ILでは、`self`を1つ目の引数とする普通の関数になる
    pub extends: Option<Type>,
    /// `generics`の始めにある、`extends`の型の`impl`の型引数の数
    pub impl_params: usize,
    /// トレイトの関数か、トレイトの`impl`の関数か。
    /// ILでは、`self`のアドレスか値を1つ目の引数とする、インスタンスのない関数になる
    pub is_trait_fn: bool,
    /// 標準ライブラリの`#[inline]`。ILで、呼び出す場所に展開するように指定する
    pub is_inline: bool,
    /// 標準ライブラリのトレイトの`#[final]`。`impl`では上書きできないので、インターフェイスには入れずに、
    /// 使ったものだけを、`Self`を型引数とする関数として出力する
    pub is_final: bool,
    /// 標準ライブラリの`#[copied]`。値への参照を返す関数で、値が`Copy`の場合は、代わりに、
    /// 名前に`COPYING_SUFFIX`を付けた関数を使って、値をコピーする
    pub has_copying: bool,
    /// `const`か。仮引数はなく、本体は定数の値になる
    pub is_const: bool,
}

/// `Function::has_copying`の関数の代わりに使う関数の、名前の最後の部分
pub const COPYING_SUFFIX: &str = "_copied";

/// 関数の宣言を区別する値。宣言は`Rc`で共有していて、コンパイルが終わるまで動かない
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct FunctionId(usize);

impl FunctionId {
    pub fn new(func: &Function) -> Self {
        FunctionId(std::ptr::from_ref(func).addr())
    }
}

impl<'a> Function<'a> {
    pub fn new(name: &str, path: Vec<String>, is_ctor: bool) -> Self {
        Function {
            name: name.to_string(),
            path,
            generics: vec![],
            bounds: vec![],
            impl_bounds: vec![],
            assoc_types: vec![],
            rettype: RRType::new(Type::Unit),
            statements: RefCell::new(new_block_node(vec![], &[])),
            has_body: true,
            token: &[],
            symbol_table: Rc::new(RefCell::new(SymbolTable::new())),
            is_static: true,
            is_variadic: false,
            is_ctor,
            closures: vec![],
            vis: Visibility::PUBLIC,
            extends: None,
            impl_params: 0,
            is_trait_fn: false,
            is_inline: false,
            is_final: false,
            has_copying: false,
            is_const: false,
        }
    }

    /// 標準ライブラリの関数で、本体が`std.il`にあるか
    pub fn is_external(&self) -> bool {
        !self.has_body && !self.is_trait_fn
    }

    /// 型に属さない関数の、ILでの名前
    pub fn il_name(&self) -> String {
        match &self.extends {
            _ if self.is_external() => self.name.clone(),
            // 別々のモジュールにある、同じ名前の`enum`と区別する
            Some(Type::Enum(_, path, name)) => il_name(path, &format!("{name}.{}", self.name)),
            Some(ty) => il_name(&self.path, &format!("{ty:#}.{}", self.name)),
            None => il_name(&self.path, &self.name),
        }
    }

    /// 仮引数の`self`
    fn self_param(&self) -> Option<Rc<RefCell<Object>>> {
        let symbol_table = self.symbol_table.borrow();
        symbol_table
            .objs
            .iter()
            .find(|obj| obj.borrow().is_param())
            .filter(|obj| !self.is_static && obj.borrow().is_self())
            .cloned()
    }

    /// `&mut self`を受け取るメソッドか
    pub fn takes_mut_self(&self) -> bool {
        self.self_param()
            .is_some_and(|obj| matches!(obj.borrow().ty.get_type(), Type::Ptr(RefKind::Mut, _)))
    }

    /// `&`のない`self`を受け取るメソッドの場合は、その型。
    /// ILでは、`self`の値を1つ目の引数とする、インスタンスのない関数になる
    pub fn self_value(&self) -> Option<RRType> {
        self.self_param()
            .map(|obj| obj.borrow().ty.clone())
            .filter(|ty| !matches!(ty.get_type(), Type::Ptr(..)))
    }

    /// `self`の書き方。受け取らない場合は`None`
    fn receiver(&self) -> Option<&'static str> {
        if self.is_static {
            None
        } else if self.self_value().is_some() {
            Some("self")
        } else {
            Some(if self.takes_mut_self() {
                "&mut self"
            } else {
                "&self"
            })
        }
    }

    /// 同じ形で`self`を受け取るか
    pub fn has_same_receiver(&self, other: &Function) -> bool {
        self.receiver() == other.receiver()
    }

    /// 本体の値になる式。エラーを報告する場所に使う
    pub fn result_token(&self) -> &'a [Token] {
        self.statements.borrow().result_token()
    }

    /// エラーに表示する、関数の宣言
    pub fn describe(&self, generics: &[TypeParam], params: &[RRType], rettype: &RRType) -> String {
        let params =
            self.receiver()
                .map(str::to_string)
                .into_iter()
                .chain(
                    params
                        .iter()
                        .enumerate()
                        .map(|(i, ty)| match ty.get_type() {
                            Type::Vec(ty) if self.is_variadic && i + 1 == params.len() => {
                                format!("...{}", ty.get_type())
                            }
                            ty => ty.to_string(),
                        }),
                );
        let params = params.collect::<Vec<_>>().join(", ");
        let generics = generics
            .iter()
            .filter(|param| !is_assoc_name(&param.name))
            .map(|param| param.name.as_str())
            .collect::<Vec<_>>()
            .join(", ");
        let generics = if generics.is_empty() {
            generics
        } else {
            format!("<{generics}>")
        };
        let rettype = match rettype.get_type() {
            Type::Unit => String::new(),
            ty => format!(" -> {ty}"),
        };
        format!("fn {}{generics}({params}){rettype}", self.name)
    }

    /// 仮引数。`self`は含まない
    pub fn params(&self) -> Vec<Rc<RefCell<Object>>> {
        self.symbol_table
            .borrow()
            .objs
            .iter()
            .filter(|obj| obj.borrow().is_param() && !obj.borrow().is_self())
            .cloned()
            .collect()
    }
}

/// クロージャが参照する、外側の変数と、最初に参照している場所
#[derive(Clone, Debug, PartialEq)]
pub struct Capture<'a> {
    pub obj: Rc<RefCell<Object>>,
    pub token: &'a [Token],
}

#[derive(Clone, Debug, PartialEq)]
pub struct Closure<'a> {
    /// クロージャの本体。名前は、ILでのクラスの名前になる
    pub func: Function<'a>,
    pub captures: Vec<Capture<'a>>,
    /// クロージャの中で使える、型と関数の型引数。ILでは、クロージャのクラスの型引数になる
    pub generics: Vec<TypeParam>,
    pub token: &'a [Token],
    /// デリゲートの型。決まるまでは`Type::Closure`になる
    pub ty: RRType,
}

impl Closure<'_> {
    /// 作るたびに違いがないので、1つのデリゲートを使い回せるか
    pub fn is_shared(&self) -> bool {
        self.captures.is_empty()
    }

    /// `obj`を、クロージャの外側から参照しているか
    pub fn captures(&self, obj: &Object) -> bool {
        self.captures
            .iter()
            .any(|capture| capture.obj.borrow().capture_id == obj.capture_id)
    }

    /// ILで、クロージャのクラスのメンバーを指定する時に、`::`の前に書く名前
    pub fn to_il_owner(&self) -> String {
        let args = self
            .generics
            .iter()
            .map(|param| RRType::new(Type::Param(param.clone())))
            .collect::<Vec<_>>();
        format!(
            "{}'{}'{}",
            if args.is_empty() { "" } else { "class " },
            self.func.name,
            il_type_args(&args)
        )
    }

    /// ILで、クロージャのクラスのメンバーを指定する時の型。型引数は、クラスでの番号で表す
    pub fn to_declared(&self, ty: &RRType) -> RRType {
        ty.map_params(&|param| {
            let index = self.generics.iter().position(|other| other == param)?;
            Some(RRType::new(Type::Param(TypeParam {
                name: String::new(),
                index,
                is_method: false,
            })))
        })
    }
}

impl<'a> FindSymbol for [Function<'a>] {
    type Item = Function<'a>;

    fn find(&self, name: &str) -> Option<&Self::Item> {
        self.iter().find(|f| f.name == name)
    }
}

impl<'a> FindSymbol for [Rc<Function<'a>>] {
    type Item = Rc<Function<'a>>;

    fn find(&self, name: &str) -> Option<&Self::Item> {
        self.iter().find(|f| f.name == name)
    }
}
