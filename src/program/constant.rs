//! `const`で宣言した定数
//!
//! 定数は、仮引数のない関数として登録しているので、名前の探し方は関数と同じになる。
//! 値は、他の部分の型検査をする前に、`codegen/constant.rs`で計算する

use crate::program::Program;
use crate::program::callee::Callee;
use crate::program::function::{Function, FunctionId};
use crate::program::types::Type;
use std::rc::Rc;

/// 計算した定数の値
#[derive(Clone, Debug, PartialEq)]
pub enum ConstantValue {
    /// 整数、文字、`bool`、フィールドのない`enum`の値
    Integer(i128),
    Float(f64),
    String(String),
    /// 配列、タプル、構造体と、フィールドのある`enum`の値。中の値は、ILで計算する
    Aggregate,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Constant {
    pub name: String,
    pub ty: Type,
    pub value: ConstantValue,
    /// `ConstantValue::Aggregate`の場合に使う、新しい値を作る関数
    pub create: Callee,
    /// `ConstantValue::Aggregate`の場合に、参照だけをする場所で共有する値を入れる、ILのクラスの名前
    pub holder: String,
}

impl Constant {
    pub fn is_aggregate(&self) -> bool {
        self.value == ConstantValue::Aggregate
    }
}

impl<'a> Program<'a> {
    /// `func`が表す定数。値を計算できなかった場合は、エラーを報告しているので`None`になる
    pub fn constant(&self, func: &Function<'a>) -> Option<Rc<Constant>> {
        let constants = self.constants.borrow();
        constants.get(&FunctionId::new(func)).cloned().flatten()
    }
}
