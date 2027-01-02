//! 文字列の連結

use crate::codegen::inst::{IlMethod, Inst};
use crate::program::Program;

/// 配列を作らずに、1回で連結できる文字列の数
pub(super) const MAX_CONCAT: usize = 4;

/// コンパイルする時に連結する、文字列リテラルの長さの上限。長い定数を何度も連結するプログラムで、出力を大きくしすぎない
const MAX_LITERAL_LEN: usize = 4096;

/// 文字列か、配列の要素を連結する関数
pub(super) fn concat_fn(params: &[&str]) -> IlMethod {
    IlMethod::new("string", "[System.Runtime]System.String", "Concat", params)
}

/// スタックにある、`count`個の文字列を連結する
pub(super) fn push_il_concat(p: &Program, count: usize) {
    p.push_il(Inst::Call(concat_fn(&vec!["string"; count])));
}

/// 直前の命令で文字列を連結していた場合は、`others`個の文字列と一緒に連結できるように、連結する前に戻す。
/// スタックにある、連結する文字列の数を返す
pub(super) fn split_concat(p: &Program, others: usize) -> usize {
    let mut count = 1;
    p.remove_il(1, |insts| {
        if let [Inst::Call(method)] = insts
            && (2..=MAX_CONCAT.saturating_sub(others)).contains(&method.params.len())
            && *method == concat_fn(&vec!["string"; method.params.len()])
        {
            count = method.params.len();
        }
        count > 1
    });
    count
}

/// 最後に積んだ2つの文字列が、どちらもリテラルの場合は、1つのリテラルにする
pub(super) fn join_literals(p: &Program) -> bool {
    let mut joined = None;
    p.remove_il(2, |insts| {
        if let [Inst::Ldstr(l), Inst::Ldstr(r)] = insts
            && l.len() + r.len() <= MAX_LITERAL_LEN
        {
            joined = Some(format!("{l}{r}"));
        }
        joined.is_some()
    });
    let is_joined = joined.is_some();
    p.push_il_insts(&joined.map(Inst::Ldstr).into_iter().collect::<Vec<_>>());
    is_joined
}
