//! 誤りのあるプログラムの、分かる部分の型を決める。エディタに型を表示するために使い、ILは生成しない
//!
//! `Program::is_tolerant`を設定して、構文解析から行う。誤りも報告されるが、1つの誤りが原因で、正しい部分にも
//! 報告されることがあるので、表示しない

use crate::analysis::object::expand_objects;
use crate::analysis::typing::infer::infer_tolerantly;
use crate::codegen::trait_item::within_function;
use crate::error::Place;
use crate::program::Program;
use crate::program::function::Function;
use crate::standard::is_std;

/// 標準ライブラリ以外の、全ての関数の型検査をする。`focused`がある場合は、その場所に名前がある関数だけにする
pub fn infer(program: &Program, focused: Option<&[Place]>) {
    let is_focused = |func: &Function| {
        focused.is_none_or(|focused| {
            Place::of(func.token).is_some_and(|place| focused.contains(&place))
        })
    };
    for func in program.functions() {
        if is_std(&func.path) || !func.has_body || !is_focused(&func) {
            continue;
        }
        within_function(program, &func, || {
            expand_objects(program, &func);
            infer_tolerantly(program, &func);
            program.declared.take();
            program.mismatches.take();
            program.growing_types.take();
            program.symbol_tables.take();
        });
    }
}
