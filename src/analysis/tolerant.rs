//! 誤りのあるプログラムの、分かる部分の型を決める。エディタに型を表示するために使い、ILは生成しない
//!
//! `Program::is_tolerant`を設定して、構文解析から行う。誤りも報告されるが、1つの誤りが原因で、正しい部分にも
//! 報告されることがあるので、表示しない

use crate::analysis::object::expand_objects;
use crate::analysis::typing::infer::infer_tolerantly;
use crate::codegen::trait_item::within_function;
use crate::program::Program;
use crate::standard::is_std;

/// 標準ライブラリ以外の、全ての関数の型検査をする
pub fn infer_all(program: &Program) {
    for func in program.functions() {
        if is_std(&func.path) || !func.has_body {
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
