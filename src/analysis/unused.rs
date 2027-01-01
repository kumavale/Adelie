//! 使っていない変数を調べる

use crate::error::{Code, Fix, Help, report_error};
use crate::program::Program;
use crate::program::object::Object;
use crate::syntax::token::Token;
use std::cell::RefCell;
use std::rc::Rc;

/// `let`、`for`、`match`などで、名前を付けた変数
#[derive(Debug)]
pub struct NamedVariable<'a> {
    pub obj: Rc<RefCell<Object>>,
    /// 変数の名前
    pub token: &'a [Token],
    /// フィールドの名前を省略したパターンの変数か
    pub is_field_shorthand: bool,
}

/// 値を1回も使わない変数をエラーにする。代入するだけの変数も含む。
/// 他のエラーを直すと使うようになることもあるので、他のエラーがない場合だけ調べる
pub fn check_unused(p: &Program) {
    for variable in &p.variables {
        let obj = variable.obj.borrow();
        if obj.reads > 0 {
            continue;
        }
        let name = &obj.name;
        let at = p.at(variable.token);
        report_error(
            at,
            Code::UnusedVariable,
            &format!("the value of the variable `{name}` is never used"),
        );
        let (message, new) = if variable.is_field_shorthand {
            let message = format!("write `{name}: _` to ignore the field");
            (message, format!("{name}: _"))
        } else {
            let message = format!("rename it to `_{name}` if this is intentional");
            (message, format!("_{name}"))
        };
        at.suggest(Help::new(message, Fix::rename(name, new)));
    }
}
