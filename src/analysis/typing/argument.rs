//! 引数の名前と、省略した引数

use crate::analysis::typing::declare_temporary;
use crate::error::{
    ArgCount, Code, Fix, Help, Location, Result, list, report_error, wrong_arg_count,
};
use crate::program::Program;
use crate::program::argument::ArrangeError;
use crate::program::callee::{Callee, DELEGATE_METHOD, Variadic};
use crate::program::object::SymbolTable;
use crate::program::resolve::suggest::similar_name;
use crate::syntax::ast::{Args, FieldName};
use crate::syntax::token::Token;
use crate::utils::similar;
use std::cell::RefCell;

/// オーバーロードのない関数`callee`に、`args`を渡せるように、仮引数に対応させる。できない場合は、エラーを報告する。
/// 可変長引数がある場合は、要素を並べて渡すものを`expanded`とする
pub(super) fn arrange_only(
    token: &[Token],
    p: &Program,
    name: &str,
    callee: &Callee,
    expanded: Option<&Callee>,
    args: &Args,
) -> Result<Callee> {
    let arrange = |callee: &Callee| callee.clone().arrange(args.values.len(), &args.names);
    let error = match expanded.map(arrange) {
        Some(Ok(callee)) => return Ok(callee),
        error => error.and_then(|error| error.err()),
    };
    let packed_error = match arrange(callee) {
        Ok(callee) => return Ok(callee),
        Err(e) => e,
    };
    // `f(values: v)`のように、可変長引数の名前を書いた場合は、要素を並べて渡すものではない
    let (callee, error) = match (expanded, error) {
        (Some(expanded), Some(error)) if !matches!(error, ArrangeError::Duplicated(_)) => {
            (expanded, error)
        }
        _ => (callee, packed_error),
    };
    report(p, p.at(token), name, callee, args, error);
    Err(())
}

fn report(
    p: &Program,
    at: Location,
    name: &str,
    callee: &Callee,
    args: &Args,
    error: ArrangeError,
) {
    let argc = args.values.len();
    let is_variadic = callee.variadic != Variadic::No;
    let count = callee.params.len() - usize::from(is_variadic);
    let required = callee.required();
    match error {
        ArrangeError::TooMany if required < count => {
            wrong_arg_count(at, ArgCount::AtMost(count), argc)
        }
        ArrangeError::TooMany => wrong_arg_count(at, ArgCount::Exactly(count), argc),
        ArrangeError::Missing(indexes) => {
            let names = indexes.iter().map(|index| callee.param_name(*index));
            match names.collect::<Option<Vec<_>>>() {
                Some(names) if !args.names.is_empty() || required < count => {
                    let (plural, verb) = if names.len() == 1 {
                        ("", "is")
                    } else {
                        ("s", "are")
                    };
                    let names = list(&names, "and");
                    report_error(
                        at,
                        Code::WrongNamedArgs,
                        &format!("the argument{plural} {names} {verb} missing"),
                    );
                }
                _ if is_variadic || required < count => {
                    wrong_arg_count(at, ArgCount::AtLeast(required), argc);
                }
                _ => wrong_arg_count(at, ArgCount::Exactly(count), argc),
            }
        }
        ArrangeError::Unnamed => report_names(p, name, args),
        ArrangeError::Unknown(index) => {
            report_unknown_name(p, name, &args.names[index], &[callee]);
        }
        ArrangeError::Duplicated(index) => {
            let written = &args.names[index];
            let at = p.at(written.token);
            let message = format!("the argument `{}` is passed more than once", written.name);
            report_error(at, Code::WrongNamedArgs, &message);
            let positional = argc - args.names.len();
            let position = (0..positional.min(callee.params.len()))
                .find(|index| callee.param_name(*index) == Some(&written.name));
            if let Some(position) = position {
                at.help(&format!(
                    "argument {} is also passed to it, because arguments without names are passed in order",
                    position + 1
                ));
            }
        }
    }
}

/// 仮引数の名前を指定できない関数`name`の引数に、名前を書いたことを報告する
pub(super) fn report_names(p: &Program, name: &str, args: &Args) {
    if let Some(written) = args.names.first() {
        let at = p.at(written.token);
        let callee = if name == DELEGATE_METHOD {
            "a value of a function type".to_string()
        } else {
            format!("`{name}`")
        };
        report_error(
            at,
            Code::WrongNamedArgs,
            &format!("the arguments of {callee} cannot have names"),
        );
        let message = format!("remove `{}:`", written.name);
        at.suggest(Help::new(message, Fix::Replace(String::new())));
    }
}

/// `written`という名前の仮引数が、`candidates`のどれにもないことを報告する
pub(super) fn report_unknown_name(
    p: &Program,
    name: &str,
    written: &FieldName,
    candidates: &[&Callee],
) {
    let at = p.at(written.token);
    report_error(
        at,
        Code::WrongNamedArgs,
        &format!("`{name}` has no parameter named `{}`", written.name),
    );
    let mut names = vec![];
    let decls = candidates.iter().flat_map(|callee| callee.decls.iter());
    for name in decls.filter_map(|decl| decl.name.as_ref()) {
        if !names.contains(&name) {
            names.push(name);
        }
    }
    if let Some(similar) = similar(&written.name, names.iter().copied()).first() {
        at.suggest(similar_name(&written.name, similar));
    } else if let [name] = &names[..] {
        at.suggest(Help::new(
            format!("the name of its parameter is `{name}`"),
            Fix::rename(&written.name, *name),
        ));
    } else if !names.is_empty() {
        at.help(&format!(
            "the names of its parameters are {}",
            list(&names, "and")
        ));
    }
}

/// 仮引数と違う順番に書いた引数の値を入れる、一時的な変数を宣言する
pub(super) fn declare_arguments(st: &RefCell<SymbolTable>, callee: &mut Callee) {
    let Some(arrangement) = &mut callee.arrangement else {
        return;
    };
    if arrangement.is_sorted() {
        return;
    }
    let targets = (0..).map_while(|i| arrangement.target(i));
    let declare = |index: usize| {
        // `$`は名前に使えないので、変数の名前と同じにならない
        let name = format!("argument${}", crate::seq!());
        declare_temporary(st, name.clone(), &callee.params[index]);
        name
    };
    arrangement.temporaries = targets.map(declare).collect();
}
