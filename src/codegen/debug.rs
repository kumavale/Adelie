//! デバッグ情報。命令と、ソースの位置や変数との対応
//!
//! 命令を生成する時に、`Inst::Mark`で位置を記録しておく。ILの中での位置は、命令の大きさを足して求める。
//! ilasmもPDBを作れるが、一時的なディレクトリのパスが`.dll`に残るので、使わない

use crate::codegen::il::IlFunc;
use crate::codegen::inst::Inst;
use crate::program::Program;
use crate::program::object::Object;
use crate::source::SourceFile;
use crate::standard::is_std;
use crate::syntax::ast::{Node, NodeKind};
use crate::syntax::token::{Delimiter, Token, TokenKind};
use std::rc::Rc;

/// ソースの範囲。行と列は、エラーの表示と同じように、1から始まる文字数で数える
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Span {
    pub file: Rc<SourceFile>,
    pub begin: (usize, usize),
    pub end: (usize, usize),
}

impl Span {
    /// `first`から`last`までの範囲
    fn new(first: &Token, last: &Token) -> Option<Self> {
        let begin = (first.line, first.cur.start + 1);
        let end = match first.file.text.get(last.bytes.clone())?.rsplit_once('\n') {
            // 複数の行に書いた文字列
            Some((lines, last_line)) => (
                last.line + lines.matches('\n').count() + 1,
                last_line.chars().count() + 1,
            ),
            None => (last.line, last.cur.end + 1),
        };
        let file = Rc::clone(&first.file);
        (Rc::ptr_eq(&file, &last.file) && begin < end).then_some(Span { file, begin, end })
    }

    /// 実行している場所として表示する範囲
    fn of(node: &Node) -> Option<Self> {
        let first = node.token.first()?;
        Self::new(first, last_token(node)?).or_else(|| Self::new(first, first))
    }
}

/// 実行している場所として表示する範囲の、最後のトークン。中に文がある式では、本体の前までにする
fn last_token<'a>(node: &Node<'a>) -> Option<&'a Token> {
    match &node.kind {
        NodeKind::Semi { expr: value }
        | NodeKind::Let {
            init: Some(value), ..
        }
        | NodeKind::LetPattern { init: value, .. }
        | NodeKind::If { cond: value, .. }
        | NodeKind::While { cond: value, .. }
        | NodeKind::Match { expr: value, .. }
        | NodeKind::For { iter: value, .. } => last_token(value),
        NodeKind::Loop { .. } => node.token.first(),
        _ => node.token.last(),
    }
}

/// 中にある文が、それぞれの位置を持つ式か。それを生成した後は、`push_il_position`で、外側の文の位置に戻す
pub fn is_compound(node: &Node) -> bool {
    matches!(
        node.kind,
        NodeKind::If { .. }
            | NodeKind::Match { .. }
            | NodeKind::While { .. }
            | NodeKind::Loop { .. }
            | NodeKind::For { .. }
    )
}

/// 命令の間に置く、デバッグ情報のための印
#[derive(Clone, Debug)]
pub enum Mark {
    /// ここから次の`Position`までの命令は、この範囲のもの
    Position(Rc<Span>),
    /// 変数のスコープに入る
    Enter,
    Leave,
    /// 変数を使えるようになった
    Declare {
        name: String,
        index: usize,
    },
}

/// 標準ライブラリの中は、プログラムを書いた人には見えないので、デバッグ情報を付けない
fn push_il_mark(p: &Program, mark: Mark) {
    if !is_std(&p.current_mod.borrow()) {
        p.push_il(Inst::Mark(Box::new(mark)));
    }
}

/// 文などの位置。標準ライブラリの場合は`None`になる
pub fn span_of(p: &Program, node: &Node) -> Option<Span> {
    (!is_std(&p.current_mod.borrow()))
        .then(|| Span::of(node))
        .flatten()
}

/// 分岐やクロージャの本体の位置。ブロックの場合は、中の文がそれぞれの位置を持つので、`None`になる
pub fn body_span(p: &Program, body: &Node) -> Option<Span> {
    match body.kind {
        NodeKind::Block { .. } => None,
        _ => span_of(p, body),
    }
}

/// `generate`で生成する命令の位置を、`span`にする。`None`の場合は、外側の文の位置のままにする
pub fn at_span<T>(p: &Program, span: Option<Span>, generate: impl FnOnce() -> T) -> T {
    let Some(span) = span else {
        return generate();
    };
    let outer = p.position.replace(Some(Rc::new(span)));
    push_il_position(p);
    let result = generate();
    p.position.replace(outer);
    result
}

/// この後の命令の位置を、`at_span`で指定した位置に戻す。別の位置の命令を生成した後で使う
pub fn push_il_position(p: &Program) {
    if let Some(span) = &*p.position.borrow() {
        push_il_mark(p, Mark::Position(Rc::clone(span)));
    }
}

/// ブロックの最後に実行する、値の後始末などの位置を、`}`の位置にする
pub fn push_il_block_end(p: &Program, token: &[Token]) {
    let [first, .., last] = token else {
        return;
    };
    // 構文を置き換えて作ったブロックには、`}`がない
    if first.kind == TokenKind::OpenDelim(Delimiter::Brace)
        && last.kind == TokenKind::CloseDelim(Delimiter::Brace)
        && let Some(span) = Span::new(last, last)
    {
        push_il_mark(p, Mark::Position(Rc::new(span)));
    }
}

pub fn push_il_enter_scope(p: &Program) {
    push_il_mark(p, Mark::Enter);
}

pub fn push_il_leave_scope(p: &Program) {
    push_il_mark(p, Mark::Leave);
}

/// 変数を使えるようになった後の処理。仮引数の名前は、`.dll`に書かれている
pub fn push_il_declared(p: &Program, obj: &Object) {
    if !obj.is_param() && !obj.is_ignored() && !obj.is_operand() {
        push_il_mark(
            p,
            Mark::Declare {
                name: obj.name.clone(),
                index: obj.offset,
            },
        );
    }
}

/// 変数を使える範囲
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LocalScope {
    pub begin: usize,
    pub end: usize,
    /// 名前と番号
    pub variables: Vec<(String, usize)>,
}

/// 1つの関数のデバッグ情報。位置は、関数の先頭からのバイト数
#[derive(Clone, Debug, Default)]
pub struct FuncDebug {
    pub size: usize,
    /// それぞれの範囲の命令が始まる位置
    pub points: Vec<(usize, Rc<Span>)>,
    /// 外側にあるものから順に並べる
    pub scopes: Vec<LocalScope>,
}

impl FuncDebug {
    pub fn new(func: &IlFunc) -> Self {
        let mut debug = FuncDebug::default();
        // それぞれのブロックで始まった、`scopes`の番号
        let mut blocks: Vec<Vec<usize>> = vec![vec![]];
        for inst in &func.insts {
            let offset = debug.size;
            debug.size += inst.size();
            let Inst::Mark(mark) = inst else {
                continue;
            };
            match &**mark {
                Mark::Position(span) => debug.push_point(offset, span),
                Mark::Enter => blocks.push(vec![]),
                Mark::Leave => {
                    let ended = blocks.pop().unwrap_or_default();
                    ended.iter().for_each(|i| debug.scopes[*i].end = offset);
                }
                Mark::Declare { name, index } => {
                    let variable = (name.clone(), *index);
                    let Some(block) = blocks.last_mut() else {
                        continue;
                    };
                    match block.last().map(|i| &mut debug.scopes[*i]) {
                        Some(scope) if scope.begin == offset => scope.variables.push(variable),
                        _ => {
                            block.push(debug.scopes.len());
                            debug.scopes.push(LocalScope {
                                begin: offset,
                                end: usize::MAX,
                                variables: vec![variable],
                            });
                        }
                    }
                }
            }
        }
        // `IlFunc::write`が、最後に`ret`を書く
        debug.size += Inst::Ret.size();
        let size = debug.size;
        for scope in &mut debug.scopes {
            scope.end = scope.end.min(size);
        }
        debug.scopes.retain(|scope| scope.begin < scope.end);
        // 最初の文の前にある準備の命令も、最初の文に含める
        if let Some((offset, _)) = debug.points.first_mut() {
            *offset = 0;
        }
        debug
    }

    fn push_point(&mut self, offset: usize, span: &Rc<Span>) {
        // 命令のない範囲は取り除く
        self.points.pop_if(|(last, _)| *last == offset);
        if self.points.last().is_none_or(|(_, last)| last != span) {
            self.points.push((offset, Rc::clone(span)));
        }
    }
}

impl Inst {
    /// ilasmが出力する命令の大きさ
    fn size(&self) -> usize {
        match self {
            Inst::Label(_)
            | Inst::Mark(_)
            | Inst::Try
            | Inst::Fault
            | Inst::Catch(_)
            | Inst::EndTry => 0,
            Inst::Ceq | Inst::Cgt | Inst::CgtUn | Inst::Clt | Inst::CltUn => 2,
            Inst::Ldarg(_)
            | Inst::Ldarga(_)
            | Inst::Ldloc(_)
            | Inst::Ldloca(_)
            | Inst::Starg(_)
            | Inst::Stloc(_) => 4,
            Inst::Initobj(_) | Inst::Constrained(_) | Inst::Ldftn(_) => 6,
            Inst::LdcI4(0..=8) => 1,
            Inst::LdcI4(_)
            | Inst::LdcR4(_)
            | Inst::Ldstr(_)
            | Inst::Ldobj(_)
            | Inst::Stobj(_)
            | Inst::Box(_)
            | Inst::UnboxAny(_)
            | Inst::Isinst(_)
            | Inst::Ldelem(_)
            | Inst::Ldelema(_)
            | Inst::Newarr(_)
            | Inst::Stelem(_)
            | Inst::Ldfld(_)
            | Inst::Ldflda(_)
            | Inst::Ldsfld(_)
            | Inst::Ldsflda(_)
            | Inst::Stsfld(_)
            | Inst::Stfld(_)
            | Inst::Call(_)
            | Inst::Callvirt(_)
            | Inst::Newobj(_) => 5,
            Inst::LdcI8(_) | Inst::LdcR8(_) => 9,
            inst if inst.target().is_some() => 5,
            // 残りは、オペランドのない命令
            _ => 1,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::il::IlFuncKind;
    use crate::error::Errors;
    use crate::source;
    use std::cell::RefCell;

    /// `text`の全体の範囲
    fn span(text: &str) -> Span {
        let errors = Rc::new(RefCell::new(Errors::new()));
        let source = source::tokenize("main.ad".to_string(), text.to_string(), &errors);
        let [first, .., last, _] = &source.tokens[..] else {
            panic!("トークンが足りない");
        };
        Span::new(first, last).unwrap()
    }

    #[test]
    fn spans() {
        let range = |text| (span(text).begin, span(text).end);
        assert_eq!(range("f(x)"), ((1, 1), (1, 5)));
        assert_eq!(range("\n  \"あ\" + f(\n)"), ((2, 3), (3, 2)));
        assert_eq!(range("\tx + \"a\nbc\nd\""), ((1, 2), (3, 3)));
    }

    #[test]
    fn points_and_scopes() {
        let [first, second] = ["a + b", "\nc + d"].map(|text| Rc::new(span(text)));
        let mark = |mark| Inst::Mark(Box::new(mark));
        let declare = |name: &str, index| {
            mark(Mark::Declare {
                name: name.to_string(),
                index,
            })
        };
        let insts = vec![
            // 最初の文の前の命令は、最初の文に含める
            Inst::Nop,
            mark(Mark::Enter),
            mark(Mark::Position(Rc::clone(&first))),
            Inst::LdcI4(1),
            Inst::Stloc("0".to_string()),
            declare("x", 0),
            mark(Mark::Enter),
            // 命令のない範囲と、直前と同じ範囲は含めない
            mark(Mark::Position(Rc::clone(&second))),
            mark(Mark::Position(Rc::clone(&first))),
            Inst::LdcI4(100),
            Inst::Label("IL_label".to_string()),
            declare("y", 1),
            declare("z", 2),
            mark(Mark::Position(Rc::clone(&second))),
            Inst::Pop,
            mark(Mark::Leave),
            // 使える命令のない変数は含めない
            declare("unused", 3),
            mark(Mark::Leave),
        ];
        let debug = FuncDebug::new(&IlFunc {
            name: "f".to_string(),
            kind: IlFuncKind::Normal,
            is_static: true,
            is_entrypoint: false,
            is_sta_thread: false,
            is_inline: false,
            generics: vec![],
            rettype: "void".to_string(),
            params: vec![],
            locals: vec![],
            insts,
            slots: vec![],
        });
        assert_eq!(debug.size, 13);
        assert_eq!(debug.points, [(0, first), (11, second)]);
        let scope = |begin, end, variables: &[(&str, usize)]| LocalScope {
            begin,
            end,
            variables: (variables.iter())
                .map(|(name, index)| (name.to_string(), *index))
                .collect(),
        };
        assert_eq!(
            debug.scopes,
            [
                scope(6, 12, &[("x", 0)]),
                scope(11, 12, &[("y", 1), ("z", 2)])
            ]
        );
    }
}
