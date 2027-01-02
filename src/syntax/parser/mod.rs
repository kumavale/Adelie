//! 構文解析
//!
//! 文法は、`docs/src/syntax/grammar.md`に書いてある。`syntax/grammar`のテストで、構文解析と同じであることを確認する

mod alias;
mod assign;
pub mod attribute;
mod condition;
mod constant;
mod control;
mod expr;
mod format;
mod function;
mod generics;
mod item;
mod names;
mod other_language;
mod pattern;
mod register;
mod scope;
mod statement;
mod test;
mod traits;
mod types;

use crate::analysis::unused::NamedVariable;
use crate::codegen::constant::evaluate_constants;
use crate::embed::Embedder;
use crate::error::{
    Code, Errors, FatalError, Fix, Help, Location, Place, expected, expected_token, report_error,
};
use crate::package::layout::Layout;
use crate::package::manifest::is_library_main;
use crate::package::workspace::Workspace;
use crate::program::Program;
use crate::program::assoc::AssocType;
use crate::program::class::Impl;
use crate::program::dll::Dll;
use crate::program::function::{Capture, Function};
use crate::program::names::{Focus, Names};
use crate::program::namespace::{Import, Visibility};
use crate::program::object::{Object, ignored_name};
use crate::program::resolve::named_type::NamedType;
use crate::program::traits::TraitImpl;
use crate::program::types::{ArrayLen, RRType, Type, TypeParam};
use crate::source::Source;
use crate::standard::STD_MODULE;
use crate::syntax::ast::{Node, NodeKind, Path};
use crate::syntax::builder::new_block_node;
use crate::syntax::item::{Item, Module};
use crate::syntax::keyword::Keyword;
#[cfg(test)]
pub use crate::syntax::parser::format::check_format;
use crate::syntax::parser::scope::{ItemBlock, OuterName};
use crate::syntax::token::{Delimiter, LiteralKind, Token, TokenKind};
use crate::testing::TestFn;
use std::cell::RefCell;
use std::collections::HashSet;
use std::path::PathBuf;
use std::rc::Rc;

/// 式、ブロック、型、パターン、モジュールなどを、入れ子にできる深さ。
/// 構文木は再帰で処理するので、制限しないと、スタックがあふれて異常終了する
pub const MAX_DEPTH: usize = 500;

/// 関数の仮引数と、`enum`の1つの値が持つフィールドの数の上限。.NETでは、8,000個くらいより多いと実行できない
const MAX_PARAMS: usize = 1000;

/// 配列か`Vec`のパターンに書ける、要素の数の上限
const MAX_LIST_PATTERN: usize = 1000;

/// 最初のファイルに、`main`関数が必要か
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MainFunction {
    Required,
    /// 最初のファイルが`lib.ad`の場合は、なくてもよい
    RequiredInProgram,
    Optional,
}

/// `extern`の中で宣言した、別のクラスを継承しているクラス
#[derive(Debug)]
struct DerivedClass<'a> {
    ty: Type,
    base: RRType,
    name: &'a [Token],
}

#[derive(Debug)]
pub struct Parser<'a> {
    source: &'a Source, // 解析中のファイル
    layout: &'a Layout, // 解析中のプログラムかライブラリ
    std_source: &'a Source,
    libraries: Option<Libraries<'a>>,
    main: MainFunction,
    is_tolerant: bool, // `Program::is_tolerant`
    /// `Program::names`
    names: Option<Names>,
    /// `Names::focused`と`Names::calls`に記録する位置
    focus: Option<Focus>,
    /// `let`などの変数の名前を解析しているか
    is_declaring: bool,
    /// 宣言した全ての型引数の、名前と場所。`names`に記録する場合だけ使う
    type_param_places: Vec<(String, Place)>,
    tokens: &'a [Token],
    idx: usize,
    errors: Rc<RefCell<Errors>>,
    functions: Vec<FunctionScope<'a>>, // 解析中の関数。クロージャの場合は、外側の関数の後ろに入れる
    outer_names: HashSet<String>, // 関数の中の関数を解析している場合は、外側の関数の、変数と型引数の名前
    local_items: Vec<(Vec<String>, Item<'a>)>, // 関数の中に書いた項目と、書いたブロック
    item_blocks: Vec<ItemBlock>, // 解析中の、項目があるブロック。関数の中の項目の、外側のものは含まない
    used_outer_names: Vec<OuterName<'a>>,
    /// リテラルではない、配列の長さを計算する定数。全てのファイルを解析した後で計算する
    array_lens: Vec<(ArrayLen, Rc<Function<'a>>)>,
    /// エントリーポイントの`main`に書いた、戻り値の型
    main_rettype: &'a [Token],
    /// `adelie test`では、見つけたテスト。それ以外では、テストをプログラムに含めないので`None`になる
    tests: Option<Vec<TestFn>>,
    current_impl: Option<Impl<'a>>,
    current_class: Vec<String>,
    current_mod: Vec<String>, // `extern`の中の場合は`FOREIGN_MODULE`、`use`か関数があるブロックの中の場合は`block_name`を含む
    variables: Vec<NamedVariable<'a>>,
    loops: Vec<Loop<'a>>,    // 解析中のループ。クロージャの外側のものは含まない
    allow_struct_expr: bool, // `if`などの条件では、`{`が本体の始まりになる
    allow_placeholder: bool, // 型の一部を、`_`で省略できるか
    is_foreign: bool,
    is_derived: bool, // `#[derive(..)]`から作ったソースか
    foreign_reference: Option<Dll>,
    named_types: Vec<NamedType<'a>>,
    /// トレイトの型引数の、既定の型の中で使った型。トレイトの名前を調べる前に、置き換えておく
    default_types: Vec<NamedType<'a>>,
    type_params: Vec<TypeParam>, // 解析中の場所で使える型引数。型のもの、関数のものの順番になる
    assoc_types: Vec<AssocType<'a>>, // 解析中の関数か、`impl`の関数以外の部分に書いた、`I::Item`
    structs: Vec<(Type, &'a [Token])>, // 定義した構造体と、その名前
    derived_classes: Vec<DerivedClass<'a>>,
    uppercase_variables: Vec<(Path, &'a [Token])>, // 大文字で始まる変数
    generic_impls: Vec<(RRType, Vec<TypeParam>, &'a [Token])>, // 型引数を宣言した`impl`の対象の型と、その型引数
    imports: Vec<Import<'a>>,
    links: Vec<Link<'a>>,
    packages: Vec<PathBuf>,              // パッケージに入っている`.dll`
    impls: Vec<(Impl<'a>, &'a [Token])>, // `impl`から対象の型までのトークンとの組
    extensions: Vec<Impl<'a>>,           // 言語に組み込まれている型の`impl`
    trait_impls: Vec<Rc<TraitImpl<'a>>>,
    parsed_block: Option<ParsedBlock<'a>>,
    embedder: Embedder,
    depth: usize,  // 解析中の構文の、入れ子の深さ
    height: usize, // `depth`と同じ深さで、既に解析した構文の、構文木の高さ
}

/// 解析中の関数かクロージャ
#[derive(Debug)]
struct FunctionScope<'a> {
    func: Function<'a>,
    /// 本体の先頭に追加する文
    prologue: Vec<Node<'a>>,
    /// クロージャが参照する、外側の変数
    captures: Vec<Capture<'a>>,
}

/// 既に解析した、式の先頭にあるブロック
#[derive(Debug)]
struct ParsedBlock<'a> {
    node: Node<'a>,
    /// ブロックの次のトークン
    end: usize,
    /// 構文木の高さ
    height: usize,
}

/// `#[link(name="...")] extern { .. }`
#[derive(Debug)]
pub struct Link<'a> {
    pub name: String,
    /// これを書いたプログラムかライブラリ
    layout: &'a Layout,
    pub public_key_token: Option<[u8; 8]>,
    /// `{ .. }`の中が空の場合は、dllに入っている型を使うために書かれている
    is_empty: bool,
    token: &'a [Token],
}

impl Link<'_> {
    /// `.dll`のパス。.NETのアセンブリの場合は、そのファイルはない
    pub fn path(&self) -> PathBuf {
        PathBuf::from(format!("{}{}", self.layout.dir(), self.name))
    }
}

/// `adelie.toml`に書いたライブラリ。`sources`は、`Workspace::libraries`と同じ順番に並ぶ
#[derive(Clone, Copy, Debug)]
struct Libraries<'a> {
    workspace: &'a Workspace,
    sources: &'a [Source],
}

/// 解析中のループ
#[derive(Debug)]
struct Loop<'a> {
    loop_seq: usize,
    label: Option<&'a str>,
    /// `break`で値を返せる、`loop { .. }`か
    is_endless: bool,
    has_break: bool,
    /// ループの条件を解析しているか
    is_condition: bool,
    /// `break`で返す値を入れる変数
    result: Option<Rc<RefCell<Object>>>,
    /// 値を書いていない`break`
    plain_break: Option<&'a [Token]>,
}

/// ループを区別する番号。`seq!`は、書いた場所ごとに別々に数えるので、他の場所には書かない
fn next_loop_seq() -> usize {
    crate::seq!()
}

impl<'a> Loop<'a> {
    fn new(loop_seq: usize, label: Option<&'a str>) -> Self {
        Loop {
            loop_seq,
            label,
            is_endless: false,
            has_break: false,
            is_condition: false,
            result: None,
            plain_break: None,
        }
    }
}

impl<'a> Parser<'a> {
    /// `source`は、`layout`の最初のファイル
    pub fn new(
        layout: &'a Layout,
        source: &'a Source,
        std_source: &'a Source,
        errors: Rc<RefCell<Errors>>,
    ) -> Self {
        Parser {
            source,
            layout,
            std_source,
            libraries: None,
            main: MainFunction::Required,
            is_tolerant: false,
            names: None,
            focus: None,
            is_declaring: false,
            type_param_places: vec![],
            tokens: &source.tokens,
            idx: 0,
            errors,
            functions: vec![],
            outer_names: HashSet::new(),
            local_items: vec![],
            item_blocks: vec![],
            used_outer_names: vec![],
            array_lens: vec![],
            main_rettype: &[],
            tests: None,
            current_impl: None,
            current_class: vec![],
            current_mod: vec![],
            variables: vec![],
            loops: vec![],
            allow_struct_expr: true,
            allow_placeholder: false,
            is_foreign: false,
            is_derived: false,
            foreign_reference: None,
            named_types: vec![],
            default_types: vec![],
            type_params: vec![],
            assoc_types: vec![],
            structs: vec![],
            derived_classes: vec![],
            uppercase_variables: vec![],
            generic_impls: vec![],
            imports: vec![],
            links: vec![],
            packages: vec![],
            impls: vec![],
            extensions: vec![],
            trait_impls: vec![],
            parsed_block: None,
            embedder: Embedder::new(layout),
            depth: 0,
            height: 0,
        }
    }

    /// パッケージに入っている`.dll`の型を、使えるようにする
    pub fn use_packages(&mut self, dlls: Vec<PathBuf>) {
        self.packages = dlls;
    }

    /// `adelie.toml`に書いたライブラリを、使えるようにする
    pub fn use_libraries(&mut self, workspace: &'a Workspace, sources: &'a [Source]) {
        self.libraries = Some(Libraries { workspace, sources });
    }

    /// `#[test]`の付いたものも、プログラムに含める
    pub fn include_tests(&mut self) {
        self.tests = Some(vec![]);
    }

    pub fn set_main(&mut self, main: MainFunction) {
        self.main = main;
    }

    /// プログラムに書いた名前が指すものを、`Program::names`に記録する
    pub fn record_names(&mut self) {
        self.names = Some(Names::default());
    }

    /// `focus`の位置にあるものも記録する
    pub fn set_focus(&mut self, focus: &Focus) {
        self.focus = Some(focus.clone());
    }

    /// 誤りがあっても、`Program::is_tolerant`で説明しているように、調べ続ける
    pub fn set_tolerant(&mut self) {
        self.is_tolerant = true;
    }

    /// 式の中の式のように、入れ子になる構文を解析する。再帰する時は、必ずこれを使う
    fn nested<T>(&mut self, parse: impl FnOnce(&mut Self) -> T) -> T {
        let outer_height = std::mem::take(&mut self.height);
        self.depth += 1;
        self.check_depth();
        let result = parse(self);
        self.depth -= 1;
        self.height = outer_height.max(self.height + 1);
        result
    }

    /// `a + b + c`のように、既に解析した式を含む式を作る。再帰はしなくても、構文木は高くなる
    fn grow(&mut self) {
        self.height += 1;
        self.check_depth();
    }

    fn check_depth(&self) {
        if self.depth + self.height > MAX_DEPTH {
            report_error(
                self.here(),
                Code::LimitExceeded,
                "the code is nested too deeply",
            );
            self.here().help(&format!(
                "split it into variables or functions, as the limit is {MAX_DEPTH} levels"
            ));
            FatalError.raise();
        }
    }

    /// `begin`から始まる仮引数やフィールドの数を調べる。`owner`と`params`は、エラーに表示する名前
    fn check_param_count(&self, begin: usize, count: usize, owner: &str, params: &str) {
        if count > MAX_PARAMS {
            report_error(
                self.at(begin..self.idx),
                Code::LimitExceeded,
                &format!("{owner} can have at most {MAX_PARAMS} {params}, but this has {count}"),
            );
        }
    }

    /// 構文解析だけを行う。名前や型は調べない
    #[cfg(test)]
    pub fn check_syntax(&mut self) -> Vec<Item<'a>> {
        self.current_class.push("test".to_string());
        let items = self.parse_items();
        // 閉じていない括弧は字句解析の後に調べるので、最後まで読めば、項目だけが並んでいる
        assert!(self.is_eof() || self.errors.borrow().any_deny());
        items
    }

    /// `name`は、出力するアセンブリの名前
    pub fn gen_ast(&mut self, name: &str) -> Program<'a> {
        let mut program = Program::new(name, Rc::clone(&self.errors));
        program.is_library = is_library_main(&self.layout.main);
        program.is_tolerant = self.is_tolerant;
        program.packages = std::mem::take(&mut self.packages);
        self.current_class.push(program.name.to_string());
        let items = self.parse_items();
        self.register_items(&mut program, items);
        // 同じ`impl`がライブラリにもあれば、プログラムの方に報告する
        let own_impls = std::mem::take(&mut self.trait_impls);
        self.parse_libraries(&mut program);
        self.trait_impls.extend(own_impls);
        program.references = std::mem::take(&mut self.links);
        self.check_links(&program);
        // .NETの型が1つも見つからないことによる、関係のないエラーを報告しない
        if program.linked().is_err() {
            return program;
        }
        let named_types = self.take_named_types();
        let std_traits = self.parse_std(&mut program);
        program.names = self.names.take().map(RefCell::new);
        for (scope, item) in std::mem::take(&mut self.local_items) {
            program.within_module(&scope, |program| self.register_items(program, vec![item]));
        }
        for import in std::mem::take(&mut self.imports) {
            program.push_import(import);
        }
        self.check_library_names(&program);
        program.check_imports();
        self.check_outer_names(&program);
        self.register_impls(&mut program);
        // 関連型を継承するために、継承元のトレイトの名前だけを、先に調べる
        let is_supertrait = |named_type: &&NamedType| {
            let mut supertraits = program.traits.iter().flat_map(|tr| &tr.supertraits);
            named_type.implementor.is_some()
                && supertraits.any(|(ty, _)| ty.is_same(&named_type.ty))
        };
        let (supertraits, others): (Vec<_>, Vec<_>) = named_types
            .iter()
            .chain(&std_traits)
            .partition(is_supertrait);
        (supertraits.iter()).for_each(|named_type| program.resolve_type(named_type));
        program.inherit_assoc_types();
        (others.iter()).for_each(|named_type| program.resolve_type(named_type));
        self.check_inheritance();
        program.check_aliases();
        program.complete_bounds();
        let has_assoc_types = program.resolve_implied_assoc_types();
        program.implement_dyn_traits();
        self.check_impls();
        program.check_extensions();
        self.check_variable_names(&program);
        self.check_recursive_structs(&program);
        // 型の誤りがあると、値を計算できない
        if has_assoc_types && !self.errors.borrow().any_deny() {
            evaluate_constants(&program, &std::mem::take(&mut self.array_lens));
        }
        program.check_traits(false);
        program.tests = self.tests.take();
        self.check_main(&program);
        program.variables = std::mem::take(&mut self.variables);
        program.resource = self.embedder.finish();
        program
    }

    /// 標準ライブラリを、`STD_MODULE`という名前のモジュールとして登録する。
    /// `Program::complete_bounds`で、すぐに必要になる、条件などに書いたトレイトの名前を返す
    fn parse_std(&mut self, program: &mut Program<'a>) -> Vec<NamedType<'a>> {
        let own_impls = std::mem::take(&mut self.trait_impls);
        self.current_mod.push(STD_MODULE.to_string());
        let items = self.parse_source(self.std_source);
        self.current_mod.pop();
        let module = Module {
            name: STD_MODULE.to_string(),
            items,
            declared_at: Some(self.std_source.start()),
        };
        self.register_mod(program, module, Visibility::PUBLIC, false);
        program.extensions = std::mem::take(&mut self.extensions);
        // 標準ライブラリと同じ`impl`があれば、プログラムの方に報告する
        program.trait_impls.change(|impls| {
            impls.append(&mut self.trait_impls);
            impls.extend(own_impls);
        });
        let (traits, types) = self
            .take_named_types()
            .into_iter()
            .partition(|named_type| named_type.implementor.is_some());
        program.set_std_types(types);
        traits
    }

    fn take_named_types(&mut self) -> Vec<NamedType<'a>> {
        let mut types = std::mem::take(&mut self.default_types);
        types.append(&mut self.named_types);
        types
    }

    /// エラーを報告する場所
    fn at<R>(&self, token_range: R) -> Location<'_>
    where
        R: std::slice::SliceIndex<[Token], Output = [Token]>,
    {
        Location::new(&self.errors, &self.tokens[token_range])
    }

    /// 次に読むトークンの場所
    fn here(&self) -> Location<'_> {
        self.at(self.idx..=self.idx)
    }

    /// 最後に読んだトークンの場所
    fn prev(&self) -> Location<'_> {
        self.at(self.idx - 1..self.idx)
    }

    /// 次のトークンが、値の範囲を表す記号か。使えない`..=`も、書き方を案内するために含める
    fn is_range_operator(&self) -> bool {
        matches!(
            self.token_kind(),
            TokenKind::DotDot | TokenKind::DotDotLt | TokenKind::DotDotLe | TokenKind::DotDotEq
        )
    }

    /// 終わりの値の前にある、`idx`番目の記号が、終わりを含む範囲を表すか。`..<`と`..<=`以外は、書き方を報告する
    fn is_inclusive_range(&self, idx: usize) -> bool {
        let at = self.at(idx..=idx);
        match self.tokens[idx].kind {
            TokenKind::DotDotLt => false,
            TokenKind::DotDotLe => true,
            TokenKind::DotDotEq => {
                report_error(at, Code::AmbiguousRange, "`..=` cannot be used for a range");
                let fix = Fix::Replace("..<=".to_string());
                at.suggest(Help::new("write `..<=` to include the end", fix));
                true
            }
            _ => {
                report_error(
                    at,
                    Code::AmbiguousRange,
                    "`..` does not show whether the range includes its end",
                );
                at.help("write `..<` to exclude the end, or `..<=` to include it");
                at.fix(Fix::Replace("..<".to_string()));
                at.fix(Fix::Replace("..<=".to_string()));
                false
            }
        }
    }

    fn token_kind(&self) -> &'a TokenKind {
        &self.tokens[self.idx].kind
    }

    fn is_eof(&self) -> bool {
        self.check(TokenKind::Eof)
    }

    fn check(&self, kind: TokenKind) -> bool {
        *self.token_kind() == kind
    }

    /// 次のトークンに進む。最後の`Eof`より先には進まない
    fn bump(&mut self) {
        if !self.is_eof() {
            self.idx += 1;
        }
    }

    fn eat(&mut self, kind: TokenKind) -> bool {
        let is_eaten = self.check(kind);
        if is_eaten {
            self.bump();
        }
        is_eaten
    }

    fn eat_keyword(&mut self, kw: Keyword) -> bool {
        self.eat(TokenKind::Keyword(kw))
    }

    fn eat_ident(&mut self) -> Option<String> {
        let TokenKind::Identifier(ident) = self.token_kind() else {
            return None;
        };
        self.bump();
        Some(ident.to_string())
    }

    /// 閉じ括弧があれば進めて、`true`を返す。ファイルの終わりの場合も`true`を返す
    fn eat_close(&mut self, delim: Delimiter) -> bool {
        if self.is_eof() {
            self.expect(TokenKind::CloseDelim(delim));
            return true;
        }
        self.eat(TokenKind::CloseDelim(delim))
    }

    /// 対応する閉じ括弧の次まで読み飛ばす
    fn close_delimiter(&mut self, delim: Delimiter) {
        let mut depth = 1;
        while !self.is_eof() {
            if self.check(TokenKind::OpenDelim(delim)) {
                depth += 1;
            } else if self.check(TokenKind::CloseDelim(delim)) {
                depth -= 1;
            }
            self.bump();
            if depth == 0 {
                return;
            }
        }
        self.expect(TokenKind::CloseDelim(delim));
    }

    /// 構文エラーを報告した後で、`begin`から、括弧の外にある`is_end`のトークンか、外側の閉じ括弧の前まで読み飛ばす
    fn skip_until(&mut self, begin: usize, is_end: impl Fn(&TokenKind) -> bool) {
        self.idx = begin;
        let mut depth = 0;
        while !self.is_eof() {
            match self.token_kind() {
                TokenKind::OpenDelim(_) => depth += 1,
                TokenKind::CloseDelim(_) if depth == 0 => return,
                TokenKind::CloseDelim(_) => depth -= 1,
                kind if depth == 0 && is_end(kind) => return,
                _ => (),
            }
            self.bump();
        }
    }

    fn expect(&mut self, kind: TokenKind) {
        // ファイルの終わりでは同じ原因のエラーが続くので、最初のものだけにする
        if !self.check(kind.clone()) && (!self.is_eof() || !self.errors.borrow().any_deny()) {
            expected_token(self.here(), kind);
        }
        self.bump();
    }

    fn expect_ident(&mut self) -> String {
        self.eat_ident().unwrap_or_else(|| {
            expected(self.here(), "an identifier");
            // 名前のつもりで書いているので、後ろから解析を続ける
            self.eat(TokenKind::Underscore);
            String::new()
        })
    }

    /// 変数か引数の名前。`_`の場合は、ほかの名前と重ならない名前を返す。`is_mutable`は、`mut`の後ろか
    fn expect_variable_name(&mut self, is_mutable: bool) -> String {
        if !self.eat(TokenKind::Underscore) {
            return self.expect_ident();
        }
        if is_mutable {
            report_error(
                self.prev(),
                Code::InvalidPattern,
                "`mut` must be followed by the name of a variable",
            );
        }
        ignored_name()
    }

    fn expect_string_literal(&mut self) -> String {
        let s = if let TokenKind::Literal(LiteralKind::String(s)) = self.token_kind() {
            s.to_string()
        } else {
            let message = format!("expected a string literal, found `{}`", self.token_kind());
            report_error(self.here(), Code::UnexpectedToken, &message);
            String::new()
        };
        self.bump();
        s
    }

    fn current_fn(&self) -> &Function<'a> {
        &self.functions.last().unwrap().func
    }

    fn current_fn_mut(&mut self) -> &mut Function<'a> {
        &mut self.functions.last_mut().unwrap().func
    }

    fn enter_function(&mut self, func: Function<'a>) {
        self.functions.push(FunctionScope {
            func,
            prologue: vec![],
            captures: vec![],
        });
    }

    /// 関数の本体の解析を終える。クロージャの場合は、参照する変数も返す
    fn leave_function(&mut self, mut body: Node<'a>) -> (Function<'a>, Vec<Capture<'a>>) {
        let FunctionScope {
            mut func,
            prologue,
            captures,
        } = self.functions.pop().unwrap();
        if let NodeKind::Block { stmts } = &mut body.kind {
            stmts.splice(0..0, prologue);
        } else if !prologue.is_empty() {
            let token = body.token;
            body = new_block_node(prologue.into_iter().chain([body]).collect(), token);
        }
        func.statements = RefCell::new(body);
        (func, captures)
    }

    /// 解析中の関数がエントリーポイントかどうか。メソッドやモジュールの中の`main`は普通の関数として扱う
    fn is_main_function(&self) -> bool {
        self.current_fn().name == "main"
            && self.current_impl.is_none()
            && self.current_mod.is_empty()
    }
}
