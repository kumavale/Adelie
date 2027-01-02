//! プログラムにある、型や関数などの情報

pub mod alias;
pub mod argument;
pub mod assoc;
pub mod callee;
pub mod class;
pub mod constant;
pub mod dll;
pub mod drops;
pub mod extension;
pub mod function;
pub mod il_types;
pub mod krate;
pub mod library;
pub mod member;
pub mod names;
pub mod namespace;
pub mod object;
pub mod recursion;
pub mod resolve;
pub mod traits;
pub mod types;

use crate::analysis::unused::NamedVariable;
use crate::codegen::debug::Span;
use crate::codegen::drops::Drops;
use crate::codegen::il::IlFunc;
use crate::codegen::inst::Inst;
use crate::codegen::shared::SharedFns;
use crate::codegen::size::Sizes;
use crate::codegen::unit::Adapter;
use crate::dotnet::assembly::{LinkedAssembly, load_linked};
use crate::embed::Resource;
use crate::error::{Code, Errors, Failure, Location, mismatched_types, report_error};
use crate::program::alias::TypeAlias;
use crate::program::callee::{Callee, Conversion, Projection};
use crate::program::class::{Class, ClassKind, EnumDef, Impl};
use crate::program::constant::Constant;
use crate::program::function::{Closure, Function, FunctionId};
use crate::program::il_types::escape_il_name;
use crate::program::krate::LibraryName;
use crate::program::library::Library;
use crate::program::member::Callable;
use crate::program::names::Names;
use crate::program::namespace::{Import, Module, NameSpace, is_block};
use crate::program::object::{Object, SymbolTable};
use crate::program::resolve::Def;
use crate::program::resolve::named_type::NamedType;
use crate::program::traits::dynamic::UsedDyn;
use crate::program::traits::index::TraitImpls;
use crate::program::traits::{Bound, TraitDef, TraitImpl};
use crate::program::types::{FnKind, RRType, Type};
use crate::standard::{STD_MODULE, is_std};
use crate::syntax::parser::Link;
use crate::syntax::token::Token;
use crate::testing::TestFn;
use std::cell::{Cell, OnceCell, RefCell};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::PathBuf;
use std::rc::{Rc, Weak};

/// 変数と、それを宣言した場所
#[derive(Clone)]
pub struct Declaration {
    pub obj: Rc<RefCell<Object>>,
    pub token: Vec<Token>,
    /// 初期値の式が、`return`などで終わるか
    pub diverges: bool,
}

/// 標準ライブラリのうち、プログラムで使ったもの
#[derive(Clone)]
pub enum Reached<'a> {
    Class(Rc<RefCell<Class<'a>>>),
    Enum(Rc<EnumDef>),
    Fn(Rc<Function<'a>>),
    /// 型に属する関数
    AssociatedFn(Rc<RefCell<Class<'a>>>, Rc<Function<'a>>),
    /// トレイトの`#[final]`の関数
    FinalFn(Rc<TraitDef<'a>>, Rc<Function<'a>>),
    Trait(Rc<TraitDef<'a>>),
    TraitImpl(Rc<TraitImpl<'a>>),
}

/// 生成中のループ
#[derive(Clone, Debug)]
pub struct ActiveLoop {
    pub loop_seq: usize,
    /// 先頭でスタックに残っている値の数
    pub stacked: usize,
    /// 1回分の処理の外側にある、後始末をする値のスコープの数
    pub scopes: usize,
}

pub struct Program<'a> {
    /// 出力するアセンブリの、ILでの名前
    pub name: String,
    /// プログラムではなく、ライブラリだけを調べるか
    pub is_library: bool,
    /// 誤りがあっても、残りの部分の型を調べ続けるか。エディタに型を表示するために使う。ILは生成しない
    pub is_tolerant: bool,
    /// それぞれのライブラリで使える、ライブラリの名前。キーは、最も外側のモジュールの名前で、プログラムの場合は空になる
    pub libraries: HashMap<String, Vec<LibraryName>>,
    /// `include_str!`などで読み込んだファイル
    pub resource: Resource,
    pub namespace: Rc<RefCell<NameSpace<'a>>>,
    pub current_namespace: Rc<RefCell<NameSpace<'a>>>,
    /// `extern`の中の型。`extern`を書いたモジュールに関わらず、同じ名前空間の同じ名前の型は、同じ型になる
    pub foreign_classes: Vec<Rc<RefCell<Class<'a>>>>,
    pub errors: Rc<RefCell<Errors>>,
    /// 生成中の関数の命令
    il_insts: RefCell<Vec<Inst>>,
    /// 生成中の文の位置
    pub position: RefCell<Option<Rc<Span>>>,
    /// `#[link(name="...")]`で指定された`.dll`
    pub references: Vec<Link<'a>>,
    /// `adelie.toml`に書いたパッケージに入っている`.dll`
    pub packages: Vec<PathBuf>,
    /// `adelie test`で実行する関数。それ以外では`None`になる
    pub tests: Option<Vec<TestFn>>,
    /// 型検査とコード生成をしているモジュール
    pub current_mod: RefCell<Vec<String>>,
    /// 標準ライブラリ以外に書いた名前。エディタに表示する場合だけ記録する
    pub names: Option<RefCell<Names>>,
    /// 生成中の式より前に積んで、スタックに残っている値の数
    pub stacked: Cell<usize>,
    /// 生成中のループ。外側から順に並べる
    pub loops: RefCell<Vec<ActiveLoop>>,
    /// 標準ライブラリ以外で、名前を付けた変数。仮引数は含まない
    pub variables: Vec<NamedVariable<'a>>,
    /// 本体の型検査をしている関数と、その中のクロージャの変数。外側のものから順に並べる
    pub symbol_tables: RefCell<Vec<Rc<RefCell<SymbolTable>>>>,
    /// 見つからない名前に似ている名前を、探した回数
    pub searches: Cell<usize>,
    /// 型検査中の関数で宣言された変数
    pub declared: RefCell<Vec<Declaration>>,
    /// 型検査とコード生成をしている関数の中にあるクロージャ
    pub closures: RefCell<Vec<Rc<Closure<'a>>>>,
    /// 型検査中の関数で、値として使ったクロージャと関数
    pub callables: RefCell<Vec<Callable>>,
    /// 仮引数の型が決まるのを待っていて、本体の型検査をしていないクロージャ
    pub pending_closures: RefCell<Vec<Rc<Closure<'a>>>>,
    /// 型検査中の関数で使った、条件のある関数。関連型は、型引数が決まってから推論する
    pub projections: RefCell<Vec<Rc<Projection>>>,
    /// 型検査中の関数で、`?`で返すエラー
    pub conversions: RefCell<Vec<Rc<Conversion>>>,
    /// クロージャの本体の型検査で報告したエラーの数
    pub closure_errors: Cell<usize>,
    /// 型検査中の関数にある、型の決まらない部分があった式。型は後から大きくなることがある
    pub growing_types: RefCell<Vec<(RRType, Vec<Token>)>>,
    /// 型検査中の関数で見つかった、合わない型の組。型が決まらない部分のあるものだけを記録する
    pub mismatches: RefCell<Vec<(RRType, RRType)>>,
    /// `;`で捨てた値の、式の最初のトークンと型。値が必要な場所だった場合の、直し方に使う
    pub discarded: RefCell<HashMap<*const Token, Type>>,
    /// 入れられない場所に入れたクロージャがあるか。型が決まらないので、エラーを探すためにILを生成することもできない
    pub has_invalid_closure: Cell<bool>,
    /// 作る命令は生成したが、本体は生成していないクロージャ
    pub created_closures: RefCell<Vec<Rc<Closure<'a>>>>,
    /// 本体を生成しているクロージャ
    pub current_closure: RefCell<Option<Rc<Closure<'a>>>>,
    /// 型検査かコード生成をしている関数で使った、一時的な変数の数
    temporaries: Cell<usize>,
    /// `references`のうちの自作のアセンブリと、`packages`
    linked: OnceCell<Result<Vec<LinkedAssembly>, Failure>>,
    /// .NETのライブラリ。使わないプログラムのコンパイルが遅くならないように、必要になった時に読み込む
    library: OnceCell<Result<Library, Failure>>,
    /// `enum`の`impl`と、標準ライブラリにある、言語に組み込まれている型の`impl`
    pub extensions: Vec<Impl<'a>>,
    pub traits: Vec<Rc<TraitDef<'a>>>,
    /// 全てのモジュールの、型の別名
    pub aliases: Vec<Rc<TypeAlias<'a>>>,
    /// 調べている途中の別名の数
    alias_depth: Cell<usize>,
    pub trait_impls: TraitImpls<'a>,
    /// `dyn Shape`のように使った型の、トレイト。型引数だけが違うものは、1つにまとめる
    pub dyn_traits: RefCell<Vec<UsedDyn<'a>>>,
    /// 型検査とコード生成をしている関数で成り立つ、型引数の条件
    pub bounds: RefCell<Vec<Bound>>,
    /// 生成中の関数が、`self`のアドレスではなく値を受け取っているか。`Type::to_il_self`で決まる
    pub takes_self_value: Cell<bool>,
    /// 生成中の関数の戻り値が`()`型で、ILでは`void`ではなく、`()`型の値を返すか
    pub returns_unit: Cell<bool>,
    /// デリゲートを変換するために使った関数
    pub adapters: RefCell<BTreeSet<Adapter>>,
    /// 関数の名前から作って、使い回すデリゲート
    pub shared_fns: RefCell<SharedFns>,
    /// `Drop`を実装しているかを調べた型の、モジュールと名前
    drop_types: RefCell<HashMap<(Vec<String>, String), bool>>,
    /// 生成中の関数で、後始末をする値
    pub drops: RefCell<Drops>,
    /// 使っている型の大きさの検査
    pub sizes: RefCell<Sizes>,
    /// 後始末が必要な型を、プログラムのどこかで使っているか
    pub uses_drop: Cell<bool>,
    /// 計算した定数。計算できなかったものは`None`
    pub constants: RefCell<HashMap<FunctionId, Option<Rc<Constant>>>>,
    /// `constants`のうち、配列などの値を作る関数。値を計算する時に生成したもの
    pub constant_fns: RefCell<HashMap<FunctionId, IlFunc>>,
    /// 標準ライブラリの、まだ使っていないモジュールで、名前で指定した型
    std_types: RefCell<HashMap<Vec<String>, Vec<NamedType<'a>>>>,
    /// 標準ライブラリのうち、使ったもの
    reached: RefCell<Vec<Reached<'a>>>,
    /// `reached`に入れたことがあるもの
    reached_ids: RefCell<HashSet<*const ()>>,
}

impl<'a> Program<'a> {
    /// `name`は、出力するアセンブリの名前
    pub fn new(name: &str, errors: Rc<RefCell<Errors>>) -> Self {
        let namespace = Rc::new(RefCell::new(NameSpace::new("crate", None)));
        Program {
            name: escape_il_name(name),
            is_library: false,
            is_tolerant: false,
            names: None,
            libraries: HashMap::new(),
            resource: Resource::default(),
            namespace: Rc::clone(&namespace),
            current_namespace: namespace,
            foreign_classes: vec![],
            errors,
            il_insts: RefCell::new(vec![]),
            position: RefCell::new(None),
            references: vec![],
            packages: vec![],
            tests: None,
            current_mod: RefCell::new(vec![]),
            stacked: Cell::new(0),
            loops: RefCell::new(vec![]),
            variables: vec![],
            symbol_tables: RefCell::new(vec![]),
            searches: Cell::new(0),
            declared: RefCell::new(vec![]),
            closures: RefCell::new(vec![]),
            callables: RefCell::new(vec![]),
            pending_closures: RefCell::new(vec![]),
            projections: RefCell::new(vec![]),
            conversions: RefCell::new(vec![]),
            closure_errors: Cell::new(0),
            growing_types: RefCell::new(vec![]),
            mismatches: RefCell::new(vec![]),
            discarded: RefCell::default(),
            has_invalid_closure: Cell::new(false),
            created_closures: RefCell::new(vec![]),
            current_closure: RefCell::new(None),
            temporaries: Cell::new(0),
            linked: OnceCell::new(),
            library: OnceCell::new(),
            extensions: vec![],
            traits: vec![],
            aliases: vec![],
            alias_depth: Cell::new(0),
            trait_impls: TraitImpls::default(),
            dyn_traits: RefCell::new(vec![]),
            bounds: RefCell::new(vec![]),
            takes_self_value: Cell::new(false),
            returns_unit: Cell::new(false),
            adapters: RefCell::new(BTreeSet::new()),
            shared_fns: RefCell::default(),
            drop_types: RefCell::new(HashMap::new()),
            drops: RefCell::default(),
            sizes: RefCell::default(),
            uses_drop: Cell::new(false),
            constants: RefCell::default(),
            constant_fns: RefCell::default(),
            std_types: RefCell::new(HashMap::new()),
            reached: RefCell::new(vec![]),
            reached_ids: RefCell::new(HashSet::new()),
        }
    }

    /// 標準ライブラリの、最も外側のモジュール
    pub fn std_module(&self) -> Module<'a> {
        self.namespace.borrow().find_child(STD_MODULE).unwrap()
    }

    /// 標準ライブラリの型は、使わないプログラムのコンパイルが遅くならないように、モジュールを使った時に置き換える
    pub fn set_std_types(&mut self, named_types: Vec<NamedType<'a>>) {
        for named_type in named_types {
            let module = named_type
                .path
                .scope
                .iter()
                .take_while(|name| !is_block(name))
                .cloned()
                .collect();
            self.std_types
                .get_mut()
                .entry(module)
                .or_default()
                .push(named_type);
        }
    }

    /// `def`が標準ライブラリのものの場合は、プログラムに出力する
    pub fn reach(&self, def: &Def<'a>) {
        let (reached, id, module) = match def {
            // 中身がコンパイラにある
            Def::Class(cl) if cl.borrow().lang.is_some() => return,
            Def::Class(cl) | Def::Constructor(cl, _) => (
                Reached::Class(Rc::clone(cl)),
                Rc::as_ptr(cl) as *const (),
                cl.borrow().path.clone(),
            ),
            Def::Enum(ed) | Def::Variant(ed, _) => (
                Reached::Enum(Rc::clone(ed)),
                Rc::as_ptr(ed) as *const (),
                ed.path.clone(),
            ),
            Def::Fn(func) if func.is_external() => return self.load_std(&func.path),
            Def::Fn(func) => (
                Reached::Fn(Rc::clone(func)),
                Rc::as_ptr(func) as *const (),
                func.path.clone(),
            ),
            Def::AssociatedFn(cl, func) => (
                Reached::AssociatedFn(Rc::clone(cl), Rc::clone(func)),
                Rc::as_ptr(func) as *const (),
                func.path.clone(),
            ),
            // トレイトは、ILで使う時に、`il_interface`で出力する
            Def::TraitFn(tr, ..) => return self.load_std(&tr.path),
            _ => return,
        };
        self.push_reached(reached, id, &module);
    }

    pub fn reach_trait(&self, tr: &Rc<TraitDef<'a>>) {
        self.push_reached(
            Reached::Trait(Rc::clone(tr)),
            Rc::as_ptr(tr) as *const (),
            &tr.path,
        );
    }

    pub fn reach_impl(&self, im: &Rc<TraitImpl<'a>>) {
        self.push_reached(
            Reached::TraitImpl(Rc::clone(im)),
            Rc::as_ptr(im) as *const (),
            &im.scope,
        );
    }

    pub fn reach_final(&self, tr: &Rc<TraitDef<'a>>, func: &Rc<Function<'a>>) {
        self.push_reached(
            Reached::FinalFn(Rc::clone(tr), Rc::clone(func)),
            Rc::as_ptr(func) as *const (),
            &tr.path,
        );
    }

    /// `module`は、`reached`を書いたモジュール。`id`は、同じものを2回出力しないようにするための値
    fn push_reached(&self, reached: Reached<'a>, id: *const (), module: &[String]) {
        if is_std(module) && self.reached_ids.borrow_mut().insert(id) {
            self.reached.borrow_mut().push(reached);
            self.load_std(module);
        }
    }

    /// 標準ライブラリの`module`で名前で指定した型を、名前が指す型に置き換える
    pub fn load_std(&self, module: &[String]) {
        let named_types = self
            .std_types
            .borrow_mut()
            .remove(module)
            .unwrap_or_default();
        named_types
            .iter()
            .for_each(|named_type| self.resolve_type(named_type));
    }

    /// 標準ライブラリのものも含む、全ての関数
    pub fn functions(&self) -> Vec<Rc<Function<'a>>> {
        let mut functions = self.collect(|module| module.functions.clone());
        for cl in self.classes() {
            let cl = cl.borrow();
            functions.extend(cl.impls.iter().flat_map(|im| im.functions.iter().cloned()));
        }
        let extensions = self.extensions.iter().flat_map(|im| &im.functions);
        let of_traits = self.traits.iter().flat_map(|tr| &tr.functions);
        let impls = self.trait_impls.iter().flat_map(|im| &im.functions);
        functions.extend(extensions.chain(of_traits).chain(impls).cloned());
        functions
    }

    /// 全てのモジュールの、型と`enum`
    pub fn classes(&self) -> Vec<Rc<RefCell<Class<'a>>>> {
        self.collect(|module| module.classes.clone())
    }

    /// 全てのモジュールの、フィールドのない`enum`
    pub fn enums(&self) -> Vec<Rc<EnumDef>> {
        self.collect(|module| module.enums.clone())
    }

    fn collect<T>(&self, items: impl Fn(&NameSpace<'a>) -> Vec<T>) -> Vec<T> {
        let mut found = vec![];
        let mut modules = vec![Rc::clone(&self.namespace)];
        while let Some(module) = modules.pop() {
            let module = module.borrow();
            found.extend(items(&module));
            modules.extend(module.children.iter().cloned());
        }
        found
    }

    /// エントリーポイントになる関数。メソッドやモジュールの中の`main`は、普通の関数になる
    pub fn main(&self) -> Option<Rc<Function<'a>>> {
        self.namespace.borrow().find_fn("main")
    }

    pub fn test_fn(&self, test: &TestFn) -> Rc<Function<'a>> {
        let module = (test.path.iter()).fold(Rc::clone(&self.namespace), |module, name| {
            module.borrow().find_child(name).unwrap()
        });
        module.borrow().find_fn(&test.name).unwrap()
    }

    /// 演算子とマクロを展開したコードなどが使う、標準ライブラリの関数。`path`は、`rt`の中でのパス
    pub fn runtime_fn(&self, path: &str) -> Rc<Function<'a>> {
        let (modules, name) = path.rsplit_once("::").unwrap_or(("", path));
        let modules = ["rt"]
            .into_iter()
            .chain(modules.split("::").filter(|name| !name.is_empty()));
        let module = modules.fold(self.std_module(), |module, name| {
            module.borrow().find_child(name).unwrap()
        });
        let func = module.borrow().find_fn(name).unwrap();
        self.reach(&Def::Fn(Rc::clone(&func)));
        func
    }

    /// 型引数を決めた、`runtime_fn`の関数
    pub fn runtime_callee(&self, path: &str, type_args: Vec<RRType>) -> Callee {
        Callee::new(&self.runtime_fn(path), None).instantiate(type_args)
    }

    /// 型検査をしている関数が、`runtime_fn`で使う関数か
    pub fn is_in_runtime(&self) -> bool {
        let module = self.current_mod.borrow();
        is_std(&module) && module.get(1).is_some_and(|name| name == "rt")
    }

    /// 標準ライブラリのうち、使っていて、まだ出力していないもの
    pub fn next_reached(&self) -> Option<Reached<'a>> {
        self.reached.borrow_mut().pop()
    }

    /// `#[link(name="...")]`で指定された、自作のアセンブリと、パッケージに入っているもの。
    /// 読み込めない場合は、その理由を返す
    pub fn linked(&self) -> Result<&[LinkedAssembly], &Failure> {
        let load = || {
            let references = self.references.iter().map(Link::path);
            load_linked(references.chain(self.packages.iter().cloned()).collect())
        };
        let linked = self.linked.get_or_init(load);
        linked.as_deref()
    }

    /// .NETのライブラリ。読み込めない場合は、その理由を返す
    pub fn library(&self) -> Result<&Library, &Failure> {
        self.library
            .get_or_init(|| Library::load(self.linked().map_err(Failure::clone)?))
            .as_ref()
    }

    /// 型検査をしている関数で使う、.NETのライブラリ
    fn used_library(&self) -> Result<&Library, &Failure> {
        let library = self.library()?;
        if !is_std(&self.current_mod.borrow()) {
            library.set_used();
        }
        Ok(library)
    }

    /// 既に読み込んだ場合だけ、.NETのライブラリを返す
    pub fn loaded_library(&self) -> Option<&Library> {
        self.library.get()?.as_ref().ok()
    }

    /// エラーを報告する場所
    pub fn at<'b>(&'b self, token: &'b [Token]) -> Location<'b> {
        Location::new(&self.errors, token)
    }

    /// 型推論で、`source`と`target`の型が合わなかったことを記録する。
    /// 決まらない部分のない型は、使った場所で`gen_il`がエラーにするので、記録しなくてよい
    pub fn note_mismatch(&self, source: &RRType, target: &RRType) {
        if source.get_type().has_unknown() || target.get_type().has_unknown() {
            let pair = (source.clone(), target.clone());
            self.mismatches.borrow_mut().push(pair);
        }
    }

    /// 型の決まらなかった部分`ty`があることを報告する。`None`を`i32`型の場所で使った場合のように、
    /// 他の型と合わなかったことが原因の場合は、`message`の代わりにその型を表示する。`message`を表示したかを返す
    #[track_caller]
    pub fn report_unknown(&self, at: Location, ty: &RRType, message: &str) -> bool {
        let mismatches = self.mismatches.borrow();
        let mismatch = mismatches.iter().find_map(|(l, r)| {
            [(l, r), (r, l)]
                .into_iter()
                .find(|(actual, expect)| actual.contains(ty) && !expect.get_type().has_unknown())
                .map(|(actual, expect)| (actual.get_type(), expect.get_type()))
                .filter(|(actual, expect)| self.conversion(actual, expect).is_none())
        });
        if let Some((actual, expect)) = &mismatch {
            if matches!(actual, Type::Ptr(..)) && !matches!(expect, Type::Ptr(..)) {
                // 決まらない型を含む参照は、値の型ではなく、`&T`のような引数の型
                mismatched_types(at, actual, expect);
            } else {
                mismatched_types(at, expect, actual);
            }
        } else {
            report_error(at, Code::UnknownType, message);
        }
        mismatch.is_none()
    }

    /// `path`にあるモジュール
    pub fn find_namespace(&self, path: &[String]) -> Option<Rc<RefCell<NameSpace<'a>>>> {
        path.iter()
            .try_fold(Rc::clone(&self.namespace), |ns, name| {
                ns.borrow().find_child(name)
            })
    }

    /// `from`型の値を`to`型の引数に渡せる場合は、変換の大きさを返す。値が小さいほど、元の型に近い
    pub fn conversion(&self, from: &Type, to: &Type) -> Option<usize> {
        /// 何でも渡せるので、他の型の引数を優先する
        const TO_OBJECT: usize = 100;
        let is_any = |ty: &RRType| ty.get_type() == Type::Unknown;
        if from == to {
            return Some(0);
        }
        if to.accepts(from) {
            let is_default = from.dotnet_name() == to.dotnet_name() || *from == Type::Never;
            return Some(if is_default {
                0
            } else {
                from.literal_distance(to).max(1)
            });
        }
        if let Some(distance) = from.distance_to_base(to) {
            return Some(distance);
        }
        match (from, to) {
            // .NETの関数に渡す場合は、`Callee::passed_type`で、所有しない型にする
            (Type::Owned(_), to) if *to != Type::Unknown => None,
            (Type::Fn(kind, params, rettype), Type::Action(expect_kind, expect))
                if rettype.is_type(&Type::Unit)
                    && params == expect
                    && (kind == expect_kind || *kind == FnKind::Send) =>
            {
                Some(0)
            }
            // 要素は変換できない
            (Type::Vec(_) | Type::Array(..), Type::ForeignArray(to))
                if matches!(to.get_type(), Type::Action(..)) =>
            {
                None
            }
            // 要素の型は、渡すことが決まってから推論する
            (Type::Vec(from), Type::Vec(to) | Type::ForeignArray(to))
            | (Type::Array(from, _), Type::ForeignArray(to))
                if is_any(from)
                    || is_any(to)
                    || !to.get_type().is_il_ref_struct()
                        && to.get_type().accepts(&from.get_type()) =>
            {
                Some(1 + from.get_type().literal_distance(&to.get_type()))
            }
            // `Vec`か配列を移動せずに、`System.Collections.Generic.IEnumerable<T>`などとして渡す
            (Type::Ptr(_, from), Type::ForeignArray(_)) | (Type::Ptr(_, from), Type::Class(..))
                if from.get_type().element().is_some() && !to.is_object() =>
            {
                self.conversion(&from.get_type(), to).map(|cost| cost + 1)
            }
            (Type::Unknown, _) => None,
            (from, _) if from.referred().is_some() => None,
            // 型引数が決まっていない場合は、型引数の一部が決まっている型を優先する
            (_, Type::Unknown) => Some(1),
            _ if to.is_object() => Some(TO_OBJECT),
            (_, Type::Class(kind, Some(_), .., args))
                if *kind != ClassKind::Struct || !args.is_empty() =>
            {
                self.library().ok()?.distance(from, to)
            }
            (Type::Class(_, Some(_), ..), Type::Vec(_)) => self.library().ok()?.distance(from, to),
            _ => None,
        }
    }

    /// 型検査とコード生成をしている関数の中にあるクロージャ
    pub fn find_closure(&self, name: &str) -> Rc<Closure<'a>> {
        self.closures
            .borrow()
            .iter()
            .find(|closure| closure.func.name == name)
            .map(Rc::clone)
            .unwrap()
    }

    /// 関数やクロージャの、型検査かコード生成をする。一時的な変数の番号は、本体ごとに付ける
    pub fn with_body<T>(&self, f: impl FnOnce() -> T) -> T {
        let outer = self.temporaries.replace(0);
        let result = f();
        self.temporaries.set(outer);
        result
    }

    /// 一時的な変数の名前。型検査とコード生成で、同じ順番で呼び出す必要がある。
    /// `$`は名前に使えないので、変数の名前と同じにならない
    pub fn next_temporary(&self) -> String {
        let i = self.temporaries.get();
        self.temporaries.set(i + 1);
        format!("temporary${i}")
    }

    /// 最後に使った、一時的な変数の名前
    pub fn last_temporary(&self) -> String {
        format!("temporary${}", self.temporaries.get() - 1)
    }

    pub fn enter_namespace(&mut self, id: &str) {
        let same_ns = self
            .current_namespace
            .borrow()
            .children
            .iter()
            .find(|child| child.borrow().name == id)
            .map(Rc::clone);
        if let Some(ns) = same_ns {
            self.current_namespace = ns;
        } else {
            let child = Rc::new(RefCell::new(NameSpace::new(
                id,
                Some(Rc::clone(&self.current_namespace)),
            )));
            self.current_namespace
                .borrow_mut()
                .children
                .push(Rc::clone(&child));
            self.current_namespace = child;
        }
    }

    /// `use`を、書かれたモジュールに登録する
    pub fn push_import(&mut self, import: Import<'a>) {
        let scope = import.path.scope.clone();
        self.within_module(&scope, |p| {
            p.current_namespace.borrow_mut().imports.push(import);
        });
    }

    /// `scope`のモジュールに登録する。ブロックは、まだ登録されていないので、ここで登録する
    pub fn within_module(&mut self, scope: &[String], register: impl FnOnce(&mut Self)) {
        for name in scope {
            self.enter_namespace(name);
        }
        register(self);
        self.current_namespace = Rc::clone(&self.namespace);
    }

    pub fn leave_namespace(&mut self) {
        let parent = Weak::clone(&self.current_namespace.borrow().parent);
        self.current_namespace = Rc::clone(&parent.upgrade().unwrap());
    }

    /// 命令を1つ出力する
    pub fn push_il(&self, mut inst: Inst) {
        inst.convert_types(|ty| *ty = self.localize_il(std::mem::take(ty)));
        self.il_insts.borrow_mut().push(inst);
    }

    /// 生成中の本体で使うIL。クロージャのクラスでは、外側の関数の型引数も、クラスの型引数になる
    pub fn localize_il(&self, il: String) -> String {
        match &*self.current_closure.borrow() {
            Some(closure) if !closure.generics.is_empty() => il.replace("!!'", "!'"),
            _ => il,
        }
    }

    /// 命令を順番に出力する
    pub fn push_il_insts(&self, insts: &[Inst]) {
        insts.iter().for_each(|inst| self.push_il(inst.clone()));
    }

    pub fn push_il_label(&self, label: &str) {
        self.push_il(Inst::Label(label.to_string()));
    }

    /// 最後の`count`個の命令が`condition`を満たす場合は、取り除く
    pub fn remove_il(&self, count: usize, condition: impl FnOnce(&[Inst]) -> bool) -> bool {
        let mut insts = self.il_insts.borrow_mut();
        let begin = insts.len().saturating_sub(count);
        let is_removed = condition(&insts[begin..]);
        if is_removed {
            insts.truncate(begin);
        }
        is_removed
    }

    pub fn drain_il_insts(&self) -> Vec<Inst> {
        self.il_insts.take()
    }

    /// `push`が出力する命令を、生成中の関数に加えずに返す
    pub fn capture_il(&self, push: impl FnOnce()) -> Vec<Inst> {
        let outer = self.il_insts.take();
        push();
        self.il_insts.replace(outer)
    }
}
