//! プログラムに書いた全ての名前の、説明と、定義の場所。調べ終わった後に1回だけ作る
//!
//! 名前が指すものは、コンパイラが`Program::names`に記録したものを使う。エディタと通信するスレッドに渡すので、
//! コンパイラのデータは含まない

use crate::error::Place;
use crate::lsp::declaration::{Description, FileName, Files};
use crate::lsp::position::Position;
use crate::program::Program;
use crate::program::callee::{Callee, Variadic};
use crate::program::class::{Class, LangType};
use crate::program::function::{Function, FunctionId};
use crate::program::names::Symbol;
use crate::program::object::{Object, ObjectKind};
use crate::program::resolve::{Def, NameKind};
use crate::program::traits::suggest::with_literal_types;
use crate::program::types::{Type, TypeArgs};
use crate::source::Source;
use crate::standard;
use crate::syntax::ast::{BUILTINS, CONSTRUCTOR, Path as ItemPath};
use std::cell::RefCell;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::slice;

/// 表示する、同じ名前の.NETの関数の数の上限
const MAX_OVERLOADS: usize = 10;

#[derive(Debug, Default)]
pub struct Index {
    /// キーは、`canonicalize`したパス。場所の順番に並べる
    files: HashMap<PathBuf, Vec<Name>>,
    definitions: Vec<Definition>,
}

/// 書いてある名前
#[derive(Debug)]
pub struct Name {
    pub range: [Position; 2],
    /// `Index::definitions`の中の位置
    definition: usize,
    /// `Point { x }`の`x`のように、変数だけではなく、フィールドも指す場合は、そのフィールド
    field: Option<usize>,
}

/// 名前が指すもの
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Definition {
    /// 名前を宣言した場所。.NETのものなどは`None`
    pub place: Option<(FileName, [Position; 2])>,
    pub description: Description,
}

impl Index {
    /// `position`にある名前と、それが指すもの。`file`は、`canonicalize`したパス
    pub fn find(&self, file: &Path, position: Position) -> Option<(&Name, &Definition)> {
        let names = self.files.get(file)?;
        // カーソルが名前の直後にある場合は、その名前とみなす
        let end = names.partition_point(|name| name.range[0] <= position);
        let name = names[..end]
            .last()
            .filter(|name| position <= name.range[1])?;
        Some((name, &self.definitions[name.definition]))
    }

    /// `position`にある名前の、定義の場所
    pub fn find_definition(
        &self,
        file: &Path,
        position: Position,
    ) -> Option<&(FileName, [Position; 2])> {
        let (name, definition) = self.find(file, position)?;
        let is_here = |place: &(FileName, [Position; 2])| {
            matches!(&place.0, FileName::Disk(path) if path == file) && place.1 == name.range
        };
        match (&definition.place, name.field) {
            // 変数の宣言を兼ねている場合は、フィールドに移動する
            (Some(place), Some(field)) if is_here(place) => {
                self.definitions[field].place.as_ref().or(Some(place))
            }
            (place, _) => place.as_ref(),
        }
    }
}

/// `sources`は、プログラムと、それが使うライブラリの最初のファイルと、その最も外側のモジュールのパス
pub fn build<'s>(
    program: &Program<'s>,
    sources: impl IntoIterator<Item = (&'s Source, Vec<String>)>,
) -> Index {
    let mut functions = HashMap::new();
    for func in program.functions() {
        functions.insert(FunctionId::new(&func), func);
    }
    let classes = program.classes();
    for cl in &classes {
        for variant in cl.borrow().variants.iter().flatten() {
            let func = Rc::clone(&variant.constructor);
            functions.insert(FunctionId::new(&func), func);
        }
    }
    let builder = Builder {
        program,
        files: Files::new(sources),
        functions,
    };
    builder.build(&classes)
}

struct Builder<'p, 's> {
    program: &'p Program<'s>,
    files: Files<'s>,
    /// `enum`の値を作る関数も含む、全ての関数
    functions: HashMap<FunctionId, Rc<Function<'s>>>,
}

/// 見つけた定義。場所は、まだ変換していない
struct Found {
    place: Option<Place>,
    description: Description,
    is_field: bool,
    is_variable: bool,
}

impl Found {
    fn new(place: Option<Place>, description: Description) -> Self {
        Found {
            place,
            description,
            is_field: false,
            is_variable: false,
        }
    }
}

type Classes<'s> = [Rc<RefCell<Class<'s>>>];

impl<'s> Builder<'_, 's> {
    fn build(&self, classes: &Classes<'s>) -> Index {
        // キーは、ファイルのパスと、その中の位置
        let mut names: HashMap<(&str, usize), (&Place, Vec<&Symbol>)> = HashMap::new();
        let recorded = self.program.names.as_ref().map(RefCell::borrow);
        for (place, symbol) in recorded.iter().flat_map(|names| names.iter()) {
            let key = (&*place.file.path, place.bytes.start);
            let name = names.entry(key).or_insert((place, vec![]));
            name.1.push(symbol);
        }
        let mut index = Index::default();
        let mut known = HashMap::new();
        let mut add = |place: &Place, found: Vec<Found>, index: &mut Index| {
            let Some(file) = self.files.get(&place.file.path) else {
                return;
            };
            let Some(FileName::Disk(path)) = file.name() else {
                return;
            };
            let mut define = |found: Found| {
                let key = (
                    (found.place.as_ref())
                        .map(|place| (place.file.path.clone(), place.bytes.start)),
                    found.description.clone(),
                );
                *known.entry(key).or_insert_with(|| {
                    let place = found.place.and_then(|place| {
                        let file = self.files.get(&place.file.path)?;
                        Some((file.name()?.clone(), file.range(&place.bytes)))
                    });
                    index.definitions.push(Definition {
                        place,
                        description: found.description,
                    });
                    index.definitions.len() - 1
                })
            };
            let (mut definition, mut field) = (None, None);
            let has_variable = found.iter().any(|found| found.is_variable);
            for found in found {
                if found.is_field && has_variable {
                    field = Some(define(found));
                } else {
                    definition = Some(define(found));
                }
            }
            if let Some(definition) = definition {
                index.files.entry(path.clone()).or_default().push(Name {
                    range: file.range(&place.bytes),
                    definition,
                    field,
                });
            }
        };
        for (place, symbols) in names.values() {
            add(place, self.resolve(symbols), &mut index);
        }
        for (place, found) in self.declarations(classes) {
            let key = (&*place.file.path, place.bytes.start);
            // `#[derive(..)]`から作った関数の場所には、別の名前が書いてある
            if !names.contains_key(&key) {
                add(&place, vec![found], &mut index);
            }
        }
        for names in index.files.values_mut() {
            names.sort_by_key(|name| name.range);
        }
        index
    }

    /// 同じ場所に記録したものが指すもの。最後の1つと、それが変数とフィールドの場合は、もう一方も返す
    fn resolve(&self, symbols: &[&Symbol]) -> Vec<Found> {
        // マクロや`#[derive(..)]`から作った式と混ざらないようにする
        let is_fixed = |symbol: &&&Symbol| matches!(symbol, Symbol::Macro(_) | Symbol::Derive(_));
        if let Some(symbol) = symbols.iter().find(is_fixed) {
            return self.find(symbol).into_iter().collect();
        }
        let mut found: Vec<Found> = vec![];
        for symbol in symbols {
            if let Some(new) = self.find(symbol) {
                found.retain(|old| {
                    old.is_variable && new.is_field || old.is_field && new.is_variable
                });
                found.push(new);
            }
        }
        found
    }

    fn find(&self, symbol: &Symbol) -> Option<Found> {
        match symbol {
            Symbol::Object(obj) => self.of_object(&obj.borrow()),
            Symbol::TypeParam(place) => {
                let description = self.files.get(&place.file.path)?.type_param(&place.bytes)?;
                Some(Found::new(Some(place.clone()), description))
            }
            Symbol::Path { path, len, kind } => {
                let is_whole = *len == path.segments.len();
                let path = ItemPath {
                    segments: path.segments.get(..*len)?.to_vec(),
                    generics: (path.generics.iter().filter(|(i, _)| i < len).cloned()).collect(),
                    ..ItemPath::clone(path)
                };
                let kinds = match kind {
                    Some(kind) => &[*kind][..],
                    None if is_whole => &[NameKind::Value, NameKind::Type],
                    None => &[NameKind::Type],
                };
                let mut defs =
                    (kinds.iter()).filter_map(|kind| self.program.find_def(&path, *kind).ok());
                match defs.next()? {
                    Def::LangFn(lang) => self.of_lang(lang, path.name()),
                    def => self.of_def(&def),
                }
            }
            Symbol::Call(callee) => self.of_callee(callee.borrow().as_ref()?),
            Symbol::Method {
                receiver,
                name,
                callee,
            } => {
                let file = match receiver.get_type().auto_deref() {
                    Type::Vec(_) => Some(standard::VEC_FILE),
                    Type::Array(..) => Some(standard::ARRAY_FILE),
                    _ => None,
                };
                if let Some(found) = file.and_then(|file| self.of_builtin(file, name)) {
                    return Some(found);
                }
                let callee = callee.borrow();
                let callee = callee.as_ref()?;
                if callee.function.is_some() || callee.name == *name {
                    return self.of_callee(callee);
                }
                let value = callee.params.last().unwrap_or(&callee.rettype);
                described(format!(
                    "{}\n{name}: {}",
                    owner_of(callee),
                    value.get_type()
                ))
            }
            Symbol::AssocItem(place) => self.of_item(place),
            Symbol::AssocType(of_trait, name) => {
                let tr = self.program.find_trait(of_trait)?;
                let item = tr.assoc.iter().find(|item| item.name == *name)?;
                self.of_item(&Place::of(item.token.last().map(slice::from_ref)?)?)
            }
            Symbol::Param(id, name) => {
                let params = self.functions.get(id)?.params();
                let param = params.iter().find(|param| param.borrow().name == *name)?;
                self.of_object(&param.borrow())
            }
            Symbol::Macro(builtin) => {
                let (name, _) = BUILTINS.iter().find(|(_, other)| other == builtin)?;
                self.of_builtin(standard::BUILTIN_FILE, name)
            }
            Symbol::Derive(of_trait) => {
                let tr = self.program.find_trait(&of_trait.ty())?;
                self.of_item(tr.declared_at.as_ref()?)
            }
        }
    }

    /// 型や関数などの宣言がある場所`place`
    fn of_item(&self, place: &Place) -> Option<Found> {
        let description = self.files.get(&place.file.path)?.item(&place.bytes)?;
        Some(Found::new(Some(place.clone()), description))
    }

    fn of_variant(&self, place: &Place) -> Option<Found> {
        let description = self.files.get(&place.file.path)?.variant(&place.bytes)?;
        Some(Found::new(Some(place.clone()), description))
    }

    /// `#[builtin]`で宣言した関数
    fn of_builtin(&self, file: &str, name: &str) -> Option<Found> {
        self.of_item(&self.files.find_builtin(file, name)?)
    }

    fn of_lang(&self, lang: LangType, name: &str) -> Option<Found> {
        let file = match lang {
            LangType::Box => standard::BOX_FILE,
            LangType::Shared => standard::SHARED_FILE,
            LangType::Vec => standard::VEC_FILE,
        };
        self.of_builtin(file, name)
    }

    fn of_object(&self, obj: &Object) -> Option<Found> {
        let declared_at = obj.declared_at.as_ref();
        let file = declared_at.and_then(|place| self.files.get(&place.file.path));
        let ty = with_literal_types(&obj.ty.get_type().to_string());
        let name = &obj.name;
        let (code, is_field) = match obj.kind {
            ObjectKind::Field => (format!("{name}: {ty}"), true),
            ObjectKind::Param => (format!("{name}: {ty}"), false),
            ObjectKind::Local if obj.mutable => (format!("let mut {name}: {ty}"), false),
            ObjectKind::Local => (format!("let {name}: {ty}"), false),
        };
        let description = if is_field
            && let Some(file) = file
            && let Some(place) = declared_at
        {
            file.field(&place.bytes, &code)?
        } else {
            Description {
                code,
                docs: String::new(),
            }
        };
        Some(Found {
            is_field,
            is_variable: !is_field,
            ..Found::new(declared_at.cloned(), description)
        })
    }

    fn of_def(&self, def: &Def<'s>) -> Option<Found> {
        match def {
            Def::Module(module) => {
                let module = module.borrow();
                let place = module.declared_at.as_ref()?;
                let description = self.files.get(&place.file.path)?.module(&place.bytes)?;
                Some(Found::new(Some(place.clone()), description))
            }
            Def::Class(cl) => self.of_item(cl.borrow().declared_at.as_ref()?),
            Def::Enum(ed) => match &ed.declared_at {
                Some(place) => self.of_item(place),
                None => described(format!("enum {}", full_name(&ed.ty()))),
            },
            Def::Fn(func) | Def::AssociatedFn(_, func) | Def::TraitFn(_, func, _) => {
                self.of_function(func)
            }
            Def::Variant(ed, value) => match &value.declared_at {
                Some(place) => self.of_variant(place),
                None => described(format!(
                    "enum {}\n{} = {}",
                    full_name(&ed.ty()),
                    value.name,
                    value.value
                )),
            },
            Def::Constructor(cl, index) => {
                let cl = cl.borrow();
                match cl.newtype {
                    Some(_) => self.of_item(cl.declared_at.as_ref()?),
                    None => self.of_variant(&Place::of(cl.variant(*index).constructor.token)?),
                }
            }
            Def::Namespace(name) => described(format!("namespace {}", name.replace('.', "::"))),
            Def::LibraryType(types) => {
                described(format!("{} {}", def.kind_name(), full_name(&types[0])))
            }
            Def::LangFn(_) => None,
            Def::LibraryFn(owner, name) => {
                let library = self.program.library().ok()?;
                let functions = library.find_functions(owner, name).ok()?;
                let functions = functions
                    .iter()
                    .take(MAX_OVERLOADS)
                    .map(describe_library_fn);
                let functions = functions.collect::<Vec<_>>().join("\n");
                described(format!("{}\n{functions}", full_name(owner)))
            }
            Def::StaticField(field) => {
                let (owner, ty) = (full_name(&field.owner), field.ty.get_type());
                described(format!("{owner}\n{}: {ty}", field.name))
            }
            Def::Trait(tr) => self.of_item(tr.declared_at.as_ref()?),
            Def::Alias(alias) => self.of_item(&Place::of(alias.token)?),
        }
    }

    fn of_function(&self, func: &Function<'s>) -> Option<Found> {
        let place = Place::of(func.token)?;
        let mut found = match self.files.get(&place.file.path)?.item(&place.bytes) {
            Some(description) => Found::new(Some(place), description),
            None => self.of_variant(&place)?,
        };
        // `impl`の関数に説明がない場合は、トレイトの関数の説明を使う
        if found.description.docs.is_empty()
            && let Some((_, of_trait)) = self.program.find_implemented(func)
            && let Some(of_trait) = self.of_function(&of_trait)
        {
            found.description.docs = of_trait.description.docs;
        }
        Some(found)
    }

    fn of_callee(&self, callee: &Callee) -> Option<Found> {
        if let Some(lang) = callee.lang {
            return self.of_lang(lang, &callee.name);
        }
        if let Some(id) = callee.function {
            let func = self.functions.get(&id)?;
            let of_impl = self.find_implementation(callee, func);
            return of_impl.or_else(|| self.of_function(func));
        }
        described(format!(
            "{}\n{}",
            owner_of(callee),
            describe_library_fn(callee)
        ))
    }

    /// トレイトの関数`func`を呼び出す場合に、実際に使う`impl`の関数。型引数の型の場合など、決まらない場合は`None`
    fn find_implementation(&self, callee: &Callee, func: &Function) -> Option<Found> {
        let of_trait = callee.of_trait.as_ref()?;
        let self_ty = callee.type_args.first()?.get_type();
        let args = TypeArgs {
            of_type: &[],
            of_method: &callee.type_args,
        };
        let of_trait = of_trait.substitute(args);
        let found = self.program.find_witness(&self_ty, &of_trait).ok()?;
        let im = self.program.find_impl_of(&found.witness)?;
        let func = im.functions.iter().find(|other| other.name == func.name)?;
        (!im.is_derived).then(|| self.of_function(func))?
    }

    /// 標準ライブラリ以外にある、全ての宣言の、名前の場所
    fn declarations(&self, classes: &Classes<'s>) -> Vec<(Place, Found)> {
        let mut found = vec![];
        let is_shown = |place: &Place| {
            let file = self.files.get(&place.file.path);
            file.is_some_and(|file| !file.is_std())
        };
        let mut add = |place: Option<&Place>, find: &dyn Fn(&Place) -> Option<Found>| {
            if let Some(place) = place.filter(|place| is_shown(place))
                && let Some(new) = find(place)
            {
                found.push((place.clone(), new));
            }
        };
        for func in self.functions.values() {
            add(Place::of(func.token).as_ref(), &|place| {
                (place.text() == Some(&func.name) || func.name == CONSTRUCTOR)
                    .then(|| self.of_function(func))?
            });
        }
        let object = |obj: &Rc<RefCell<Object>>| {
            let obj = obj.borrow();
            (obj.declared_at.clone(), self.of_object(&obj))
        };
        for cl in classes {
            let cl = cl.borrow();
            add(cl.declared_at.as_ref(), &|place| self.of_item(place));
            let of_variants = cl
                .variants
                .iter()
                .flatten()
                .flat_map(|variant| &variant.fields);
            for field in cl.field.objs.iter().chain(of_variants) {
                let (place, _) = object(field);
                add(place.as_ref(), &|_| object(field).1);
            }
        }
        for ed in self.program.enums() {
            add(ed.declared_at.as_ref(), &|place| self.of_item(place));
            for value in &ed.fields {
                add(value.declared_at.as_ref(), &|place| self.of_variant(place));
            }
        }
        for tr in &self.program.traits {
            add(tr.declared_at.as_ref(), &|place| self.of_item(place));
        }
        for alias in &self.program.aliases {
            add(Place::of(alias.token).as_ref(), &|place| {
                self.of_item(place)
            });
        }
        found
    }
}

/// 場所のない定義
fn described(code: String) -> Option<Found> {
    let description = Description {
        code: with_literal_types(&code),
        docs: String::new(),
    };
    Some(Found::new(None, description))
}

/// .NETの型の、名前空間を含む名前
fn full_name(ty: &Type) -> String {
    // 値を所有しない型は、`Shared<..>`と表示される
    let inner = ty.clone().into_shared();
    let ty = ty.clone().into_owned();
    match &inner {
        Type::Class(_, _, path, ..) | Type::Enum(_, path, _) if !path.is_empty() => {
            format!("{}::{ty}", path.join("::"))
        }
        _ => ty.to_string(),
    }
}

fn owner_of(callee: &Callee) -> String {
    callee.owner.as_ref().map(full_name).unwrap_or_default()
}

/// .NETの関数の宣言
fn describe_library_fn(callee: &Callee) -> String {
    let count = callee.params.len();
    let params = callee.params.iter().enumerate().map(|(i, ty)| {
        let decl = callee.decls.get(i);
        let name = decl.and_then(|decl| decl.name.as_deref());
        let name = name.map_or(String::new(), |name| format!("{name}: "));
        let ty = match ty.get_type() {
            Type::ForeignArray(ty) if callee.variadic != Variadic::No && i + 1 == count => {
                format!("...{}", ty.get_type())
            }
            ty => ty.to_string(),
        };
        let is_optional = decl.is_some_and(|decl| decl.default.is_some());
        format!("{name}{ty}{}", if is_optional { " = .." } else { "" })
    });
    let receiver = (!callee.is_static && !callee.is_ctor).then(|| "&self".to_string());
    let params = receiver
        .into_iter()
        .chain(params)
        .collect::<Vec<_>>()
        .join(", ");
    let rettype = match callee.result_type().get_type() {
        Type::Unit => String::new(),
        ty => format!(" -> {ty}"),
    };
    let owner = owner_of(callee);
    let name = match owner.rsplit("::").next() {
        Some(name) if callee.is_ctor => name.split('<').next().unwrap_or(name),
        _ => &callee.name,
    };
    format!("fn {name}({params}){rettype}")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::STACK_SIZE;
    use crate::check::{Purpose, Sources};
    use crate::error::Errors;
    use crate::lsp::position::Lines;
    use crate::source::{self, EditedFiles, canonicalize};
    use crate::syntax::parser::MainFunction;
    use crate::syntax::token::TokenKind;
    use std::fs;
    use std::num::NonZero;
    use std::sync::Mutex;
    use std::thread;

    /// 名前と同じ形をしているが、何かを指すものではないもの
    const WORDS: &[&str] = &[
        "const",
        "default",
        "derive",
        "link",
        "name",
        "publickeytoken",
        "test",
        "type",
    ];

    /// まだ対応していないもの
    const UNSUPPORTED: &[(&str, &str)] = &[
        // `extern`に書いたクラスの中のクラス
        ("tests/inheritance.ad", "ControlCollection"),
        ("tests/inheritance.ad", "ObjectCollection"),
        ("tests/linear.ad", "ControlCollection"),
        // 関数の型の中の、仮引数の名前
        ("tests/closure_value.ad", "count"),
        ("tests/closure_value.ad", "text"),
        // 何も呼び出さない、空の`[]`
        ("tests/dotnet_object.ad", "ArgumentList"),
        // トレイトの`impl`に書いていない、継承元のトレイトの関連型
        ("tests/supertrait_assoc.ad", "Output"),
        // 取り込んだ名前が、取り込む元のモジュールと同じ場合
        ("tests/use.ad", "one"),
        ("tests/use.ad", "outer"),
    ];

    /// `source`と、その中のモジュールに書いた名前の中で、`index`にないもの
    fn find_missing(source: &Source, index: &Index, root: &str) -> Vec<String> {
        let mut missing = vec![];
        let mut files = vec![source];
        while let Some(source) = files.pop() {
            files.extend(source.modules.values());
            let path = &source.file.path;
            let lines = Lines::new(&source.file.text);
            let key = canonicalize(path);
            let path = path.strip_prefix(root).unwrap();
            for token in &source.tokens {
                let TokenKind::Identifier(name) = &token.kind else {
                    continue;
                };
                let position = lines.position(token.bytes.start);
                let found = index.find(&key, position);
                if found.is_none_or(|(name, _)| name.range[0] != position)
                    && !WORDS.contains(&name.as_str())
                    && !UNSUPPORTED.contains(&(path, name))
                {
                    missing.push(format!("{path}:{}: `{name}`", position.line + 1));
                }
            }
        }
        missing
    }

    /// `tests`と`examples`に書いた、全ての名前が索引にある
    #[test]
    fn every_name() {
        let root = env!("CARGO_MANIFEST_DIR").replace('\\', "/") + "/";
        let list = |dir: &str| {
            let entries = fs::read_dir(format!("{root}{dir}")).unwrap();
            entries.map(|entry| entry.unwrap().file_name().into_string().unwrap())
        };
        let tests = list("tests").filter(|name| name.ends_with(".ad"));
        let tests = tests.map(|name| format!("{root}tests/{name}"));
        let examples = list("examples").map(|name| format!("{root}examples/{name}/src/main.ad"));
        let examples = examples.filter(|path| Path::new(path).exists());
        let paths = Mutex::new(tests.chain(examples).collect::<Vec<_>>());
        let run = || {
            let std_source = source::load_std(&Rc::new(RefCell::new(Errors::new())));
            loop {
                let Some(path) = paths.lock().unwrap().pop() else {
                    return;
                };
                let edited = EditedFiles::default();
                let errors = Rc::new(RefCell::new(Errors::new()));
                let sources = Sources::load(&path, &edited, &errors).unwrap();
                let purpose = Purpose::Edit(MainFunction::Optional);
                let Ok((checked, _)) = sources.check(&std_source, "main", purpose, &errors) else {
                    // Windowsだけで使えるもの
                    if cfg!(windows) {
                        panic!("{path} has errors");
                    }
                    continue;
                };
                // 誤りがある場合と同じ方法でも、全て見つかる
                let inspected = sources.inspect(&std_source).unwrap();
                for program in [checked, inspected] {
                    let of_std = (&std_source, vec!["std".to_string()]);
                    let index = build(&program, sources.roots().chain([of_std]));
                    let missing = find_missing(&sources.source, &index, &root);
                    assert_eq!(missing, [""; 0]);
                }
            }
        };
        thread::scope(|scope| {
            for _ in 0..thread::available_parallelism().map_or(1, NonZero::get) {
                let builder = thread::Builder::new().stack_size(STACK_SIZE);
                builder.spawn_scoped(scope, run).unwrap();
            }
        });
    }
}
