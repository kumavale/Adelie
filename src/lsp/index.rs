//! プログラムに書いた全ての名前の、説明と、定義の場所。調べ終わった後に1回だけ作る
//!
//! 名前が指すものは、コンパイラが`Program::names`に記録したものを使う。エディタと通信するスレッドに渡すので、
//! コンパイラのデータは含まない

use crate::error::Place;
use crate::lsp::declaration::{Description, FileName};
use crate::lsp::describe::{Describer, Found};
use crate::lsp::position::Position;
use crate::program::Program;
use crate::program::names::Symbol;
use crate::program::object::Object;
use crate::source::Source;
use crate::syntax::ast::CONSTRUCTOR;
use std::cell::RefCell;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;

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
    Builder(Describer::new(program, sources)).build()
}

struct Builder<'p, 's>(Describer<'p, 's>);

impl Builder<'_, '_> {
    fn build(&self) -> Index {
        let Builder(describer) = self;
        // キーは、ファイルのパスと、その中の位置
        let mut names: HashMap<(&str, usize), (&Place, Vec<&Symbol>)> = HashMap::new();
        let recorded = describer.program.names.as_ref().map(RefCell::borrow);
        for (place, symbol) in recorded.iter().flat_map(|names| &names.symbols) {
            let key = (&*place.file.path, place.bytes.start);
            let name = names.entry(key).or_insert((place, vec![]));
            name.1.push(symbol);
        }
        let mut index = Index::default();
        let mut known = HashMap::new();
        let mut add = |place: &Place, found: Vec<Found>, index: &mut Index| {
            let Some(file) = describer.files.get(&place.file.path) else {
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
                        let file = describer.files.get(&place.file.path)?;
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
            add(place, describer.resolve(symbols), &mut index);
        }
        for (place, found) in self.declarations() {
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

    /// 標準ライブラリ以外にある、全ての宣言の、名前の場所
    fn declarations(&self) -> Vec<(Place, Found)> {
        let Builder(describer) = self;
        let mut found = vec![];
        let is_shown = |place: &Place| {
            let file = describer.files.get(&place.file.path);
            file.is_some_and(|file| !file.is_std())
        };
        let mut add = |place: Option<&Place>, find: &dyn Fn(&Place) -> Option<Found>| {
            if let Some(place) = place.filter(|place| is_shown(place))
                && let Some(new) = find(place)
            {
                found.push((place.clone(), new));
            }
        };
        for func in describer.functions.values() {
            add(Place::of(func.token).as_ref(), &|place| {
                (place.text() == Some(&func.name) || func.name == CONSTRUCTOR)
                    .then(|| describer.of_function(func))?
            });
        }
        let object = |obj: &Rc<RefCell<Object>>| {
            let obj = obj.borrow();
            (obj.declared_at.clone(), describer.of_object(&obj))
        };
        for cl in &describer.classes {
            let cl = cl.borrow();
            add(cl.declared_at.as_ref(), &|place| describer.of_item(place));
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
        for ed in describer.program.enums() {
            add(ed.declared_at.as_ref(), &|place| describer.of_item(place));
            for value in &ed.fields {
                add(value.declared_at.as_ref(), &|place| {
                    describer.of_variant(place)
                });
            }
        }
        for tr in &describer.program.traits {
            add(tr.declared_at.as_ref(), &|place| describer.of_item(place));
        }
        for alias in &describer.program.aliases {
            add(Place::of(alias.token).as_ref(), &|place| {
                describer.of_item(place)
            });
        }
        found
    }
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
                let inspected = sources.inspect(&std_source, None).unwrap();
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
