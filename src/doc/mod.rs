//! `adelie doc`: ソースの`///`と`//!`から、mdBookで表示できるドキュメントを作る

pub mod extract;
pub mod link;
pub mod reader;
mod render;

use crate::dotnet::io_error;
use crate::error::{Code, Errors, Failure};
use crate::network::check_links;
use crate::output::DocOutput;
use crate::package::layout::Layout;
use crate::package::manifest::LIBRARY_MAIN;
use crate::source::{Source, canonicalize};
use std::cell::RefCell;
use std::collections::HashMap;
use std::fs;
use std::path::Path;

/// `/`で区切った、ページのパスと内容の組。`source`は、`layout`の最初のファイル
pub fn generate(
    source: &Source,
    layout: &Layout,
    errors: &RefCell<Errors>,
) -> Vec<(String, String)> {
    render::render(&extract::extract(source, &root_name(layout), errors))
}

/// 最も外側のモジュールの名前。`std/mod.ad`、`std/lib.ad`、`std/src/lib.ad`の場合は、`std`になる。
/// Markdownとして特別な意味を持つ文字は、`_`に置き換える
fn root_name(layout: &Layout) -> String {
    let path = Path::new(&layout.main);
    let is_first = (path.file_name()).is_some_and(|name| name == "mod.ad" || name == LIBRARY_MAIN);
    let dir = canonicalize(match layout.dir() {
        "" => ".",
        dir => dir,
    });
    let dir_name = dir.file_name().filter(|_| is_first);
    let name = dir_name.or(path.file_stem());
    let name = name.unwrap_or_default().to_string_lossy();
    name.replace(|c: char| !c.is_alphanumeric() && c != '-', "_")
}

/// `output`のディレクトリの中に書き込む。このコマンドで作ったものではないファイルは、上書きしない
pub fn write(pages: &[(String, String)], output: &DocOutput) -> Result<(), Failure> {
    let dir = &output.dir;
    // 大文字と小文字を区別しないOSでは、同じファイルになる
    let mut names = HashMap::new();
    for (name, _) in pages {
        if let Some(other) = names.insert(name.to_ascii_lowercase(), name) {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "the pages `{other}` and `{name}` have the same name: rename one of the modules"
                ),
            ));
        }
    }
    for (name, _) in pages {
        output.check_page(name)?;
        let path = dir.join(name);
        check_links(&path).map_err(|e| io_error(&path, e))?;
        let is_generated = |text: Vec<u8>| text.starts_with(render::MARKER.as_bytes());
        if path.exists() && !fs::read(&path).is_ok_and(is_generated) {
            return Err(Failure::new(
                Code::InvalidOutput,
                format!(
                    "`{}` was not created by `adelie doc`: delete it, or specify another directory with `--output`",
                    path.display()
                ),
            ));
        }
    }
    output.create_dir()?;
    for (name, text) in pages {
        let path = dir.join(name);
        let parent = path.parent().unwrap_or(dir);
        fs::create_dir_all(parent).map_err(|e| io_error(parent, e))?;
        fs::write(&path, text).map_err(|e| io_error(&path, e))?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::extract::{self, Docs, Item, ItemKind, Module};
    use crate::error::Errors;
    use crate::program::class::LangType;
    use crate::program::member::all_vec_methods;
    use crate::source;
    use crate::syntax::ast::BUILTINS;
    use std::cell::RefCell;
    use std::rc::Rc;

    fn std_docs() -> Docs {
        let errors = Rc::new(RefCell::new(Errors::new()));
        let source = source::load_std(&errors);
        let docs = extract::extract(&source, "std", &errors);
        errors.borrow().display(false);
        assert!(!errors.borrow().any_deny());
        docs
    }

    fn all_modules(root: &Module) -> Vec<&Module> {
        let mut modules = vec![root];
        let mut index = 0;
        while let Some(module) = modules.get(index) {
            modules.extend(&module.modules);
            index += 1;
        }
        modules
    }

    /// 標準ライブラリの、公開しているものの全てに、英語の説明がある
    #[test]
    fn std_is_documented() {
        let docs = std_docs();
        let modules = all_modules(&docs.root);
        let mut all = vec![];
        for module in &modules {
            all.push((module.path.join("::"), &module.docs));
        }
        let items = modules.iter().flat_map(|module| &module.items);
        for item in items.chain(&docs.primitives) {
            all.push((item.name.clone(), &item.docs));
            let functions = item.functions.iter().map(|f| (&f.name, &f.docs));
            let members = item.members.iter().map(|(name, docs)| (name, docs));
            all.extend(
                functions
                    .chain(members)
                    .map(|(name, docs)| (format!("{}::{name}", item.name), docs)),
            );
        }
        assert!(all.len() > 300, "{}", all.len());
        // 日本語は、ひらがなとカタカナを含む
        let is_japanese = |c| matches!(c, '\u{3040}'..='\u{30ff}');
        let wrong = all
            .iter()
            .filter(|(_, docs)| docs.is_empty() || docs.contains(is_japanese))
            .map(|(name, _)| name)
            .collect::<Vec<_>>();
        assert!(wrong.is_empty(), "{wrong:?}");
    }

    /// `#[builtin]`の宣言は、コンパイラにあるものと一致する
    #[test]
    fn builtins() {
        fn sorted<'n>(names: impl IntoIterator<Item = &'n str>) -> Vec<String> {
            let mut names = names.into_iter().map(str::to_string).collect::<Vec<_>>();
            names.sort();
            names
        }
        let docs = std_docs();
        let module = |name: &str| {
            let mut modules = docs.root.modules.iter();
            modules.find(|module| module.path[1] == name).unwrap()
        };
        let functions = |item: &Item| sorted(item.functions.iter().map(|f| f.name.as_str()));

        let names = module("builtin").items.iter().map(|item| {
            assert_eq!(item.kind, ItemKind::Function);
            item.name.strip_suffix('!').unwrap()
        });
        assert_eq!(sorted(names), sorted(BUILTINS.map(|(name, _)| name)));

        for (name, lang) in [("boxed", LangType::Box), ("shared", LangType::Shared)] {
            let expect = sorted(lang.functions().iter().copied());
            assert_eq!(functions(&module(name).items[0]), expect);
        }
        let names = all_vec_methods().chain(LangType::Vec.functions().iter().copied());
        // 本体を書いてあるメソッドは含まない
        let source = include_str!("../../library/std/vec.ad");
        let declared = source.lines().filter_map(|line| {
            let line = line.strip_prefix("    pub fn ")?;
            line.ends_with(';').then(|| line.split('(').next().unwrap())
        });
        assert_eq!(sorted(declared), sorted(names));
    }
}
