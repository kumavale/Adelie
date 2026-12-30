//! プログラムと、それが使うライブラリの区別
//!
//! `crate`は、プログラムか、1つのライブラリを指す。それぞれのライブラリは、`<MyUtils>`のような、
//! 識別子には使えない名前のモジュールとして、プログラムの最も外側のモジュールの中に登録する。標準ライブラリは`<std>`になる。
//! ライブラリの名前は、それを`adelie.toml`に書いたプログラムかライブラリの中だけで使える

use crate::program::Program;
use crate::program::namespace::Module;
use crate::program::types::{RRType, Type};
use crate::standard::is_std;
use std::slice;

/// `adelie.toml`に書いた、ライブラリの名前
#[derive(Clone, Debug)]
pub struct LibraryName {
    /// `Taro.Markdown`は、`Taro::Markdown`と書く
    pub segments: Vec<String>,
    /// ライブラリの、最も外側のモジュールの名前
    pub root: String,
}

/// ライブラリの、最も外側のモジュールの名前。`n`は、同じ名前の`n`番目のライブラリであることを表す
pub fn library_root(name: &str, n: usize) -> String {
    if n == 1 {
        format!("<{name}>")
    } else {
        format!("<{name}#{n}>")
    }
}

/// 標準ライブラリを含む、ライブラリの最も外側のモジュールの名前か
pub fn is_library_root(name: &str) -> bool {
    name.starts_with('<')
}

/// `module`があるライブラリの、最も外側のモジュールのパス。プログラムの場合は空になる
pub fn crate_root(module: &[String]) -> &[String] {
    let is_library = module.first().is_some_and(|name| is_library_root(name));
    &module[..is_library as usize]
}

/// 2つのモジュールが、同じプログラムかライブラリの中にあるか
pub fn is_same_crate(module: &[String], other: &[String]) -> bool {
    crate_root(module) == crate_root(other)
}

/// エラーに表示する、`module`があるライブラリの名前。プログラムの場合は`crate`になる
pub fn shown_crate(module: &[String]) -> String {
    match crate_root(module) {
        [root] => root.trim_matches(['<', '>']).replace('.', "::"),
        _ => "crate".to_string(),
    }
}

/// 標準ライブラリか、ライブラリ`MyUtils`などの、エラーに表示する説明
pub fn describe_library(module: &[String]) -> String {
    if is_std(module) {
        "the standard library".to_string()
    } else {
        format!("the library `{}`", shown_crate(module))
    }
}

impl<'a> Program<'a> {
    /// `scope`のプログラムかライブラリで使える、ライブラリの名前
    pub fn library_names(&self, scope: &[String]) -> &[LibraryName] {
        let root = crate_root(scope).first().map_or("", String::as_str);
        self.libraries.get(root).map_or(&[], Vec::as_slice)
    }

    /// `segments`の先頭にある、`scope`で使えるライブラリの名前。長いものを優先する
    pub fn find_library(&self, scope: &[String], segments: &[String]) -> Option<&LibraryName> {
        let names = self.library_names(scope).iter();
        names
            .filter(|name| segments.starts_with(&name.segments))
            .max_by_key(|name| name.segments.len())
    }

    /// ライブラリの、最も外側のモジュール
    pub fn library_module(&self, name: &LibraryName) -> Option<Module<'a>> {
        self.find_namespace(slice::from_ref(&name.root))
    }

    /// `scope`で、`module`にある`name`を`use`で取り込むためのパス。
    /// 使っているライブラリの中だけで使われているライブラリのものは、取り込めないので`None`になる
    pub fn import_path(&self, module: &[String], name: &str, scope: &[String]) -> Option<String> {
        let root = crate_root(module);
        let shown_root = if root == crate_root(scope) {
            "crate".to_string()
        } else if is_std(module) {
            "std".to_string()
        } else {
            let mut names = self.library_names(scope).iter();
            let library = names.find(|library| root.first() == Some(&library.root))?;
            library.segments.join("::")
        };
        let segments = module[root.len()..].iter().map(String::as_str);
        let segments = [&*shown_root].into_iter().chain(segments).chain([name]);
        Some(segments.collect::<Vec<_>>().join("::"))
    }

    /// `scope`で、`self_ty`型に`of_trait`を実装してよいか。
    /// ライブラリが、他のライブラリの型に他のライブラリのトレイトを実装できると、同じ`impl`のある2つのライブラリを、
    /// 一緒に使えなくなる。プログラムは、他から使われることがないので、どの型にも実装できる
    pub fn can_implement(&self, self_ty: &Type, of_trait: &Type, scope: &[String]) -> bool {
        let is_library = self.is_library || !crate_root(scope).is_empty();
        if !is_library || is_std(scope) {
            return true;
        }
        let is_own = |path: &[String]| is_same_crate(path, scope);
        if matches!(of_trait, Type::Trait(path, ..) if is_own(path)) {
            return true;
        }
        let args = of_trait.type_args();
        let types = args.iter().map(RRType::get_type);
        for ty in [self_ty.clone()].into_iter().chain(types) {
            let ty = match ty {
                Type::Ptr(_, content) => content.get_type(),
                ty => ty,
            };
            match &ty {
                // `impl<T> From<Meters> for T`は、他のライブラリの型にも実装することになる
                Type::Param(_) => return false,
                Type::Dyn(of) if is_own(&of.path) => return true,
                ty if ty.definition_path().is_some_and(is_own) => return true,
                _ => (),
            }
        }
        false
    }
}
