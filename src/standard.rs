//! Adelieの標準ライブラリ。`library/std`にあるソースを、コンパイラに埋め込む
//!
//! 毎回、構文解析までを行い、型検査とコード生成は、使ったものだけに行う

/// 標準ライブラリの、最も外側のモジュールの名前。
/// 識別子には使えない文字を含むので、プログラムに書いた`std`という名前のモジュールとは重ならない
pub const STD_MODULE: &str = "<std>";

/// `path`が、標準ライブラリのソースか。区切りは`/`で書く。普通のプログラムでは使えない書き方を含む
pub fn is_source(path: &str) -> bool {
    (FILES.iter()).any(|(file, _)| path.ends_with(&format!("/library/{file}")))
}

/// 埋め込んだファイルのパスと内容。最初のファイルから、`mod foo;`で読み込む
pub const FILES: &[(&str, &str)] = &[
    ("std/mod.ad", include_str!("../library/std/mod.ad")),
    ("std/any.ad", include_str!("../library/std/any.ad")),
    ("std/array.ad", include_str!("../library/std/array.ad")),
    ("std/boxed.ad", include_str!("../library/std/boxed.ad")),
    ("std/builtin.ad", include_str!("../library/std/builtin.ad")),
    ("std/clone.ad", include_str!("../library/std/clone.ad")),
    ("std/cmp.ad", include_str!("../library/std/cmp.ad")),
    (
        "std/collections.ad",
        include_str!("../library/std/collections.ad"),
    ),
    ("std/convert.ad", include_str!("../library/std/convert.ad")),
    ("std/default.ad", include_str!("../library/std/default.ad")),
    ("std/embed.ad", include_str!("../library/std/embed.ad")),
    ("std/env.ad", include_str!("../library/std/env.ad")),
    (
        "std/exception.ad",
        include_str!("../library/std/exception.ad"),
    ),
    ("std/float.ad", include_str!("../library/std/float.ad")),
    ("std/fmt.ad", include_str!("../library/std/fmt.ad")),
    ("std/fs.ad", include_str!("../library/std/fs.ad")),
    ("std/hash.ad", include_str!("../library/std/hash.ad")),
    ("std/http.ad", include_str!("../library/std/http.ad")),
    ("std/integer.ad", include_str!("../library/std/integer.ad")),
    ("std/io.ad", include_str!("../library/std/io.ad")),
    ("std/iter.ad", include_str!("../library/std/iter.ad")),
    ("std/json.ad", include_str!("../library/std/json.ad")),
    ("std/marker.ad", include_str!("../library/std/marker.ad")),
    ("std/mem.ad", include_str!("../library/std/mem.ad")),
    ("std/net.ad", include_str!("../library/std/net.ad")),
    ("std/ops.ad", include_str!("../library/std/ops.ad")),
    ("std/option.ad", include_str!("../library/std/option.ad")),
    ("std/path.ad", include_str!("../library/std/path.ad")),
    ("std/prelude.ad", include_str!("../library/std/prelude.ad")),
    ("std/process.ad", include_str!("../library/std/process.ad")),
    ("std/random.ad", include_str!("../library/std/random.ad")),
    ("std/regex.ad", include_str!("../library/std/regex.ad")),
    ("std/result.ad", include_str!("../library/std/result.ad")),
    ("std/rt.ad", include_str!("../library/std/rt.ad")),
    ("std/shared.ad", include_str!("../library/std/shared.ad")),
    ("std/slice.ad", include_str!("../library/std/slice.ad")),
    ("std/str.ad", include_str!("../library/std/str.ad")),
    ("std/sync.ad", include_str!("../library/std/sync.ad")),
    ("std/text.ad", include_str!("../library/std/text.ad")),
    ("std/thread.ad", include_str!("../library/std/thread.ad")),
    ("std/time.ad", include_str!("../library/std/time.ad")),
    ("std/vec.ad", include_str!("../library/std/vec.ad")),
    ("std/webview.ad", include_str!("../library/std/webview.ad")),
];

/// Windowsだけで使えるモジュールか。
/// Windows Formsを使っていて、Windows以外の.NET SDKには、その型の情報が含まれていないので、コンパイルもできない
pub fn is_windows_only(module: &[String]) -> bool {
    is_std(module) && module[1..] == ["webview"]
}

/// `&[T]`を表す構造体の名前と、それがあるモジュール
pub const SLICE: &str = "Slice";
pub const SLICE_MODULE: &str = "slice";

/// 中身がコンパイラにあるものを、`#[builtin]`で宣言しているファイル
pub const BUILTIN_FILE: &str = "std/builtin.ad";
pub const ARRAY_FILE: &str = "std/array.ad";
pub const BOX_FILE: &str = "std/boxed.ad";
pub const SHARED_FILE: &str = "std/shared.ad";
pub const VEC_FILE: &str = "std/vec.ad";

/// 標準ライブラリの中のモジュールか
pub fn is_std(module: &[String]) -> bool {
    module.first().is_some_and(|name| name == STD_MODULE)
}

#[cfg(test)]
mod tests {
    use super::{FILES, is_windows_only};
    use crate::codegen::item::gen_program;
    use crate::error::Errors;
    use crate::package::layout::Layout;
    use crate::program::Program;
    use crate::program::namespace::Module;
    use crate::program::resolve::Def;
    use crate::source::{self, EditedFiles};
    use crate::syntax::parser::Parser;
    use std::cell::RefCell;
    use std::path::Path;
    use std::rc::Rc;

    /// 今のOSの.NET SDKではコンパイルできないモジュールを取り除く
    fn remove_unavailable(program: &mut Program) {
        if program
            .library()
            .unwrap()
            .assemblies()
            .has_windows_desktop()
        {
            return;
        }
        (program.std_module().borrow_mut().children)
            .retain(|child| !is_windows_only(&child.borrow().path));
        (program.trait_impls).change(|impls| impls.retain(|im| !is_windows_only(&im.scope)));
    }

    /// 使っていないものも含めて、全てを使ったことにする
    fn reach_all<'a>(program: &Program<'a>, module: &Module<'a>) {
        let module = module.borrow();
        program.load_std(&module.path);
        for tr in &module.traits {
            program.reach_trait(tr);
            tr.functions
                .iter()
                .filter(|func| func.is_final)
                .for_each(|func| program.reach_final(tr, func));
        }
        module
            .enums
            .iter()
            .for_each(|ed| program.reach(&Def::Enum(Rc::clone(ed))));
        module
            .functions
            .iter()
            .for_each(|func| program.reach(&Def::Fn(Rc::clone(func))));
        for cl in &module.classes {
            program.reach(&Def::Class(Rc::clone(cl)));
            let funcs = cl
                .borrow()
                .impls
                .iter()
                .flat_map(|im| im.functions.clone())
                .collect::<Vec<_>>();
            funcs
                .into_iter()
                .for_each(|func| program.reach(&Def::AssociatedFn(Rc::clone(cl), func)));
        }
        let extensions = program.extensions.iter().flat_map(|im| &im.functions);
        extensions.for_each(|func| program.reach(&Def::Fn(Rc::clone(func))));
        module
            .children
            .iter()
            .for_each(|child| reach_all(program, child));
    }

    /// `path`のプログラムを解析して、`f`で調べる。エラーがないことも確認する
    fn check(path: &str, f: impl FnOnce(&mut Program)) {
        let errors = Rc::new(RefCell::new(Errors::new()));
        let path = Path::new(env!("CARGO_MANIFEST_DIR")).join(path);
        let source =
            source::load(path.to_str().unwrap(), &EditedFiles::default(), &errors).unwrap();
        let std_source = source::load_std(&errors);
        let layout = Layout::of_file(&source.file.path);
        f(&mut Parser::new(&layout, &source, &std_source, Rc::clone(&errors)).gen_ast("main"));
        errors.borrow().display(false);
        assert!(!errors.borrow().any_deny());
    }

    /// 普段は使ったものだけを調べるので、ここで全体を調べる
    #[test]
    fn compiles() {
        check("examples/fizzbuzz/src/main.ad", |program| {
            remove_unavailable(program);
            program.check_imports_of(&program.std_module());
            reach_all(program, &program.std_module());
            program.check_traits(true);
            program
                .trait_impls
                .iter()
                .for_each(|im| program.reach_impl(im));
            gen_program(program);
        });
    }

    /// .NETの全てのアセンブリを読むと時間がかかるので、よく使う機能だけのプログラムでは読まない
    #[test]
    fn common_programs_read_few_assemblies() {
        for name in ["fizzbuzz", "calculator", "word_count"] {
            check(&format!("examples/{name}/src/main.ad"), |program| {
                gen_program(program);
                let library = program.loaded_library().unwrap();
                assert!(!library.assemblies().is_all_read(), "{name}");
            });
        }
    }

    #[test]
    fn all_files_are_listed() {
        fn visit(dir: &Path, name: &str, files: &mut Vec<String>) {
            for entry in dir.read_dir().unwrap() {
                let entry = entry.unwrap();
                let name = format!("{name}/{}", entry.file_name().to_str().unwrap());
                if entry.path().is_dir() {
                    visit(&entry.path(), &name, files);
                } else {
                    files.push(name);
                }
            }
        }
        let mut files = vec![];
        visit(
            &Path::new(env!("CARGO_MANIFEST_DIR")).join("library/std"),
            "std",
            &mut files,
        );
        files.sort();
        let mut listed = FILES
            .iter()
            .map(|(path, _)| path.to_string())
            .collect::<Vec<_>>();
        listed.sort();
        assert_eq!(files, listed);
    }
}
