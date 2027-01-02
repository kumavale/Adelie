//! プログラムを読み込んで、全ての誤りを見つけるまで。コマンドと、言語サーバーで使う

use crate::analysis::tolerant::infer;
use crate::analysis::unused::check_unused;
use crate::codegen::il::Il;
use crate::codegen::item::gen_program;
use crate::error::{Errors, Failure, FatalError};
use crate::package::asset::AssetKind;
use crate::package::installed::{self, Package};
use crate::package::layout::Layout;
use crate::package::manifest::Manifest;
use crate::package::workspace::Workspace;
use crate::program::Program;
use crate::program::krate::shown_crate;
use crate::program::names::Focus;
use crate::source::{self, EditedFiles, Source};
use crate::syntax::parser::{MainFunction, Parser};
use std::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::PathBuf;
use std::rc::Rc;
use std::slice;

/// 途中でやめた理由
#[derive(Debug)]
pub enum Stop {
    /// プログラムに誤りがある。`errors`に報告してある
    Reported,
    /// ソースの中の場所がない誤り
    Failed(Failure),
}

impl From<Failure> for Stop {
    fn from(failure: Failure) -> Self {
        Stop::Failed(failure)
    }
}

/// 何のために調べるか
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Purpose {
    /// 実行できるものを出力する
    Build,
    Test,
    Check,
    /// エディタに表示する。テストの誤りも見つける
    Edit(MainFunction),
}

/// 字句解析まで行った、プログラムとライブラリの全てのファイル
#[derive(Debug)]
pub struct Sources {
    pub layout: Layout,
    pub source: Source,
    workspace: Workspace,
    /// `workspace.libraries`と同じ順番に並べたもの
    pub libraries: Vec<Source>,
    pub packages: Vec<Package>,
}

fn stop_if_reported(errors: &RefCell<Errors>) -> Result<(), Stop> {
    if errors.borrow().any_deny() {
        return Err(Stop::Reported);
    }
    Ok(())
}

impl Sources {
    /// `path`は、最初のファイル
    pub fn load(
        path: &str,
        edited: &EditedFiles,
        errors: &Rc<RefCell<Errors>>,
    ) -> Result<Self, Stop> {
        let layout = Layout::find(path)?;
        let source = source::load(&layout, edited, errors).map_err(|e| Failure::file(path, &e))?;
        stop_if_reported(errors)?;
        let manifest = match &layout.project {
            Some(project) => Manifest::load(project, errors)?,
            None => None,
        };
        let workspace = Workspace::load(manifest.as_ref(), errors);
        stop_if_reported(errors)?;
        let packages = installed::load(layout.dir(), &workspace.packages, errors)?;
        let libraries = workspace.load_sources(edited, errors)?;
        stop_if_reported(errors)?;
        Ok(Sources {
            layout,
            source,
            workspace,
            libraries,
            packages,
        })
    }

    /// `load`と同じ。ただし、誤りがあっても報告せずに、読み込めるものだけを読み込む
    pub fn load_broken(path: &str, edited: &EditedFiles) -> Result<Self, Failure> {
        let errors = RefCell::new(Errors::new());
        let source = source::load_broken(path, edited).map_err(|e| Failure::file(path, &e))?;
        let layout = Layout::find(path)?;
        let manifest = (layout.project.as_ref())
            .and_then(|project| Manifest::load(project, &errors).ok().flatten());
        let mut workspace = Workspace::load(manifest.as_ref(), &errors);
        let packages = installed::load(layout.dir(), &workspace.packages, &errors);
        let libraries = workspace.load_broken_sources(edited).unwrap_or_else(|_| {
            workspace = Workspace::default();
            vec![]
        });
        Ok(Sources {
            layout,
            source,
            workspace,
            libraries,
            packages: packages.unwrap_or_default(),
        })
    }

    /// パッケージに入っているファイル
    pub fn package_files(&self, kind: AssetKind) -> impl Iterator<Item = PathBuf> {
        (self.packages.iter()).flat_map(move |package| package.files(kind))
    }

    /// 構文と型などを調べる。`name`は、出力するアセンブリの名前。警告だけの場合は、`errors`に報告して、`Ok`を返す
    pub fn check<'a>(
        &'a self,
        std_source: &'a Source,
        name: &str,
        purpose: Purpose,
        errors: &Rc<RefCell<Errors>>,
    ) -> Result<(Program<'a>, Il), Stop> {
        let mut parser = self.parser(std_source, errors);
        match purpose {
            Purpose::Build => (),
            Purpose::Test => {
                parser.include_tests();
                parser.set_main(MainFunction::Optional);
            }
            Purpose::Check => parser.set_main(MainFunction::RequiredInProgram),
            Purpose::Edit(main) => {
                parser.include_tests();
                parser.set_main(main);
                parser.record_names();
            }
        }
        let program = gen_ast(&mut parser, name).ok_or(Stop::Reported)?;
        stop_if_reported(errors)?;
        program.linked().map_err(Failure::clone)?;
        let il = gen_program(&program);
        stop_if_reported(errors)?;
        check_unused(&program);
        stop_if_reported(errors)?;
        Ok((program, il))
    }

    /// 誤りのあるプログラムの、分かる部分の型を決める。構文が複雑すぎて読めない場合などは`None`。
    /// `focus`がある場合は、その位置に関係するものだけを調べる
    pub fn inspect<'a>(
        &'a self,
        std_source: &'a Source,
        focus: Option<&Focus>,
    ) -> Option<Program<'a>> {
        let mut parser = self.parser(std_source, &Rc::new(RefCell::new(Errors::new())));
        parser.include_tests();
        parser.set_main(MainFunction::Optional);
        parser.set_tolerant();
        parser.record_names();
        if let Some(focus) = focus {
            parser.set_focus(focus);
        }
        let program = gen_ast(&mut parser, "main")?;
        program.linked().ok()?;
        let focused = focus.and(program.names.as_ref());
        let focused = focused.map(|names| names.borrow().focused.clone());
        infer(&program, focused.as_deref());
        Some(program)
    }

    /// プログラムと、それが使うライブラリの最初のファイルと、その最も外側のモジュールのパス
    pub fn roots(&self) -> impl Iterator<Item = (&Source, Vec<String>)> {
        let libraries = self.workspace.libraries.iter().zip(&self.libraries);
        let libraries = libraries
            .map(|(library, source)| (source, vec![shown_crate(slice::from_ref(&library.root))]));
        [(&self.source, vec![])].into_iter().chain(libraries)
    }

    /// `roots`と、標準ライブラリ
    pub fn roots_with<'a>(
        &'a self,
        std_source: &'a Source,
    ) -> impl Iterator<Item = (&'a Source, Vec<String>)> {
        let of_std = (std_source, vec!["std".to_string()]);
        self.roots().chain([of_std])
    }

    fn parser<'a>(&'a self, std_source: &'a Source, errors: &Rc<RefCell<Errors>>) -> Parser<'a> {
        let mut parser = Parser::new(&self.layout, &self.source, std_source, Rc::clone(errors));
        parser.use_libraries(&self.workspace, &self.libraries);
        parser.use_packages(self.package_files(AssetKind::Assembly).collect());
        parser
    }
}

/// 続けられない誤りがある場合は、`None`
fn gen_ast<'a>(parser: &mut Parser<'a>, name: &str) -> Option<Program<'a>> {
    match catch_unwind(AssertUnwindSafe(|| parser.gen_ast(name))) {
        Ok(program) => Some(program),
        Err(payload) if payload.is::<FatalError>() => None,
        Err(payload) => resume_unwind(payload),
    }
}
