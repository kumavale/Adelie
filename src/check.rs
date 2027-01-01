//! プログラムを読み込んで、全ての誤りを見つけるまで。コマンドと、言語サーバーで使う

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
use crate::source::{self, EditedFiles, Source};
use crate::syntax::parser::{MainFunction, Parser};
use std::cell::RefCell;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::path::PathBuf;
use std::rc::Rc;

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
        let source = source::load(path, edited, errors).map_err(|e| Failure::file(path, &e))?;
        stop_if_reported(errors)?;
        let layout = Layout::find(path)?;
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
        let mut parser = Parser::new(&self.layout, &self.source, std_source, Rc::clone(errors));
        parser.use_libraries(&self.workspace, &self.libraries);
        parser.use_packages(self.package_files(AssetKind::Assembly).collect());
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
            }
        }
        let program = match catch_unwind(AssertUnwindSafe(|| parser.gen_ast(name))) {
            Ok(program) => program,
            Err(payload) if payload.is::<FatalError>() => return Err(Stop::Reported),
            Err(payload) => resume_unwind(payload),
        };
        stop_if_reported(errors)?;
        program.linked().map_err(Failure::clone)?;
        let il = gen_program(&program);
        stop_if_reported(errors)?;
        check_unused(&program);
        stop_if_reported(errors)?;
        Ok((program, il))
    }
}
