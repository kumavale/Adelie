//! `adelie fetch`で取得したパッケージ。ネットワークは使わない

use crate::dotnet::{nuget_packages, runtime_identifier};
use crate::error::{Code, Errors, Failure};
use crate::network::check_links;
use crate::package::asset::{self, AssetKind};
use crate::package::lock::{self, LOCK, LockedPackage};
use crate::package::manifest::{Dependency, MANIFEST};
use crate::package::{installed_hash, package_dir};
use std::cell::RefCell;
use std::path::PathBuf;

/// インストールされているパッケージ
#[derive(Debug)]
pub struct Package {
    pub locked: LockedPackage,
    pub dir: PathBuf,
}

impl Package {
    /// 使っているOSとCPUで使うファイル
    pub fn files(&self, kind: AssetKind) -> impl Iterator<Item = PathBuf> {
        asset::select(&self.locked.files, kind, &runtime_identifier())
            .into_iter()
            .map(|file| self.dir.join(file))
    }
}

/// `dependencies`のパッケージと、それが使うパッケージ。`dir`は、`adelie.lock`があるディレクトリ。
/// `adelie.lock`の誤りは、`errors`に報告する
pub fn load(
    dir: &str,
    dependencies: &[Dependency],
    errors: &RefCell<Errors>,
) -> Result<Vec<Package>, Failure> {
    if dependencies.is_empty() {
        return Ok(vec![]);
    }
    let run_fetch = "run `adelie fetch` to get the packages";
    let Some(locked) = lock::load(dir, errors)? else {
        return Err(Failure::new(
            Code::OutdatedLock,
            format!("`{LOCK}` is not found: {run_fetch}"),
        ));
    };
    if errors.borrow().any_deny() {
        return Ok(vec![]);
    }
    if !is_latest(dependencies, &locked) {
        return Err(Failure::new(
            Code::OutdatedLock,
            format!("`{MANIFEST}` was changed after `{LOCK}` was written: {run_fetch}"),
        ));
    }
    let root = nuget_packages().ok_or(Failure::new(
        Code::MissingTool,
        "could not find the home directory",
    ))?;
    let find = |locked: LockedPackage| {
        let LockedPackage { name, version, .. } = &locked;
        let dir = package_dir(&root, name, version);
        check_links(&dir).map_err(|e| Failure::file(dir.display(), &e))?;
        match installed_hash(&dir) {
            None => Err(Failure::new(
                Code::OutdatedLock,
                format!("the package `{name}` {version} is not installed: {run_fetch}"),
            )),
            Some(hash) if hash != locked.hash => Err(different_content(&locked, &dir)),
            Some(_) => Ok(Package { locked, dir }),
        }
    };
    locked.into_iter().map(find).collect()
}

/// `adelie.lock`を作った後に、`adelie.toml`のパッケージが変わっていないか
fn is_latest(dependencies: &[Dependency], locked: &[LockedPackage]) -> bool {
    let requested = locked
        .iter()
        .filter_map(|package| Some((&package.name, package.requested.as_ref()?)))
        .collect::<Vec<_>>();
    requested.len() == dependencies.len()
        && dependencies.iter().all(|dependency| {
            requested.iter().any(|(name, version)| {
                name.eq_ignore_ascii_case(&dependency.name.text)
                    && **version == dependency.version.text
            })
        })
}

/// インストールされているパッケージの内容が、`adelie.lock`に記録したものと違うというエラー
pub fn different_content(locked: &LockedPackage, dir: &std::path::Path) -> Failure {
    let LockedPackage { name, version, .. } = locked;
    Failure::new(
        Code::ChangedPackage,
        format!(
            "the content of the package `{name}` {version} is different from the one recorded in `{LOCK}`\n\
         it may have been replaced by someone. If you trust the installed one, delete `{LOCK}`, and run `adelie fetch`\n\
         otherwise, delete `{}`, and run `adelie fetch`",
            dir.display()
        ),
    )
}
