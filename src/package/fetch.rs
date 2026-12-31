//! パッケージの取得
//!
//! 一時的なディレクトリに作ったプロジェクトを、`dotnet restore`に渡す。取得したものは、NuGetのパッケージフォルダに入る。
//! パッケージに入っている、ビルドの時に実行される処理は、`dotnet restore`では実行されない

use crate::dotnet::{io_error, nuget_packages};
use crate::error::{Code, Errors, Failure, Location, report_error, warn};
use crate::package::asset::{Asset, is_supported_rid};
use crate::package::installed::different_content;
use crate::package::json::Json;
use crate::package::lock::{self, LockedPackage};
use crate::package::manifest::{Dependency, MANIFEST, at};
use crate::package::nuspec::Nuspec;
use crate::package::project::{PROJECT, Project};
use crate::package::version::normalize_version;
use crate::package::{installed_hash, is_valid_name, package_dir};
use std::cell::RefCell;
use std::path::Path;
use std::{fs, slice};

/// 終わった後に、プロセスを残さない
const NO_REUSE: &str = "-nodeReuse:false";
/// Adelieのライブラリが持つファイル
const LIBRARY_MANIFEST: &str = "adelie/adelie.toml";
/// 開発する時に使うファイルや、説明の拡張子。プログラムの実行には必要ない
const DEVELOPMENT_EXTENSIONS: [&str; 8] = ["pdb", "lib", "a", "exp", "h", "xml", "txt", "md"];

/// `dependencies`のパッケージを取得して、`dir`に`adelie.lock`を書く。取得したパッケージを返す。
/// 利用者が直せるエラーと警告は、`errors`に報告する
pub fn fetch(
    dir: &str,
    dependencies: &[Dependency],
    errors: &RefCell<Errors>,
) -> Result<Vec<LockedPackage>, Failure> {
    let old = lock::load(dir, errors)?.unwrap_or_default();
    if errors.borrow().any_deny() {
        return Ok(vec![]);
    }
    let mut packages = vec![];
    if dependencies.is_empty() {
        warn(
            Location::new(errors, &[]),
            Code::NothingToFetch,
            &format!("there is nothing to fetch, because no packages are written in `{MANIFEST}`"),
        );
    } else {
        packages = restore(dependencies, &old, errors)?;
    }
    if errors.borrow().any_deny() {
        return Ok(vec![]);
    }
    for package in packages.iter().filter(|package| package.license.is_none()) {
        let LockedPackage { name, version, .. } = package;
        warn(
            find(dependencies, name, errors),
            Code::UnknownLicense,
            &format!(
                "the license of `{name}` {version} is not specified: check it before you distribute the program"
            ),
        );
    }
    lock::save(dir, &packages)?;
    Ok(packages)
}

/// パッケージ`name`を書いた場所。別のパッケージが使っているだけの場合は、空になる
fn find<'a>(
    dependencies: &'a [Dependency],
    name: &str,
    errors: &'a RefCell<Errors>,
) -> Location<'a> {
    let found = dependencies
        .iter()
        .find(|dependency| dependency.name.text.eq_ignore_ascii_case(name));
    Location::new(
        errors,
        found.map_or(&[], |dependency| slice::from_ref(&dependency.name.token)),
    )
}

fn restore(
    dependencies: &[Dependency],
    old: &[LockedPackage],
    errors: &RefCell<Errors>,
) -> Result<Vec<LockedPackage>, Failure> {
    let root = nuget_packages().ok_or(Failure::new(
        Code::MissingTool,
        "could not find the home directory",
    ))?;
    let project = Project::new(dependencies)?;
    let output = project.run(
        "restore",
        &[PROJECT, "-nologo", "-v:q", "-tl:off", NO_REUSE],
    )?;
    let assets = fs::read_to_string(project.path().join("obj").join("project.assets.json"));
    let assets = assets.ok().and_then(|text| Json::parse(&text));

    let mut packages = vec![];
    if output.status.success() {
        let Some(assets) = &assets else {
            return Err(Failure::new(
                Code::NuGetProblem,
                "failed to read the result of `dotnet restore`",
            ));
        };
        packages = read_packages(assets, &root, dependencies, errors)?;
    }
    let logs = assets.as_ref().and_then(|assets| assets.get("logs"));
    let is_reported = report_logs(logs, dependencies, errors);
    if !output.status.success() && !is_reported {
        return Err(Failure::new(
            Code::NuGetProblem,
            format!(
                "failed to get the packages\n{}{}",
                String::from_utf8_lossy(&output.stdout).trim(),
                String::from_utf8_lossy(&output.stderr).trim(),
            ),
        ));
    }
    for package in &packages {
        let is_replaced = |old: &&LockedPackage| {
            old.name.eq_ignore_ascii_case(&package.name)
                && old.version == package.version
                && old.hash != package.hash
        };
        if let Some(old) = old.iter().find(is_replaced) {
            let dir = package_dir(&root, &old.name, &old.version);
            return Err(different_content(old, &dir));
        }
    }
    Ok(packages)
}

/// NuGetが書いた`project.assets.json`から、使うパッケージを読み取る
fn read_packages(
    assets: &Json,
    root: &Path,
    dependencies: &[Dependency],
    errors: &RefCell<Errors>,
) -> Result<Vec<LockedPackage>, Failure> {
    let targets = assets.get("targets").map_or(&[][..], Json::entries);
    let [(_, target)] = targets else {
        return Err(Failure::new(
            Code::NuGetProblem,
            "failed to read the result of `dotnet restore`",
        ));
    };
    let mut packages = vec![];
    for (key, target) in target.entries() {
        let library = assets.get("libraries").and_then(|all| all.get(key));
        let (name, version) = key.split_once('/').unwrap_or((key, ""));
        let version = normalize_version(version).filter(|_| is_valid_name(name));
        let version = version
            .ok_or_else(|| Failure::new(Code::NuGetProblem, format!("invalid package `{key}`")))?;
        let requested = dependencies
            .iter()
            .find(|dependency| dependency.name.text.eq_ignore_ascii_case(name));
        if let Some(Dependency { version: found, .. }) = requested
            && normalize_version(&found.text).as_ref() != Some(&version)
        {
            let at = at(found, errors);
            report_error(
                at,
                Code::PackageNotFound,
                &format!("`{name}` {} is not found", found.text),
            );
            at.help(&format!("the closest version is `{version}`"));
            continue;
        }
        let at = find(dependencies, name, errors);
        match read_package(name, &version, target, library, root) {
            Ok(package) => packages.push(LockedPackage {
                requested: requested.map(|dependency| dependency.version.text.clone()),
                ..package
            }),
            Err(reason) => report_error(
                at,
                Code::UnsupportedPackage,
                &format!("`{name}` {version} {reason}"),
            ),
        }
        if let Some(file) = runtime_files(target).find_map(RuntimeFile::unusable_data) {
            let message = format!(
                "`{name}` {version} may not work: only libraries are copied next to the program, but it contains `{file}`"
            );
            warn(at, Code::UnsupportedPackage, &message);
        }
    }
    Ok(packages)
}

/// パッケージの`runtimes`に入っている、特定のOSのためのファイル
struct RuntimeFile<'a> {
    path: &'a str,
    is_native: bool,
}

impl<'a> RuntimeFile<'a> {
    /// .NET以外のファイルは、ライブラリだけを使う
    fn is_usable(&self) -> bool {
        !self.is_native || Asset::find(self.path).is_some()
    }

    /// 使わないファイルのうち、実行する時に必要かもしれないもの
    fn unusable_data(self) -> Option<&'a str> {
        let extension = Path::new(self.path).extension().unwrap_or_default();
        let is_for_development = DEVELOPMENT_EXTENSIONS
            .iter()
            .any(|other| extension.eq_ignore_ascii_case(other));
        let is_unused = !self.is_usable() && !is_for_development && !self.path.ends_with("/_._");
        is_unused.then_some(self.path)
    }
}

/// Adelieのプログラムを実行できるOSのためのファイル
fn runtime_files(target: &Json) -> impl Iterator<Item = RuntimeFile<'_>> {
    let files = target.get("runtimeTargets");
    let files = files.map_or(&[][..], Json::entries).iter();
    files.filter_map(|(path, file)| {
        let text = |key| file.get(key).and_then(Json::as_str);
        let is_native = match text("assetType")? {
            "native" => true,
            "runtime" => false,
            // 翻訳したメッセージ
            _ => return None,
        };
        is_supported_rid(text("rid")?).then_some(RuntimeFile { path, is_native })
    })
}

/// 使えないパッケージの場合は、その理由を返す
fn read_package(
    name: &str,
    version: &str,
    target: &Json,
    library: Option<&Json>,
    root: &Path,
) -> Result<LockedPackage, String> {
    let all_files = library.and_then(|library| library.get("files"));
    let mut all_files = all_files.map_or(&[][..], Json::items).iter();
    if all_files.any(|file| file.as_str().is_some_and(|file| file == LIBRARY_MANIFEST)) {
        return Err("is a library written in Adelie, which is not supported yet".to_string());
    }
    let frameworks = target.get("frameworkReferences");
    let mut frameworks = frameworks.map_or(&[][..], Json::items).iter();
    let other = frameworks.find_map(|framework| {
        let framework = framework.as_str()?;
        (framework != "Microsoft.NETCore.App").then_some(framework)
    });
    if let Some(framework) = other {
        return Err(format!("requires `{framework}`, which is not supported"));
    }
    let files = target.get("runtime").map_or(&[][..], Json::entries).iter();
    let runtime_files = runtime_files(target).filter(RuntimeFile::is_usable);
    let files = files
        .map(|(path, _)| path.as_str())
        .chain(runtime_files.map(|file| file.path))
        // `lib/net8.0/_._`は、使うファイルがないことを表す
        .filter(|path| !path.ends_with("/_._"))
        .map(String::from)
        .collect::<Vec<_>>();
    if let Some(file) = files.iter().find(|file| Asset::find(file).is_none()) {
        return Err(format!("contains `{file}`, which is not supported"));
    }
    let dir = package_dir(root, name, version);
    let hash =
        installed_hash(&dir).ok_or_else(|| format!("is not installed in `{}`", dir.display()))?;
    let nuspec = dir.join(name.to_ascii_lowercase() + ".nuspec");
    let license = Nuspec::load(&nuspec)
        .map_err(|e| format!("cannot be read: {}", io_error(&nuspec, e).message))?
        .license;
    Ok(LockedPackage {
        name: name.to_string(),
        version: version.to_string(),
        requested: None,
        hash,
        license: license.map(|license| license.to_text()),
        files,
    })
}

/// NuGetのエラーと警告を報告する。エラーを報告したかを返す
fn report_logs(logs: Option<&Json>, dependencies: &[Dependency], errors: &RefCell<Errors>) -> bool {
    // 既に、もっと分かりやすいエラーを報告した場合は、同じことについての警告を表示しない
    let has_error = errors.borrow().any_deny();
    let mut is_reported = false;
    for log in logs.map_or(&[][..], Json::items) {
        let text = |key| log.get(key).and_then(Json::as_str).unwrap_or_default();
        let message = text("message");
        let message = message
            .strip_prefix("Warning As Error: ")
            .unwrap_or(message);
        let lines = message.lines().map(str::trim_end).collect::<Vec<_>>();
        let message = format!("{} ({})", lines.join("\n"), text("code"));
        let at = find(dependencies, text("libraryId"), errors);
        let code = match text("code") {
            "NU1101" | "NU1102" | "NU1103" => Code::PackageNotFound,
            "NU1202" | "NU1213" => Code::UnsupportedPackage,
            _ => Code::NuGetProblem,
        };
        if text("level") == "Error" {
            is_reported = true;
            report_error(at, code, &message);
        } else if !has_error {
            warn(at, code, &message);
        }
    }
    is_reported
}
