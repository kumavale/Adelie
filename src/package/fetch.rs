//! パッケージの取得。ネットワークを使うのは、ここだけになる
//!
//! 一時的なディレクトリに作ったプロジェクトを、`dotnet restore`に渡す。取得したものは、NuGetのパッケージフォルダに入る。
//! パッケージに入っている、ビルドの時に実行される処理は、`dotnet restore`では実行されない

use crate::dotnet::assembly::OLDEST_DOTNET;
use crate::dotnet::{TempDir, find_dotnet, io_error, nuget_packages};
use crate::error::{Errors, Location, e0000, warning};
use crate::package::asset::{Asset, is_supported_rid};
use crate::package::installed::different_content;
use crate::package::json::Json;
use crate::package::lock::{self, LockedPackage};
use crate::package::manifest::{Dependency, MANIFEST, Manifest, at};
use crate::package::nuspec::Nuspec;
use crate::package::{installed_hash, is_valid_name, normalize_version, package_dir};
use std::cell::RefCell;
use std::path::Path;
use std::process::{Command, Stdio};
use std::{env, fs, slice};

/// 取得するためのプロジェクト。NuGetのメッセージには、拡張子を除いた名前が表示される
const PROJECT: &str = "adelie.toml.csproj";
/// Adelieのライブラリが持つファイル
const LIBRARY_MANIFEST: &str = "adelie/adelie.toml";
/// 開発する時に使うファイルや、説明の拡張子。プログラムの実行には必要ない
const DEVELOPMENT_EXTENSIONS: [&str; 8] = ["pdb", "lib", "a", "exp", "h", "xml", "txt", "md"];

/// `manifest`のパッケージを取得して、`adelie.lock`を書く。取得したパッケージを返す。
/// 利用者が直せるエラーと警告は、`errors`に報告する
pub fn fetch(manifest: &Manifest, errors: &RefCell<Errors>) -> Result<Vec<LockedPackage>, String> {
    let old = lock::load(&manifest.dir, errors)?.unwrap_or_default();
    if errors.borrow().any_deny() {
        return Ok(vec![]);
    }
    let mut packages = vec![];
    if manifest.dependencies.is_empty() {
        warning(
            Location::new(errors, &[]),
            &format!("no packages are written in `[dependencies]` of `{MANIFEST}`"),
        );
    } else {
        packages = restore(manifest, &old, errors)?;
    }
    if errors.borrow().any_deny() {
        return Ok(vec![]);
    }
    for package in packages.iter().filter(|package| package.license.is_none()) {
        let LockedPackage { name, version, .. } = package;
        warning(
            find(&manifest.dependencies, name, errors),
            &format!(
                "the license of `{name}` {version} is not specified: check it before you distribute the program"
            ),
        );
    }
    lock::save(&manifest.dir, &packages)?;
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
    manifest: &Manifest,
    old: &[LockedPackage],
    errors: &RefCell<Errors>,
) -> Result<Vec<LockedPackage>, String> {
    let root = nuget_packages().ok_or("could not find the home directory")?;
    let dir = create_project(&manifest.dependencies)?;
    let dotnet = find_dotnet()?;
    let mut command = Command::new(&dotnet);
    // `-nodeReuse:false`: 終わった後に、プロセスを残さない
    command
        .args(["restore", PROJECT, "-nologo", "-v:q", "-tl:off"])
        .arg("-nodeReuse:false")
        .current_dir(dir.path())
        .stdin(Stdio::null())
        // 設定ファイルで別の場所に変えていても、コンパイルする時に見つけられるようにする
        .env("NUGET_PACKAGES", &root)
        .env("DOTNET_CLI_UI_LANGUAGE", "en")
        .env("DOTNET_NOLOGO", "1")
        // `adelie fetch`を実行した利用者が、予想していないことをしないようにする
        .env("DOTNET_CLI_TELEMETRY_OPTOUT", "1")
        .env("DOTNET_CLI_WORKLOAD_UPDATE_NOTIFY_DISABLE", "1")
        .env("DOTNET_GENERATE_ASPNET_CERTIFICATE", "false");
    let output = command
        .output()
        .map_err(|e| format!("failed to run `{}`: {e}", dotnet.display()))?;
    let assets = fs::read_to_string(dir.path().join("obj").join("project.assets.json"));
    let assets = assets.ok().and_then(|text| Json::parse(&text));

    let mut packages = vec![];
    if output.status.success() {
        let Some(assets) = &assets else {
            return Err("failed to read the result of `dotnet restore`".to_string());
        };
        packages = read_packages(assets, &root, &manifest.dependencies, errors)?;
    }
    let logs = assets.as_ref().and_then(|assets| assets.get("logs"));
    let is_reported = report_logs(logs, &manifest.dependencies, errors);
    if !output.status.success() && !is_reported {
        return Err(format!(
            "failed to get the packages\n{}{}",
            String::from_utf8_lossy(&output.stdout).trim(),
            String::from_utf8_lossy(&output.stderr).trim(),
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

/// パッケージを使うプロジェクトを、一時的なディレクトリに作る。
/// 親のディレクトリにある設定を読み込むので、他の利用者がファイルを置けない、ホームディレクトリの中に作る
fn create_project(dependencies: &[Dependency]) -> Result<TempDir, String> {
    let home = env::home_dir().filter(|home| home.is_absolute());
    let parent = home
        .ok_or("could not find the home directory")?
        .join(".nuget");
    fs::create_dir_all(&parent).map_err(|e| io_error(&parent, e))?;
    let dir = TempDir::new(&parent)?;
    let references = dependencies
        .iter()
        .map(|Dependency { name, version }| {
            format!(
                "    <PackageReference Include=\"{}\" Version=\"{}\" />\n",
                name.text, version.text
            )
        })
        .collect::<String>();
    // .NET自身は、パッケージとして取得する必要がない
    let project = format!(
        "<Project Sdk=\"Microsoft.NET.Sdk\">
  <PropertyGroup>
    <TargetFramework>net{OLDEST_DOTNET}.0</TargetFramework>
    <DisableImplicitFrameworkReferences>true</DisableImplicitFrameworkReferences>
    <RestoreFallbackFolders>clear</RestoreFallbackFolders>
  </PropertyGroup>
  <ItemGroup>
{references}  </ItemGroup>
</Project>
"
    );
    let empty = "<Project />\n";
    // `dotnet`は、これらのファイルを親のディレクトリからも探すので、何もしないものを置いておく
    for (name, text) in [
        (PROJECT, project.as_str()),
        ("Directory.Build.props", empty),
        ("Directory.Build.targets", empty),
        ("Directory.Packages.props", empty),
        ("Directory.Build.rsp", ""),
        ("global.json", "{}\n"),
    ] {
        let path = dir.path().join(name);
        fs::write(&path, text).map_err(|e| io_error(&path, e))?;
    }
    Ok(dir)
}

/// NuGetが書いた`project.assets.json`から、使うパッケージを読み取る
fn read_packages(
    assets: &Json,
    root: &Path,
    dependencies: &[Dependency],
    errors: &RefCell<Errors>,
) -> Result<Vec<LockedPackage>, String> {
    let targets = assets.get("targets").map_or(&[][..], Json::entries);
    let [(_, target)] = targets else {
        return Err("failed to read the result of `dotnet restore`".to_string());
    };
    let mut packages = vec![];
    for (key, target) in target.entries() {
        let library = assets.get("libraries").and_then(|all| all.get(key));
        let (name, version) = key.split_once('/').unwrap_or((key, ""));
        let version = normalize_version(version).filter(|_| is_valid_name(name));
        let version = version.ok_or_else(|| format!("invalid package `{key}`"))?;
        let requested = dependencies
            .iter()
            .find(|dependency| dependency.name.text.eq_ignore_ascii_case(name));
        if let Some(Dependency { version: found, .. }) = requested
            && normalize_version(&found.text).as_ref() != Some(&version)
        {
            let at = at(found, errors);
            e0000(at, &format!("`{name}` {} is not found", found.text));
            at.help(&format!("the closest version is `{version}`"));
            continue;
        }
        let at = find(dependencies, name, errors);
        match read_package(name, &version, target, library, root) {
            Ok(package) => packages.push(LockedPackage {
                requested: requested.map(|dependency| dependency.version.text.clone()),
                ..package
            }),
            Err(reason) => e0000(at, &format!("`{name}` {version} {reason}")),
        }
        if let Some(file) = runtime_files(target).find_map(RuntimeFile::unusable_data) {
            let message = format!(
                "`{name}` {version} may not work: only libraries are copied next to the program, but it contains `{file}`"
            );
            warning(at, &message);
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
        .map_err(|e| format!("cannot be read: {}", io_error(&nuspec, e)))?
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
        if text("level") == "Error" {
            is_reported = true;
            e0000(at, &message);
        } else if !has_error {
            warning(at, &message);
        }
    }
    is_reported
}
