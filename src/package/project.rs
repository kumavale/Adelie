//! `dotnet`コマンドで、NuGetを使うためのプロジェクト。ネットワークを使うのは、ここだけになる

use crate::dotnet::assembly::OLDEST_DOTNET;
use crate::dotnet::{TempDir, find_dotnet, io_error, nuget_packages};
use crate::error::{Code, Failure};
use crate::package::manifest::Dependency;
use std::path::Path;
use std::process::{Command, Output, Stdio};
use std::{env, fs};

/// プロジェクトのファイル。NuGetのメッセージには、拡張子を除いた名前が表示される
pub const PROJECT: &str = "adelie.toml.csproj";

pub struct Project {
    dir: TempDir,
}

impl Project {
    /// パッケージを使うプロジェクトを、一時的なディレクトリに作る。
    /// 親のディレクトリにある設定を読み込むので、他の利用者がファイルを置けない、ホームディレクトリの中に作る
    pub fn new(dependencies: &[Dependency]) -> Result<Self, Failure> {
        let home = env::home_dir().filter(|home| home.is_absolute());
        let parent = home
            .ok_or(Failure::new(
                Code::MissingTool,
                "could not find the home directory",
            ))?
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
        Ok(Project { dir })
    }

    pub fn path(&self) -> &Path {
        self.dir.path()
    }

    /// プロジェクトのディレクトリで、`dotnet {command} {args}`を実行する
    pub fn run(&self, command: &str, args: &[&str]) -> Result<Output, Failure> {
        let packages = nuget_packages().ok_or(Failure::new(
            Code::MissingTool,
            "could not find the home directory",
        ))?;
        let dotnet = find_dotnet()?;
        Command::new(&dotnet)
            .args(command.split(' '))
            .args(args)
            .current_dir(self.path())
            .stdin(Stdio::null())
            // 設定ファイルで別の場所に変えていても、コンパイルする時に見つけられるようにする
            .env("NUGET_PACKAGES", &packages)
            .env("DOTNET_CLI_UI_LANGUAGE", "en")
            .env("DOTNET_NOLOGO", "1")
            // コマンドを実行した利用者が、予想していないことをしないようにする
            .env("DOTNET_CLI_TELEMETRY_OPTOUT", "1")
            .env("DOTNET_CLI_WORKLOAD_UPDATE_NOTIFY_DISABLE", "1")
            .env("DOTNET_GENERATE_ASPNET_CERTIFICATE", "false")
            .output()
            .map_err(|e| {
                Failure::new(
                    Code::MissingTool,
                    format!("failed to run `{}`: {e}", dotnet.display()),
                )
            })
    }
}
