//! `adelie.toml`に書いたNuGetのパッケージを使うプログラム。
//! ネットワークは使わずに、テストの中で作ったパッケージを、ディレクトリから取得する

mod nupkg;

use super::{ilasm, output_dir, run};
use std::env::consts::{DLL_PREFIX, DLL_SUFFIX, EXE_SUFFIX};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

const MIT: &str = "<license type=\"expression\">MIT</license>";
const DOTNET: &str = "[System.Runtime]System.Object";

/// 他のテストと分けた、パッケージの配布元と、利用者のディレクトリ
struct Env {
    dir: PathBuf,
}

impl Env {
    fn new(test: &str) -> Self {
        let dir = output_dir("package").join(test);
        let _ = fs::remove_dir_all(&dir);
        for name in ["feed", "home", "app/src", "il"] {
            fs::create_dir_all(dir.join(name)).unwrap();
        }
        let env = Env { dir };
        let config = format!(
            "<configuration><packageSources><clear /><add key=\"feed\" value=\"{}\" /></packageSources></configuration>",
            env.dir.join("feed").display()
        );
        fs::write(env.dir.join("home/nuget.config"), config).unwrap();
        env
    }

    /// `name.dll`の内容。`class`は、中のクラス。`references`は、使うアセンブリ
    fn assemble(&self, name: &str, version: &str, references: &[&str], class: &str) -> Vec<u8> {
        let references = references.iter();
        let references = references.map(|name| format!(".assembly extern '{name}' {{}}\n"));
        let il = format!(
            ".assembly extern System.Runtime {{}}\n{}.assembly '{name}' {{ .ver {version} }}\n{class}",
            references.collect::<String>()
        );
        let dir = self.dir.join("il");
        fs::write(dir.join(format!("{name}.il")), il).unwrap();
        run(Command::new(ilasm())
            .args(["-QUIET", "-NOLOGO", "-DLL"])
            .args([&format!("-OUTPUT={name}.dll"), &format!("{name}.il")])
            .current_dir(&dir));
        fs::read(dir.join(format!("{name}.dll"))).unwrap()
    }

    fn pack(&self, id: &str, version: &str, metadata: &str, files: &[(&str, &[u8])]) {
        let path = self.dir.join("feed").join(format!("{id}.{version}.nupkg"));
        fs::write(path, nupkg::pack(id, version, metadata, files)).unwrap();
    }

    /// 何もしない`name.dll`だけのパッケージ
    fn pack_empty(&self, id: &str, version: &str, metadata: &str) {
        let name = id.replace('.', "-");
        let dll = self.assemble(&name, "1:0:0:0", &[], "");
        let path = format!("lib/net8.0/{name}.dll");
        self.pack(id, version, metadata, &[(&path, &dll)]);
    }

    fn app(&self) -> PathBuf {
        self.dir.join("app")
    }

    /// `[dependencies]`に`dependencies`を書いた`adelie.toml`
    fn write_manifest(&self, dependencies: &str) {
        let manifest = format!("[dependencies]\n{dependencies}");
        fs::write(self.app().join("adelie.toml"), manifest).unwrap();
    }

    /// 終了コードが`status`になることを確認して、標準出力とエラー出力を返す
    #[track_caller]
    fn adelie(&self, args: &[&str], status: i32) -> (String, String) {
        self.adelie_in(&self.app(), args, status)
    }

    /// `adelie`と同じ。ただし、`dir`で実行する
    fn adelie_in(&self, dir: &Path, args: &[&str], status: i32) -> (String, String) {
        let home = self.dir.join("home");
        let output = Command::new(env!("CARGO_BIN_EXE_adelie"))
            .args(args)
            .current_dir(dir)
            .stdin(Stdio::null())
            .env("ADELIE_ILASM", ilasm())
            .env("NUGET_PACKAGES", self.dir.join("packages"))
            .envs(["HOME", "USERPROFILE", "DOTNET_CLI_HOME"].map(|name| (name, &home)))
            .env("NO_COLOR", "1")
            .output()
            .unwrap();
        let text = |output: &[u8]| String::from_utf8_lossy(output).replace("\r\n", "\n");
        let (stdout, stderr) = (text(&output.stdout), text(&output.stderr));
        let code = output.status.code();
        assert_eq!(code, Some(status), "{args:?}\n{stdout}\n{stderr}");
        (stdout, stderr)
    }

    /// 失敗して、`expect`の全てを表示することを確認する
    #[track_caller]
    fn check_error(&self, args: &[&str], expect: &[&str]) {
        let (_, stderr) = self.adelie(args, 1);
        for expect in expect {
            assert!(
                stderr.contains(expect),
                "`{expect}` is not found in:\n{stderr}"
            );
        }
    }
}

fn read(path: &Path) -> String {
    fs::read_to_string(path).unwrap()
}

fn files(dir: &Path) -> Vec<String> {
    let entries = fs::read_dir(dir).unwrap();
    let names = entries.map(|entry| entry.unwrap().file_name().into_string().unwrap());
    let mut names = names.collect::<Vec<_>>();
    names.sort();
    names
}

fn dependency(id: &str, version: &str) -> String {
    format!(
        "<dependencies><group targetFramework=\"net8.0\"><dependency id=\"{id}\" version=\"{version}\" /></group></dependencies>"
    )
}

/// 別のパッケージを使うパッケージを取得して、使う
#[test]
fn fetch_and_build() {
    let env = Env::new("fetch_and_build");
    let dep = env.assemble(
        "Test-Dep",
        "1:2:0:0",
        &[],
        &format!(
            ".class public Dep.Counter extends {DOTNET} {{
    .method public static string Name() {{ ldstr \"dep\" ret }}
}}"
        ),
    );
    env.pack(
        "Test.Dep",
        "1.2.0",
        &format!(
            "{MIT}<copyright>© Pingu</copyright><projectUrl>https://example.com/</projectUrl>"
        ),
        &[("lib/netstandard2.0/Test-Dep.dll", &dep)],
    );
    let mid = env.assemble(
        "Test-Mid",
        "1:0:0:0",
        &["Test-Dep"],
        &format!(
            ".class public Mid.Greeter extends {DOTNET} {{
    .method public static string Hello() {{ call string ['Test-Dep']Dep.Counter::Name() ret }}
}}"
        ),
    );
    // MSBuildでは、パッケージを使うプロジェクトをビルドすると実行される
    let marker = env.dir.join("executed.txt");
    let targets = format!(
        "<Project InitialTargets=\"Run\"><Target Name=\"Run\"><WriteLinesToFile File=\"{}\" Lines=\"a\" /></Target></Project>",
        marker.display()
    );
    env.pack(
        "Test.Mid",
        "1.0.0",
        &format!(
            "<license type=\"file\">docs\\License.txt</license>{}",
            dependency("test.dep", "1.2.0")
        ),
        &[
            ("lib/net8.0/Test-Mid.dll", &mid),
            ("lib/net8.0/Test-Mid.xml", b"<doc />"),
            ("lib/net48/Test-Mid.dll", b"not used"),
            ("docs/License.txt", "\u{feff}Free\r\nto use\r\n".as_bytes()),
            ("NOTICE", b"notice"),
            ("build/Test.Mid.props", targets.as_bytes()),
            ("build/Test.Mid.targets", targets.as_bytes()),
            ("tools/install.ps1", b"exit 1"),
        ],
    );
    // 親のディレクトリに置かれた設定は使わない
    for (name, text) in [
        ("Directory.Build.props", "<Broken>"),
        ("Directory.Build.targets", "<Broken>"),
        ("Directory.Packages.props", "<Broken>"),
        ("Directory.Build.rsp", "-unknown-option"),
        (
            "global.json",
            "{ \"sdk\": { \"version\": \"1.0.0\", \"rollForward\": \"disable\" } }",
        ),
    ] {
        fs::write(env.dir.join("home").join(name), text).unwrap();
    }

    env.write_manifest("\"test.mid\" = \"1.0\" # comment\n");
    let app = env.app();
    fs::write(
        app.join("src/main.ad"),
        "use Mid::Greeter;
#[test]
fn greeting() { assert_eq!(Greeter::Hello(), \"dep\"); }
fn main() { println!(Greeter::Hello()); }",
    )
    .unwrap();
    env.check_error(
        &["check"],
        &["error[E0804]: `adelie.lock` is not found: run `adelie fetch` to get the packages"],
    );

    let (_, stderr) = env.adelie(&["fetch"], 0);
    assert_eq!(
        stderr,
        "  Fetching 'adelie.toml'
   Fetched Test.Dep 1.2.0 (MIT)
   Fetched Test.Mid 1.0.0 (docs\\License.txt in the package)
"
    );
    let lock = read(&app.join("adelie.lock"));
    let (hashes, others): (Vec<_>, Vec<_>) =
        lock.lines().partition(|line| line.starts_with("hash = "));
    assert!(hashes.len() == 2 && hashes[0] != hashes[1], "{lock}");
    assert_eq!(
        others.join("\n"),
        r#"# This file is written by `adelie fetch`. Do not edit it, and commit it with the program.

[lock]
version = "1"

[[package]]
name = "Test.Dep"
version = "1.2.0"
kind = "dotnet"
license = "MIT"
files = [
  "lib/netstandard2.0/Test-Dep.dll",
]

[[package]]
name = "Test.Mid"
version = "1.0.0"
requested = "1.0"
kind = "dotnet"
license = "docs\\License.txt in the package"
files = [
  "lib/net8.0/Test-Mid.dll",
]"#
    );
    // 途中で使ったファイルは残さない。Windows以外では、NuGetが利用者の設定を`NuGet`に作る
    let mut rest = files(&env.dir.join("home/.nuget"));
    rest.retain(|name| cfg!(windows) || name != "NuGet");
    assert_eq!(rest, [""; 0]);
    assert!(!marker.exists());

    // 取得した後は、配布元を使わない
    fs::remove_dir_all(env.dir.join("feed")).unwrap();
    env.adelie(&["check"], 0);
    let (stdout, _) = env.adelie(&["run"], 0);
    assert_eq!(stdout, "dep\n");
    let debug = app.join(".target/debug");
    assert!(debug.join("Test-Mid.dll").exists());
    assert!(!debug.join("main.licenses.txt").exists());
    let (stdout, _) = env.adelie(&["test"], 0);
    assert!(stdout.contains("1 passed"), "{stdout}");

    env.adelie(&["build", "-o", "out/"], 0);
    let exe = format!("main{EXE_SUFFIX}");
    let mut expect = [&exe, "Test-Dep.dll", "Test-Mid.dll", "main.licenses.txt"];
    expect.sort();
    assert_eq!(files(&app.join("out")), expect);
    assert_eq!(
        run(&mut Command::new(app.join("out").join(&exe))).trim_end(),
        "dep"
    );
    let line = "-".repeat(80);
    let licenses = read(&app.join("out/main.licenses.txt"));
    let (_, licenses) = licenses.split_once("\n\n").unwrap();
    assert_eq!(
        licenses,
        format!(
            "{line}
Test.Dep 1.2.0
License: MIT (https://licenses.nuget.org/MIT)
Authors: Pingu & Pinga
Copyright: © Pingu
Project: https://example.com/

{line}
Test.Mid 1.0.0
License: see docs\\License.txt below
Authors: Pingu & Pinga

docs/License.txt:

Free
to use

NOTICE:

notice
"
        )
    );
    assert!(!marker.exists());
}

/// 使えないパッケージは、取得する時にエラーにする
#[test]
fn unusable_packages() {
    let env = Env::new("unusable_packages");
    env.pack("Test.Library", "1.0.0", MIT, &[("adelie/adelie.toml", b"")]);
    env.pack_empty(
        "Test.Web",
        "1.0.0",
        &format!("{MIT}<frameworkReferences><group targetFramework=\"net8.0\"><frameworkReference name=\"Microsoft.AspNetCore.App\" /></group></frameworkReferences>"),
    );
    env.pack("Test.Exe", "1.0.0", MIT, &[("lib/net8.0/a.exe", b"")]);
    env.pack_empty("Test.Newer", "1.1.0", MIT);
    env.write_manifest(
        "\"Test.Library\" = \"1.0.0\"\n\"Test.Web\" = \"1.0.0\"\n\"Test.Exe\" = \"1.0.0\"\n\"Test.Newer\" = \"1.0.0\"\n",
    );
    env.check_error(
        &["fetch"],
        &[
            "`Test.Library` 1.0.0 is a library written in Adelie, which is not supported yet",
            " --> adelie.toml:2:1\n",
            "`Test.Web` 1.0.0 requires `Microsoft.AspNetCore.App`, which is not supported",
            " --> adelie.toml:3:1\n",
            "`Test.Exe` 1.0.0 contains `lib/net8.0/a.exe`, which is not supported",
            " --> adelie.toml:4:1\n",
            "`Test.Newer` 1.0.0 is not found",
            " --> adelie.toml:5:16\n",
            "the closest version is `1.1.0`",
            "error: could not get the packages due to 4 previous errors",
        ],
    );
    assert!(!env.app().join("adelie.lock").exists());
}

/// .NETに含まれている、`CompressionNative_Crc32`という関数がある、.NET以外のライブラリの内容
fn native_library() -> Vec<u8> {
    let name = format!("{DLL_PREFIX}System.IO.Compression.Native{DLL_SUFFIX}");
    // e.g. `Microsoft.NETCore.App 10.0.0 [/usr/lib/dotnet/shared/Microsoft.NETCore.App]`
    let runtimes = run(Command::new("dotnet").arg("--list-runtimes"));
    let line = runtimes
        .lines()
        .rfind(|line| line.starts_with("Microsoft.NETCore.App "));
    let (runtime, dir) = line.unwrap().split_once(" [").unwrap();
    let version = runtime.split_once(' ').unwrap().1;
    let dir = Path::new(dir.trim_end_matches(']')).join(version);
    fs::read(dir.join(name)).unwrap()
}

/// OSごとに違うファイルのうち、使っているOSのものだけを使う
#[test]
fn files_for_each_os() {
    let env = Env::new("files_for_each_os");
    let native = native_library();
    let library = |name: &str, body: &str| {
        let class = format!(
            ".class public Os.Penguin extends {DOTNET} {{
    .method public static pinvokeimpl(\"penguin\" as \"CompressionNative_Crc32\" cdecl) uint32 Crc(uint32, uint8*, int32) cil managed preservesig {{}}
    .method public static int64 Check() {{
        .locals init (int32 V)
        ldc.i4 0x64636261 stloc.0
        ldc.i4.0 ldloca.s 0 conv.u ldc.i4.4 call uint32 Os.Penguin::Crc(uint32, uint8*, int32) conv.u8 ret
    }}
    .method public static string {name}() {{ {body} ret }}
}}"
        );
        env.assemble("Test-Os", "1:0:0:0", &[], &class)
    };
    let (any, win, unix) = (
        library("Any", "ldstr \"any\""),
        library("Os", "ldstr \"win\""),
        library("Os", "ldstr \"unix\""),
    );
    let penguin = format!("{DLL_PREFIX}penguin{DLL_SUFFIX}");
    let (system, other) = if cfg!(windows) {
        ("win", "linux")
    } else {
        ("linux", "win")
    };
    env.pack(
        "Test.Os",
        "1.0.0",
        MIT,
        &[
            ("lib/net8.0/Test-Os.dll", &any),
            ("runtimes/win/lib/net8.0/Test-Os.dll", &win),
            ("runtimes/unix/lib/net8.0/Test-Os.dll", &unix),
            ("runtimes/unix/lib/net8.0/ja/Test-Os.resources.dll", &any),
            (&format!("runtimes/{system}/native/{penguin}"), &native),
            (&format!("runtimes/{system}/native/penguin.pdb"), b""),
            (&format!("runtimes/{other}/native/{penguin}"), b"broken"),
            (&format!("runtimes/{other}-x64/native/other.dll"), b""),
            ("runtimes/browser-wasm/native/data.json", b""),
        ],
    );
    env.write_manifest("\"Test.Os\" = \"1.0.0\"\n");
    let app = env.app();
    fs::write(
        app.join("src/main.ad"),
        "use Os::Penguin;
#[test]
fn crc() { assert_eq!(Penguin::Check(), 3984772369); }
fn main() { println!(\"{Penguin::Os()} {Penguin::Check()}\"); }",
    )
    .unwrap();
    let (_, stderr) = env.adelie(&["fetch"], 0);
    assert!(!stderr.contains("warning"), "{stderr}");
    // どのOSで取得しても、同じ内容になる
    let lock = read(&app.join("adelie.lock"));
    let mut expect = [
        "lib/net8.0/Test-Os.dll".to_string(),
        "runtimes/win/lib/net8.0/Test-Os.dll".to_string(),
        "runtimes/unix/lib/net8.0/Test-Os.dll".to_string(),
        format!("runtimes/{system}/native/{penguin}"),
        format!("runtimes/{other}/native/{penguin}"),
        format!("runtimes/{other}-x64/native/other.dll"),
    ];
    expect.sort();
    let locked = lock.lines().filter_map(|line| {
        let line = line.strip_prefix("  \"")?;
        line.strip_suffix("\",")
    });
    assert_eq!(locked.collect::<Vec<_>>(), expect, "{lock}");

    let name = if cfg!(windows) { "win" } else { "unix" };
    let output = format!("{name} 3984772369");
    assert_eq!(env.adelie(&["run"], 0).0.trim_end(), output);
    let (stdout, _) = env.adelie(&["test"], 0);
    assert!(stdout.contains("1 passed"), "{stdout}");
    env.adelie(&["build", "-o", "out/"], 0);
    let exe = format!("main{EXE_SUFFIX}");
    let mut expect = [&exe, "Test-Os.dll", &penguin, "main.licenses.txt"];
    expect.sort();
    assert_eq!(files(&app.join("out")), expect);
    let built = run(&mut Command::new(app.join("out").join(&exe)));
    assert_eq!(built.trim_end(), output);
}

/// パッケージに入っている.NET以外のライブラリで、プログラムや他のファイルを上書きしない
#[test]
fn native_library_names() {
    let env = Env::new("native_library_names");
    let app = env.app();
    fs::write(app.join("src/main.ad"), "fn main() { println!(\"ok\"); }").unwrap();
    let pack = |id: &str, name: &str, data: &[u8]| {
        let path = format!("runtimes/any/native/{name}");
        env.pack(id, "1.0.0", MIT, &[("lib/net8.0/_._", b""), (&path, data)]);
        format!("\"{id}\" = \"1.0.0\"\n")
    };
    let (a, same) = (pack("Test.A", "a.dll", b"a"), pack("Test.B", "a.dll", b"a"));
    let different = pack("Test.C", "A.DLL", b"c");
    let program = pack("Test.D", "Main.dll", b"d");
    let source = pack("Test.E", "main.ad", b"e");

    env.write_manifest(&(a.clone() + &same));
    env.adelie(&["fetch"], 0);
    assert_eq!(env.adelie(&["run"], 0).0, "ok\n");
    assert_eq!(read(&app.join(".target/debug/a.dll")), "a");

    for (manifest, name) in [(a + &different, "a.dll"), (program, "main.dll")] {
        env.write_manifest(&manifest);
        env.adelie(&["fetch"], 0);
        for command in ["build", "run"] {
            let message = format!("{name}` has the same name");
            env.check_error(
                &[command],
                &["cannot be copied next to the program", &message],
            );
        }
    }

    // ソースファイルなどを上書きできる名前のものは使わない
    env.write_manifest(&source);
    let (_, stderr) = env.adelie(&["fetch"], 0);
    let message = "warning[E0806]: `Test.E` 1.0.0 may not work: only libraries are copied next to the program, but it contains `runtimes/any/native/main.ad`";
    assert!(stderr.contains(message), "{stderr}");
    assert_eq!(env.adelie(&["run"], 0).0, "ok\n");

    // 埋め込むファイルを上書きしない
    let embedded = pack("Test.F", "b.dll", b"f");
    env.write_manifest(&embedded);
    env.adelie(&["fetch"], 0);
    fs::write(app.join("b.dll"), "b").unwrap();
    let source = "fn main() { println!(include_str!(\"../b.dll\")); }";
    fs::write(app.join("src/main.ad"), source).unwrap();
    env.check_error(
        &["run", "-o", "./"],
        &["b.dll` would overwrite a file embedded in the program"],
    );
    assert_eq!(read(&app.join("b.dll")), "b");
}

/// `adelie add`と`adelie update`
#[test]
fn edited_manifest() {
    let env = Env::new("edited_manifest");
    let app = env.app();
    for version in ["1.0.0", "1.9.0", "1.10.0", "2.0.0-beta.1"] {
        env.pack_empty("Test.A", version, MIT);
    }
    env.pack_empty("Test.B", "0.1.0", MIT);
    env.pack_empty("Test.C", "1.0.0-rc.1", MIT);
    let manifest = || read(&app.join("adelie.toml"));

    // `adelie.toml`がない場合は、新しく作る。ソースが`src`にない場合は、そのまま使えるようにする
    fs::write(app.join("main.ad"), "fn main() {}").unwrap();
    env.check_error(&["update"], &["error[E0902]: `adelie.toml` is not found\n"]);
    let (_, stderr) = env.adelie(&["add", "test.a", "Test.B"], 0);
    assert_eq!(
        stderr,
        "    Adding Test.A 1.10.0
    Adding Test.B 0.1.0
  Fetching 'adelie.toml'
   Fetched Test.A 1.10.0 (MIT)
   Fetched Test.B 0.1.0 (MIT)
"
    );
    let expect = "[dependencies]\n\"Test.A\" = \"1.10.0\"\n\"Test.B\" = \"0.1.0\"\n";
    let flat = format!("[package]\nmain = \"main.ad\"\n\n{expect}");
    assert_eq!(manifest(), flat);
    env.adelie(&["check"], 0);
    fs::write(app.join("src/main.ad"), "fn main() {}").unwrap();
    for name in ["adelie.toml", "main.ad"] {
        fs::remove_file(app.join(name)).unwrap();
    }
    env.adelie(&["add", "test.a"], 0);
    // `src`の中で実行しても、新しく作らずに、隣にあるものを変える
    let (_, stderr) = env.adelie_in(&app.join("src"), &["add", "Test.B"], 0);
    assert!(stderr.contains("Fetching '../adelie.toml'"), "{stderr}");
    assert_eq!(fs::read_dir(app.join("src")).unwrap().count(), 1);
    assert_eq!(manifest(), expect);
    assert!(read(&app.join("adelie.lock")).contains("Test.B"));
    env.adelie(&["check"], 0);

    // 書いてあるものは変えずに、バージョンだけを変える
    let text = |version: &str| {
        format!(
            "# x\n[package]\nmain = \"src/main.ad\"\n\n[dependencies]\n\"Test.B\" = '0.1' # b\n'test.a' = \"{version}\" # a\n"
        )
    };
    fs::write(app.join("adelie.toml"), text("1.0")).unwrap();
    let (_, stderr) = env.adelie(&["update"], 0);
    let expect =
        "   Keeping Test.B 0.1\n  Updating Test.A 1.0 -> 1.10.0\n  Fetching 'adelie.toml'\n";
    assert!(stderr.starts_with(expect), "{stderr}");
    assert_eq!(manifest(), text("1.10.0"));
    env.adelie(&["check"], 0);
    let (_, stderr) = env.adelie(&["add", "Test.A@1.9.0", "-q"], 0);
    assert_eq!(stderr, "");
    assert_eq!(manifest(), text("1.9.0"));

    // 名前を指定したものだけを変える。`-beta`などは、使っている場合だけ選ぶ
    env.pack_empty("Test.A", "2.0.0-alpha.1", MIT);
    env.adelie(&["add", "test.a@2.0.0-alpha.1", "test.c@1.0.0-rc.1"], 0);
    env.pack_empty("Test.C", "1.0.0", MIT);
    let (_, stderr) = env.adelie(&["update", "TEST.A"], 0);
    let expect = "  Updating Test.A 2.0.0-alpha.1 -> 2.0.0-beta.1\n";
    assert!(stderr.starts_with(expect), "{stderr}");
    let text = text("2.0.0-beta.1") + "\"Test.C\" = \"1.0.0-rc.1\"\n";
    assert_eq!(manifest(), text);
}

/// `path`のライブラリが使うパッケージは、プログラムの`adelie fetch`で取得する
#[test]
fn packages_of_libraries() {
    let env = Env::new("packages_of_libraries");
    let app = env.app();
    for version in ["1.0.0", "1.2.0", "1.10.0"] {
        let class = format!(
            ".class public Test.A extends {DOTNET} {{
    .method public static string Version() {{ ldstr \"{version}\" ret }}
}}"
        );
        let dll = env.assemble("Test-A", &(version.replace('.', ":") + ":0"), &[], &class);
        env.pack("Test.A", version, MIT, &[("lib/net8.0/Test-A.dll", &dll)]);
    }
    env.pack_empty("Test.B", "1.0.0", MIT);
    for (name, text) in [
        (
            "one/adelie.toml",
            "[dependencies]\nTwo = { path = \"../two\" }\n\"Test.A\" = \"1.2\"\n",
        ),
        (
            "one/src/lib.ad",
            "pub fn version() -> string { format!(\"{Test::A::Version()} {Two::version()}\") }",
        ),
        (
            "two/adelie.toml",
            "[dependencies]\n\"test.a\" = \"1.0.0\"\n",
        ),
        (
            "two/src/lib.ad",
            "pub fn version() -> string { Test::A::Version() }",
        ),
        ("app/src/main.ad", "fn main() { println!(One::version()); }"),
    ] {
        let path = env.dir.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    // ライブラリごとに違うバージョンを使っている場合は、最も新しいものになる
    let one = "One = { path = \"../one\" }\n";
    env.write_manifest(one);
    env.check_error(
        &["check"],
        &["error[E0804]: `adelie.lock` is not found: run"],
    );
    let (_, stderr) = env.adelie(&["fetch"], 0);
    assert_eq!(
        stderr,
        "  Fetching 'adelie.toml'\n   Fetched Test.A 1.2.0 (MIT)\n"
    );
    assert_eq!(files(&app), ["adelie.lock", "adelie.toml", "src"]);
    let (stdout, _) = env.adelie(&["run"], 0);
    assert_eq!(stdout, "1.2.0 1.2.0\n");

    // ライブラリの`adelie.toml`を変えた場合も、取得し直す
    let two = |version: &str| {
        let text = format!("[dependencies]\n\"test.a\" = \"{version}\"\n");
        fs::write(env.dir.join("two/adelie.toml"), text).unwrap();
    };
    two("1.10.0");
    env.check_error(
        &["check"],
        &["error[E0804]: `adelie.toml` was changed after `adelie.lock` was written"],
    );
    env.adelie(&["fetch"], 0);
    let (stdout, _) = env.adelie(&["run"], 0);
    assert_eq!(stdout, "1.10.0 1.10.0\n");

    // プログラムに書いたバージョンは、変えない
    env.write_manifest(&format!("{one}\"Test.A\" = \"1.9.0\"\n"));
    let expect = "error[E0803]: `Test.A` 1.9.0 is older than the version that a library uses
 --> adelie.toml:3:12
3 | \"Test.A\" = \"1.9.0\"
  |            ^^^^^^^
  = help: `../one/../two/adelie.toml` uses `1.10.0`, so write it or a later one
";
    env.check_error(&["fetch"], &[expect]);
    env.check_error(&["check"], &[expect]);

    // `add`と`update`は、ライブラリを変えない
    env.write_manifest(one);
    let (_, stderr) = env.adelie(&["add", "Test.B"], 0);
    let expect = "    Adding Test.B 1.0.0
  Fetching 'adelie.toml'
   Fetched Test.A 1.10.0 (MIT)
   Fetched Test.B 1.0.0 (MIT)
";
    assert_eq!(stderr, expect);
    let expect = format!("[dependencies]\n{one}\"Test.B\" = \"1.0.0\"\n");
    assert_eq!(read(&app.join("adelie.toml")), expect);
    let (_, stderr) = env.adelie(&["update"], 0);
    assert!(
        stderr.starts_with("   Keeping Test.B 1.0.0\n  Fetching"),
        "{stderr}"
    );
    assert_eq!(read(&app.join("adelie.toml")), expect);
    let message =
        "error[E0901]: `one` is the name of a library with `path` in `adelie.toml`, not a package";
    env.check_error(&["update", "one"], &[message]);
    env.check_error(&["add", "one"], &[message]);

    // ライブラリの中の誤りは、その`adelie.toml`の場所と一緒に表示する
    two("9.0.0");
    env.check_error(
        &["fetch"],
        &[
            "Unable to find package test.a with version (>= 9.0.0)",
            " --> ../one/../two/adelie.toml:2:",
        ],
    );
}

/// `adelie add`と`adelie update`が失敗した場合は、`adelie.toml`と`adelie.lock`を変えない
#[test]
fn unchanged_manifest() {
    let env = Env::new("unchanged_manifest");
    let app = env.app();
    env.pack_empty("Test.A", "1.0.0", MIT);
    env.pack_empty("Test.Pre", "1.0.0-rc.1", MIT);
    env.pack("Test.Exe", "1.0.0", MIT, &[("lib/net8.0/a.exe", b"")]);
    env.adelie(&["add", "Test.A"], 0);
    let manifest = || read(&app.join("adelie.toml"));
    let (text, lock) = (manifest(), read(&app.join("adelie.lock")));
    for (args, expect) in [
        (
            ["add", "No.Such"],
            "error[E0802]: the package `No.Such` is not found",
        ),
        (["add", "../a"], "error[E0901]: invalid package name `../a`"),
        (["add", "Test.A@"], "error[E0901]: invalid version ``"),
        (
            ["add", "Test.A@1.*"],
            "error[E0901]: invalid version `1.*`: write the exact version, such as `Test.A@1.2.3`",
        ),
        (
            ["add", "Test.Pre"],
            "error[E0802]: only the prereleases of `Test.Pre` are available: specify the version, such as `adelie add Test.Pre@1.0.0-rc.1`",
        ),
        (
            ["add", "Test.Exe"],
            "error[E0806]: `Test.Exe` 1.0.0 contains `lib/net8.0/a.exe`, which is not supported",
        ),
        (
            ["add", "Test.A@3.0"],
            "error[E0802]: Unable to find package Test.A with version (>= 3.0.0)",
        ),
        (
            ["update", "Test.Pre"],
            "error[E0901]: `Test.Pre` is not written in `[dependencies]` of `adelie.toml`",
        ),
        (
            ["update", "Test.A@1.0.0"],
            "to choose the version of `Test.A`, use `adelie add`",
        ),
    ] {
        env.check_error(&args, &[expect]);
        assert_eq!(manifest(), text, "{args:?}");
        assert_eq!(read(&app.join("adelie.lock")), lock, "{args:?}");
    }
    env.check_error(
        &["add", "Test.A", "test.a@1.0.0"],
        &["error[E0901]: `test.a` is specified multiple times"],
    );

    fs::write(app.join("adelie.toml"), "[dependencies]\na = 1\n").unwrap();
    env.check_error(
        &["add", "Test.A"],
        &["expected a string", " --> adelie.toml:2:5\n"],
    );

    // NuGetの設定が壊れている場合
    env.write_manifest("");
    fs::write(env.dir.join("home/nuget.config"), "<broken").unwrap();
    env.check_error(
        &["add", "Test.A"],
        &[
            "error[E0807]: failed to search for the package `Test.A`\n",
            "is not valid XML",
        ],
    );
}

/// NuGetが報告したエラーも、`adelie.toml`の中の場所と一緒に表示する
#[test]
fn unavailable_packages() {
    let env = Env::new("unavailable_packages");
    env.pack_empty("Test.Low", "1.0.0", MIT);
    env.pack_empty("Test.Low", "2.0.0", MIT);
    env.pack_empty(
        "Test.Top",
        "1.0.0",
        &(dependency("Test.Low", "2.0.0") + MIT),
    );
    env.write_manifest("\"Test.Low\" = \"3.0.0\"\n\"No.Such\" = \"1.0.0\"\n");
    env.check_error(
        &["fetch"],
        &[
            "Unable to find package Test.Low with version (>= 3.0.0)",
            "Nearest version: 2.0.0",
            " --> adelie.toml:2:1\n",
            "Unable to find package No.Such.",
            " --> adelie.toml:3:1\n",
        ],
    );
    env.write_manifest("\"Test.Top\" = \"1.0.0\"\n\"Test.Low\" = \"1.0.0\"\n");
    env.check_error(
        &["fetch"],
        &[
            "Detected package downgrade: Test.Low from 2.0.0 to 1.0.0.",
            " --> adelie.toml:3:1\n",
        ],
    );
}

/// `adelie.toml`、`adelie.lock`、取得済みのパッケージが合わない場合
#[test]
fn stale_files() {
    let env = Env::new("stale_files");
    env.pack_empty("Test.A", "1.0.0", MIT);
    env.pack_empty("Test.A", "1.1.0", "");
    let app = env.app();
    fs::write(app.join("src/main.ad"), "fn main() {}").unwrap();
    env.write_manifest("\"Test.A\" = \"1.0.0\"\n");
    env.adelie(&["fetch", "-q"], 0);
    env.adelie(&["check", "-q"], 0);

    env.write_manifest("\"Test.A\" = \"1.1.0\"\n");
    let changed = "error[E0804]: `adelie.toml` was changed after `adelie.lock` was written: run `adelie fetch`";
    env.check_error(&["check"], &[changed]);
    let (_, stderr) = env.adelie(&["fetch"], 0);
    let warning = "warning[E0809]: the license of `Test.A` 1.1.0 is not specified";
    assert!(stderr.contains(warning), "{stderr}");
    env.adelie(&["check"], 0);

    let packages = env.dir.join("packages");
    fs::remove_dir_all(&packages).unwrap();
    env.check_error(
        &["check"],
        &["error[E0804]: the package `Test.A` 1.1.0 is not installed: run `adelie fetch`"],
    );

    // 同じバージョンの内容が、別のものに置き換えられた場合
    let lock = read(&app.join("adelie.lock"));
    env.pack_empty("Test.A", "1.1.0", "<copyright>replaced</copyright>");
    let different = "error[E0805]: the content of the package `Test.A` 1.1.0 is different from the one recorded in `adelie.lock`";
    env.check_error(&["fetch"], &[different]);
    env.check_error(&["check"], &[different]);
    assert_eq!(read(&app.join("adelie.lock")), lock);
    fs::remove_file(app.join("adelie.lock")).unwrap();
    env.adelie(&["fetch"], 0);
    env.adelie(&["check"], 0);

    // 他の人が書き換えた`adelie.lock`で、パッケージの外のファイルを使わせない
    let lock = read(&app.join("adelie.lock"));
    let lock = lock.replace("lib/net8.0/Test-A.dll", "lib/../../../../evil.dll");
    fs::write(app.join("adelie.lock"), lock).unwrap();
    for command in ["check", "fetch"] {
        env.check_error(
            &[command],
            &[
                "error[E0804]: missing or invalid `files`",
                " --> adelie.lock:6:3\n",
            ],
        );
    }

    // パッケージを使わなくなった場合は、`adelie.lock`を使わない
    env.write_manifest("");
    env.adelie(&["check"], 0);
}

/// .NETにも同じ名前のアセンブリがある場合は、新しい方を使う。
/// 多くのパッケージが、`System.Text.Json`などのパッケージを使っている
#[test]
fn libraries_of_dotnet() {
    let env = Env::new("libraries_of_dotnet");
    let old = env.assemble("System.Text.Json", "4:0:0:0", &[], "");
    env.pack(
        "System.Text.Json",
        "4.0.0",
        MIT,
        &[("lib/net8.0/System.Text.Json.dll", &old)],
    );
    env.write_manifest("\"System.Text.Json\" = \"4.0.0\"\n");
    fs::write(
        env.app().join("src/main.ad"),
        "fn main() { println!(std::json::parse::<Vec<i32>>(\"[1, 2]\").unwrap().iter().sum()); }",
    )
    .unwrap();
    env.adelie(&["fetch"], 0);
    let (stdout, _) = env.adelie(&["run"], 0);
    assert_eq!(stdout, "3\n");

    let class = |name: &str, body: &str| {
        format!(
            ".class public {name} extends {DOTNET} {{ .method public static string Name() {{ {body} ret }} }}"
        )
    };
    let new = env.assemble(
        "System.Text.Json",
        "999:0:0:0",
        &[],
        &class("New.A", "ldstr \"new\""),
    );
    let path = "lib/net8.0/System.Text.Json.dll";
    env.pack("System.Text.Json", "999.0.0", MIT, &[(path, &new)]);
    let user = class("User.B", "call string ['System.Text.Json']New.A::Name()");
    let user = env.assemble("Test-User", "1:0:0:0", &["System.Text.Json"], &user);
    env.pack(
        "Test.User",
        "1.0.0",
        &(dependency("System.Text.Json", "999.0.0") + MIT),
        &[("lib/net8.0/Test-User.dll", &user)],
    );
    env.write_manifest("\"Test.User\" = \"1.0.0\"\n");
    let source = "fn main() { println!(User::B::Name()); }";
    fs::write(env.app().join("src/main.ad"), source).unwrap();
    env.adelie(&["fetch"], 0);
    let (stdout, _) = env.adelie(&["run"], 0);
    assert_eq!(stdout, "new\n");
}
