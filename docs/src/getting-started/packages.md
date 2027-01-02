# Packages

Programs can use the .NET packages of [NuGet](https://www.nuget.org/). To use code written in Adelie, see [Libraries](libraries.md).

## Using a package

Run `adelie add` in the directory of the program. It downloads the latest version of the package.

```
$ adelie add Newtonsoft.Json
    Adding Newtonsoft.Json 13.0.4
  Fetching 'adelie.toml'
   Fetched Newtonsoft.Json 13.0.4 (MIT)
```

The packages are written in `[dependencies]` of `adelie.toml`, which is created in the current directory if it does not exist.

```toml
[dependencies]
"Newtonsoft.Json" = "13.0.4"
```

If you edit this file yourself, or get a program written by others, run `adelie fetch` to download the packages in it.

The types in the packages are used in the same way as the [.NET libraries](../syntax/dotnet-library.md).

```rust,ignore
use Newtonsoft::Json::Linq::JObject;

fn main() {
    let penguin = JObject::Parse(r#"{ "name": "Adelie" }"#);
    println!(penguin.get_Item("name").ToString()); // Adelie
}
```

- Only `adelie add`, `adelie update` and `adelie fetch` use the network. The other commands use the downloaded packages, and show an error if `adelie fetch` has to be run again
- The code in the packages is not executed until the program runs. The commands that some packages contain for the build are ignored
- Only `adelie.toml` in the same directory as the first file is used, or if this directory is `src`, the one directly above it. The others in the parent directories are ignored

## Versions

The versions in `adelie.toml` are exact, and newer versions are not used automatically.

- `adelie update` changes all packages to the latest versions. To change only some of them, write their names, such as `adelie update Newtonsoft.Json`. The major versions may also change, so check the changes of the packages
- `adelie add Newtonsoft.Json@13.0.3` uses the specified version. If the package is already in `adelie.toml`, only its version is changed
- Prereleases such as `2.0.0-beta.1` are used by `adelie update` only if the current version is also a prerelease. To start to use one, specify the version with `adelie add`
- If the packages cannot be downloaded or used, `adelie.toml` is not changed

The packages that a package uses are also downloaded. If they need different versions of the same package, the newest one of those is used. If it is newer than the one written in `adelie.toml`, `adelie fetch` shows an error, so write the newer version.

These commands and `adelie fetch` write the versions and the hashes of all packages to `adelie.lock`. Add it to the repository of your program. If the content of a package is different from the hash, for example because it was replaced after you started to use it, an error is shown.

## Licenses

Many licenses require that you include the copyright notice and the license when you distribute the program. If the program uses packages, `adelie build` writes them to `main.licenses.txt` next to the executable file. Distribute it together with the program and the dlls of the packages, and check that you follow the licenses.

`adelie fetch` shows the license of each package. It also shows a warning if the author of a package has not specified the license, because you may not be allowed to distribute it.

## Files for each OS

Some packages, such as the ones of SQLite, contain libraries that are not written for .NET, with a different file for each OS and CPU. The ones for the computer that compiles the program are copied next to the executable file. Files created with `--emit dll` also run only on the same OS and CPU if the program uses such a package.

`adelie.lock` contains the files for all of them, so it is the same on every OS. If a package does not contain the files for your OS, the program compiles, but fails when it uses them.

Only `.dll`, `.so` and `.dylib` files are copied, so that a package cannot overwrite your other files. `adelie fetch` shows a warning if the package may need the others.

## Omitting the file

In the directory that contains `adelie.toml`, the first file can be omitted. It is `src/main.ad`, or `src/lib.ad` of a [library](libraries.md) if there is no `src/main.ad`. Another file can be specified with `main`.

It can also be omitted in `src` and the directories in it. The `adelie.toml` next to `src` is used. Other directories, such as `assets`, do not use the one above them, because somebody else may have placed it there.

```toml
[package]
main = "src/app.ad"
```

For a small program, the source files can also be in the same directory as `adelie.toml`. In this case, write only the name of the file, such as `main = "main.ad"`.

```
$ adelie run
$ adelie build -o out/
```

To pass arguments to the program, write them after `--`. The filter of `adelie test` is also written after it.

```
$ adelie run -- foo bar
$ adelie test -- parser
```

## Packages that cannot be used

`adelie fetch` shows an error for the following packages.

- The ones that do not support .NET 10, which is the oldest version that Adelie supports, or that are only for Windows
- The ones that require ASP.NET Core

If a package is only for the .NET Framework, a warning is shown, because it may not work. If a package contains messages in several languages, only the ones in its default language are used.

## Other sources

The packages are downloaded from the sources in the settings of NuGet for the user, which are only nuget.org by default. To add another one, such as the server of your company, use the `dotnet` command. `nuget.config` in the directory of the program is ignored.

```
$ dotnet nuget add source https://example.com/index.json
```
