# Packages

Programs can use the .NET packages of [NuGet](https://www.nuget.org/).

## Using a package

Create `adelie.toml` in the same directory as the first file, and write the names and the versions of the packages in `[dependencies]`.

```toml
[dependencies]
"Newtonsoft.Json" = "13.0.3"
```

Then run `adelie fetch` to download them.

```
$ adelie fetch
  Fetching 'adelie.toml'
   Fetched Newtonsoft.Json 13.0.3 (MIT)
```

The types in the packages are used in the same way as the [.NET libraries](../syntax/dotnet-library.md).

```rust
use Newtonsoft::Json::Linq::JObject;

fn main() {
    let penguin = JObject::Parse(r#"{ "name": "Adelie" }"#);
    println!(penguin.get_Item("name").ToString()); // Adelie
}
```

- `adelie fetch` is the only command that uses the network. The other commands use the downloaded packages, and show an error if `adelie fetch` has to be run again
- The code in the packages is not executed until the program runs. The commands that some packages contain for the build are ignored
- Only `adelie.toml` in the same directory as the first file is used. The ones in the parent directories are ignored

## Versions

Write the exact version. Newer versions are not used automatically.

The packages that a package uses are also downloaded. If they need different versions of the same package, the newest one of those is used. If it is newer than the one written in `adelie.toml`, `adelie fetch` shows an error, so write the newer version.

`adelie fetch` writes the versions and the hashes of all packages to `adelie.lock`. Add it to the repository of your program. If the content of a package is different from the hash, for example because it was replaced after you started to use it, an error is shown.

## Licenses

Many licenses require that you include the copyright notice and the license when you distribute the program. If the program uses packages, `adelie build` writes them to `main.licenses.txt` next to the executable file. Distribute it together with the program and the dlls of the packages, and check that you follow the licenses.

`adelie fetch` shows the license of each package. It also shows a warning if the author of a package has not specified the license, because you may not be allowed to distribute it.

## Files for each OS

Some packages, such as the ones of SQLite, contain libraries that are not written for .NET, with a different file for each OS and CPU. The ones for the computer that compiles the program are copied next to the executable file. Files created with `--emit dll` also run only on the same OS and CPU if the program uses such a package.

`adelie.lock` contains the files for all of them, so it is the same on every OS. If a package does not contain the files for your OS, the program compiles, but fails when it uses them.

Only `.dll`, `.so` and `.dylib` files are copied, so that a package cannot overwrite your other files. `adelie fetch` shows a warning if the package may need the others.

## Omitting the file

In the directory that contains `adelie.toml`, the first file can be omitted. It is `main.ad`, unless another name is specified with `main`.

```toml
[package]
main = "app.ad"
```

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
