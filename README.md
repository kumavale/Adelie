# <picture><source media="(prefers-color-scheme: dark)" srcset="./logo/adelie-logo-dark.svg"><img width="32" src="./logo/adelie-logo.svg" alt=""></picture> The Adelie Programming Language

[![Test](https://github.com/kumavale/Adelie/actions/workflows/test.yaml/badge.svg)](https://github.com/kumavale/Adelie/actions/workflows/test.yaml)
[![license](https://img.shields.io/badge/license-MIT-blue.svg?style=flat)](LICENSE)

Adelie is a .NET-compatible statically typed language that aims to combine the benefits of Rust and C#.

```rust
use std::json;

#[derive(FromJson)]
struct Penguin { name: string, age: i32 }

fn main() {
    let text = r#"[{ "name": "Taro", "age": 3 }, { "name": "Hanako", "age": 5 }]"#;
    let penguins: Vec<Penguin> = json::parse(text).unwrap();
    for penguin in &penguins {
        println!("{penguin.name} will be {penguin.age + 1} next year");
    }
}
```

## Goals

- A language that takes advantage of Rust and C#
- Easy development of GUI applications

## Getting started

Please see [Docs](https://kumavale.github.io/Adelie/) ([日本語](https://kumavale.github.io/Adelie/ja/)) and [examples](examples).

### Install

The following are required.

- [Rust](https://www.rust-lang.org/tools/install)
- [.NET SDK](https://dotnet.microsoft.com/download) 10.0 or later

```sh
cargo install --git https://github.com/kumavale/Adelie
```

The compiler also requires ilasm, the IL assembler of .NET. If it is not installed, the compiler shows the commands to install it.

### Compile and run

```sh
adelie new hello
cd hello
adelie run
```

| Command                        | Description                                                                    |
| :----------------------------- | :----------------------------------------------------------------------------- |
| `adelie new hello`             | Create a new program in the directory `hello`, or a library with `--lib`       |
| `adelie build`                 | Compile the program to a single executable file in `.target/release`           |
| `adelie run`                   | Compile the program and run it                                                 |
| `adelie test`                  | Run the functions with `#[test]`                                               |
| `adelie check`                 | Report the errors without writing any files                                    |
| `adelie explain CODE`          | Show the causes of an error such as `E0101`, and how to fix it                 |
| `adelie fmt`                   | Format the files                                                               |
| `adelie doc`                   | Write the docs of the `pub` items in Markdown                                  |
| `adelie clean`                 | Delete `.target`, which contains the files that the compiler created           |
| `adelie add PACKAGE`           | Add a package of NuGet to `adelie.toml`, and download it                       |
| `adelie update [PACKAGE]...`   | Change the packages in `adelie.toml` to the latest versions, and download them |
| `adelie fetch`                 | Download the packages in `adelie.toml`                                         |
| `adelie lsp`                   | Start the language server for editors                                          |

| Option                | Description                                                                                |
| :-------------------- | :----------------------------------------------------------------------------------------- |
| `-o`, `--output PATH` | Write the output to the file or the directory `PATH`                                       |
| `--emit dll`          | Output `main.dll` and the other files to run with `dotnet main.dll`, instead of `main.exe`  |
| `--emit il`           | Output only the IL. It does not require ilasm                                              |
| `--color WHEN`        | Color the messages: `auto` (default), `always` or `never`. `auto` respects `NO_COLOR`     |
| `-q`, `--quiet`       | Do not print the progress                                                                  |

A program can also be a single file without `adelie.toml`, such as `adelie run main.ad`. With `adelie run`, write the options before the file, and `--` before the arguments of the program if there is no file, such as `adelie run -- a b`.

The executable file contains everything except the .NET runtime and [your own `.dll`](https://kumavale.github.io/Adelie/syntax/foreign-function-interface.html). It runs on computers with the .NET runtime and the same OS and CPU architecture.
Programs using Windows Forms or `std::webview` run only on Windows, and their executable files do not open a console window.

### Development

```sh
cargo run -- run examples/fizzbuzz/src/main.ad
cargo test
```

## LICENSE

- The compiler: [MIT](LICENSE)
- The standard library (`library`) and any other code that the compiler writes into compiled programs: [MIT-0](library/LICENSE)

You can distribute the programs compiled by Adelie under any license, without including the copyright notice or the license of Adelie. This also applies to `adelie_std.dll`.

The executable file also contains the executable host of [.NET](https://github.com/dotnet/runtime/blob/main/LICENSE.TXT) (MIT), as the executable files of C# do. The compiler writes its copyright notice and license text into the executable file.
