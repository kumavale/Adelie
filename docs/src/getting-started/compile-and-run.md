# Compiling and running

## Creating a program

`adelie new` creates a directory with a small program that you can run right away.

```
$ adelie new hello
   Created 'hello'
$ cd hello
$ adelie run
 Compiling 'src/main.ad'
Hello, world!
```

| File          | Description                                                                                                                                           |
| :------------ | :---------------------------------------------------------------------------------------------------------------------------------------------------- |
| `src/main.ad` | The program                                                                                                                                           |
| `adelie.toml` | The [packages](packages.md) that the program uses. In a directory with this file, the file to compile can be [omitted](packages.md#omitting-the-file) |

Write `adelie new .` to create the files in the current directory. If one of them already exists, nothing is created. To create a library instead of a program, use [`adelie new --lib`](libraries.md#creating-a-library).

## Running a program right away

A program can also be a single file, without `adelie.toml`. Pass the file that contains the `main` function to `adelie run` to compile it and then run it.

```
$ adelie run main.ad
```

All arguments after the file are passed to the program, except for a `--` directly after the file. [`std::env`](../std/env.html) explains how to receive them.

```
$ adelie run main.ad foo bar
```

The exit code is the same as the one of the program. If there is a compile error, the program does not run.

Even if the program is split into several files, specify only the first one. The other files are loaded with [`mod`](../syntax/module.md). It can also be [omitted](packages.md#omitting-the-file) by creating `adelie.toml`.

## Compiling

`adelie build` only compiles the program, and creates a single executable file.

```
$ adelie build
 Compiling 'src/main.ad'
   Created '.target/release/main.exe'
$ ./.target/release/main.exe
Hello, world!
```

It is `main.exe` on Windows, and `main` on the other systems. Everything needed to run it is embedded except the .NET runtime, so it still runs if you move only this file. The libraries in the [packages](packages.md) and the dlls [specified with `#[link]`](../syntax/foreign-function-interface.md) are not embedded but copied next to it, so move them together.

To run it on another computer, the following conditions must be met.

- The .NET runtime is installed
- The OS and the type of the CPU are the same as those of the computer that compiled it

To write it to another place, specify a file or a directory with `-o`. If the directory does not exist, add `/` at the end.

```
$ adelie build -o out/app
$ adelie build -o out/
```

The executable files of programs that use [Windows Forms](../sample/windows-forms-application.md) or [`std::webview`](../std/webview.html) do not open a console when they start. To see the output of `println!` and `panic!`, run them with `adelie run`.

### Where the files are created

The files that the compiler creates are not mixed with your source files. If the program has `adelie.toml`, they are all in the directory `.target` next to it.

| Command        | With `adelie.toml` | Without `adelie.toml`                           |
| :------------- | :----------------- | :---------------------------------------------- |
| `adelie build` | `.target/release/` | The directory of the specified file             |
| `adelie run`   | `.target/debug/`   | A directory for the temporary files of the user |
| `adelie doc`   | `.target/doc/`     | `doc/` in the current directory                 |

- The places do not depend on the directory where the command is run, except for `doc/`
- `.target` contains `.gitignore`, so Git ignores all files in it
- `adelie run` creates the same program as `adelie build` for now. Distribute the one in `.target/release/`

`adelie clean` deletes `.target`. The files are created again when they are needed.

```
$ adelie clean
   Removed '.target'
```

If there is no `adelie.toml`, `adelie clean main.ad` deletes what `adelie run main.ad` created, and `adelie clean --cache` does this for all programs. The latter also deletes the copies of the standard library that the [language server](editors.md#language-server) created. The files that `adelie build` created next to the source files, or in the directory of `-o`, are not deleted.

### Licenses when distributing

The parts of Adelie that are included in the executable file, such as the standard library, are licensed under [MIT-0](https://github.com/kumavale/Adelie/blob/main/library/LICENSE). You can distribute it without showing the copyright notice or the license of Adelie, and choose any license for your program.

For everything that is not part of Adelie, follow the respective licenses.

- The executable file also contains the program that starts .NET ([MIT](https://github.com/dotnet/runtime/blob/main/LICENSE.TXT)). The compiler writes its copyright notice and license into the executable file.
- The executable file contains the files embedded with [`include_str!`](../std/builtin.html#include_str) and so on.
- The [dlls specified with `#[link]`](../syntax/foreign-function-interface.md) are separate from the executable file.
- The licenses of the [packages](packages.md#licenses) are written to `main.licenses.txt`.

### Information about the source

The created files contain the following information, which is used to show the lines in the source when an [exception](../syntax/dotnet-library.md#exceptions) is thrown. It is in the format of .NET (Portable PDB), and does not make the program slower. The contents of the source files are not included.

- The paths of the source files, such as `src/main.ad`. They start from the directory of `adelie.toml`, or of the first file if there is none, so they do not contain your user name. The messages of `panic!` and so on also contain them
- The lines and the columns of the statements
- The names of the variables

### Creating a dll

With `--emit dll`, files to be run with the `dotnet` command are created instead of an executable file.

```
$ adelie build --emit dll
$ dotnet .target/release/main.dll
```

| File                      | Description                                                                                                                                                 |
| :------------------------ | :---------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `main.dll`                | The program itself                                                                                                                                          |
| `main.runtimeconfig.json` | Information needed to run the program, such as the version of .NET                                                                                          |
| `main.deps.json`          | The list of the dlls that the program uses                                                                                                                  |
| `adelie_std.dll`          | Helper functions used by the compiler                                                                                                                       |
| `main.il`                 | The IL that `main.dll` is made from. It is not needed to run the program                                                                                    |
| `main.embedded`           | The files embedded with [`include_bytes!`](../std/builtin.html#include_bytes) and so on, which `main.il` uses. It is not needed to run the program |

`adelie run` also creates these files and runs them.

## Compile errors

If there is a mistake in the program, its position and the reason are shown. Sometimes `help` also shows how to fix it.

`adelie check` only looks for errors, without creating any files.

```
$ adelie check main.ad
```

```rust
fn main() {
    let numbers: Vec<i32> = Vec::new();
    numbers.push(1); // compile error
    println!(numbers.len());
}
```

```
error[E0603]: cannot call `push` that takes `&mut self`, as `numbers` is not declared as mutable
 --> main.ad:3:13
3 |     numbers.push(1);
  |             ^^^^^^^
```

Every error has a number, such as `E0603`. `adelie explain` shows its causes and how to fix them, with wrong and fixed programs.

```
$ adelie explain E0603
```

The errors with the same number have the same cause, and can be fixed in the same way. The number of an error never changes, even if its message is improved. `adelie explain` without a number lists all of them.

## Testing

`adelie test` runs the functions with [`#[test]`](../syntax/test.md), which check that the program works as expected.

```
$ adelie test main.ad
```

## Formatting

`adelie fmt` formats the files, so that everyone writes programs in the same style. The files that are loaded with [`mod`](../syntax/module.md) are also formatted.

```
$ adelie fmt main.ad
```

The style is based on `rustfmt`, and there are no settings. Unlike `rustfmt`, it does not change where the lines are broken, so short functions can be written in one line.

- Only spaces, indentation and empty lines are changed. Line breaks are removed only before `{` and `else`, and in empty brackets
- If the comments at the ends of successive lines are aligned, they stay aligned
- It can also be used while the program has compile errors, unless a bracket or a `"` is not closed

With `--check`, the files are not changed. If one of them is not formatted, its position is shown, and the exit code is not 0. This is useful for CI.

```
$ adelie fmt --check main.ad
```

If `-` is specified instead of a file, the standard input is formatted, and written to the standard output. This is useful for editors.

## Options

`adelie --help` shows the usage.

| Options                 | Description                                                                                                      |
| :---------------------- | :--------------------------------------------------------------------------------------------------------------- |
| `--lib`                 | Create a library with `new`, instead of a program                                                                |
| `-o`, `--output <PATH>` | The file or directory to write to. The extension of the file can be omitted                                      |
| `--cache`               | With `clean`, delete what `run` and `lsp` created in a directory for temporary files                             |
| `--emit <KIND>`         | What `build` creates: `exe` (default), `dll` or `il`. `il` creates only the `.il` file, and does not use `ilasm` |
| `--check`               | Do not change the files that `fmt` formats, and fail if they are not formatted                                   |
| `--color <WHEN>`        | When to color the messages: `auto` (default), `always` or `never`                                                |
| `-q`, `--quiet`         | Do not show the progress, such as `Compiling`                                                                    |
| `-h`, `--help`          | Show the usage                                                                                                   |
| `-V`, `--version`       | Show the version, and the commit that the compiler was built from                                                |

With `adelie run`, write the options before the file. Everything after the file becomes an argument of the program. To pass `--` as the first argument, write `-- --`.

With `--color auto`, the messages are colored only when they are shown in a terminal. If the environment variable `NO_COLOR` is set, they are not colored.
