# AGENTS.md

Adelie is a statically typed language with a Rust-like syntax that runs on .NET. This repository contains its compiler, which is written in Rust without any dependencies on other crates.

## Commands

```sh
cargo fmt
cargo clippy --locked --all-targets -- -D warnings

# Run all of the tests. They start the compiler thousands of times, so it is faster to optimize it with the profile `ci`
cargo test --locked --profile ci

# Run only some of the tests: `for_loop.ad`, and the tests of compile errors whose names contain `closure`
cargo test --test e2e for_loop
cargo test --test compile_error closure

# Compile and run a program, or output only the IL to see what is generated
cargo run -- run examples/fizzbuzz/src/main.ad
cargo run -- build --emit il --output target/ examples/fizzbuzz/src/main.ad

# Measure the speed, or compare it with the one of the commit `main`
cargo bench
cargo bench -- --base main

# Format the files written in Adelie
cargo run -- fmt library/std/mod.ad examples/fizzbuzz/src/main.ad
```

- Before every commit, run `cargo fmt`, and make sure that clippy and all of the tests pass. Use the default settings of rustfmt. Format the `.ad` files and the code in the docs with `adelie fmt`, which is checked by `tests/fmt.rs`.
- The .NET SDK and ilasm are required. If ilasm is not installed, the compiler shows the commands to install it.

## Structure

| Path        | Description                                                                                                |
| :---------- | :--------------------------------------------------------------------------------------------------------- |
| `src`       | The compiler                                                                                               |
| `library`   | The standard library, which is embedded in the compiler. See [library/README.md](library/README.md)        |
| `tests`     | The tests. See [below](#tests)                                                                             |
| `benches`   | The benchmarks. See [below](#benchmarks)                                                                   |
| `docs`      | The docs for the users of the language, in English and Japanese. See [docs/README.md](docs/README.md)      |
| `examples`  | The sample programs. See [examples/README.md](examples/README.md)                                          |
| `editors`   | The support for editors. See [editors/vim/README.md](editors/vim/README.md)                                |

`compile` in `src/main.rs` runs the following phases. `check.rs` runs the ones until the errors are found, which the language server also uses. The errors are collected in `Errors` (`src/error`), and the compiler stops after the phase that found them.

1. `source.rs` loads the files, including the ones of `mod name;`, and `syntax/lexer.rs` splits them into tokens.
2. `syntax/parser` creates the AST (`syntax/ast.rs`) and registers the items in `Program` (`program`). `embed.rs` reads the files of `include_str!` and so on. `program/resolve` finds what a name refers to, and `program/traits` handles the traits and their implementations.
3. `codegen/item.rs` processes each function: `analysis/flow` checks that the variables are initialized, `analysis/typing` infers and checks the types, `analysis/flow` checks that moved values are not used, `analysis/borrow` checks that values are not changed while they are borrowed or used by another thread, and `codegen` generates the IL (`codegen/il.rs`) from the instructions (`codegen/inst.rs`), including the calls of `drop` for the values that are not used anymore (`codegen/drops.rs`). If there are no errors, `analysis/unused.rs` checks that every variable is used.
4. `dotnet` assembles the IL with ilasm, `dotnet/pdb.rs` embeds the lines in the source, which `codegen/debug.rs` records, as debug information, and `dotnet/apphost.rs` creates the executable file.

The functions with `#[test]` are skipped by `syntax/parser/test.rs`, except in `adelie test`, where `testing.rs` runs each of them in its own process.

`adelie fmt` only changes the spaces between the tokens and the comments. `formatter/layout.rs` decides the indentation, and `formatter/role.rs` the spaces. The result is not written if anything else would change.

`adelie fetch` gets the NuGet packages in `adelie.toml` with `dotnet restore`, and writes `adelie.lock` (`package/fetch.rs`). When a program is compiled, `package/installed.rs` finds the packages in `adelie.lock`, and their `.dll` files are used in the same way as the ones of `#[link]`. `adelie.lock` contains the files for every OS, and `package/asset.rs` chooses the ones to use. `adelie add` and `adelie update` find the latest versions with `dotnet package search` (`package/search.rs`), and change `adelie.toml` (`package/edit.rs`).

`package/layout.rs` finds the directory of `adelie.toml`, and every command uses it: the source files are in `src` (`package/manifest.rs`), and everything that the compiler creates is in `.target` (`output.rs`). Without `adelie.toml`, `adelie build` writes next to the source file, and `adelie run` to a directory for the temporary files of the user. `adelie clean` deletes what was created in the default places, except next to the source file.

`adelie new` writes the files in `library/template` (`package/create.rs`). They become a part of the programs of the users, so they are in `library`, which is licensed under MIT-0.

`package/workspace.rs` finds the libraries with `path` in `adelie.toml`, including the ones that they use. `syntax/parser` registers each of them as a module such as `<MyUtils>` in the root of `Program`, where `<std>` is the standard library, so that every path shows which library it belongs to (`program/krate.rs`).

`adelie doc` only reads the tokens of the files with `doc/extract.rs`, and writes the pages with `doc/render.rs`. `doc/reader.rs` reads the declarations and their descriptions, which the language server also uses.

The types of the .NET libraries are read from the assemblies by `dotnet/assembly.rs` and `dotnet/metadata.rs`, and converted to the types of Adelie by `program/library`.

`adelie lsp` is a language server (`lsp`), which communicates with editors through the standard input and output. `lsp/mod.rs` handles the messages, and `lsp/worker.rs` checks the whole program in another thread whenever a file is changed. `lsp/project.rs` finds the program that an open file belongs to. The parser and the type checker record what each name refers to in `program/names.rs`, and `lsp/index.rs` converts it to the descriptions and the places of the definitions, with `lsp/describe.rs` and `lsp/declaration.rs`. If a program has errors, it is checked again for these with `Sources::inspect`: `syntax/repair.rs` closes the brackets, and `analysis/tolerant.rs` checks the types as far as possible. Its errors are not shown.

`lsp/rename.rs` renames a name with the places in `lsp/index.rs`, checks the edited program again, and refuses the change if it causes an error or another name refers to something else. `lsp/fix` converts `Fix` in `error/fix.rs`, which the compiler attaches to the errors, to the edits of the files (`lsp/edit.rs`).

`lsp/assistant.rs` answers what can be written at the cursor (`lsp/completion.rs`) and the parameters of the function (`lsp/signature.rs`) in another thread, without waiting for `lsp/worker.rs`. It writes the name `CURSOR` at the cursor, and checks only the function that contains it. The parser and the type checker record what they expected there as `Context` in `program/names.rs`, and `program/resolve/candidates.rs` finds the names, which are also used to suggest similar names in the errors. When the syntax changes, also record the `Context` of the new places where names are written. Use the results of the compiler for every feature instead of adding lists of the syntax, the types or the methods.

`build.rs` finds the commit that `adelie --version` shows.

`adelie explain` shows the explanations of the errors in `error/explain`, which are embedded in the compiler. See [below](#errors).

Most of the syntax is handled by files with the same name in `syntax/parser`, `analysis/typing` and `codegen`, such as `pattern.rs` and `control.rs`. If a file or a function grows too large, split it by role.

## Errors

Every error and warning has a number, which is declared in `src/error/code.rs`.

- The errors with the same cause and the same way to fix them have the same number. Use an existing number if its explanation fits, and otherwise add a new one to the end of its category. The categories are based on what the user sees, not on the phases of the compiler.
- Never change a number after it is released, and never use a removed one for another error, because users search for them.
- Write the explanation in `src/error/explain/E0101.md`, only in English, with the causes, the wrong code, and the fixed code. Do not add it to `docs`.
- Start the wrong code with ` ```rust,error `, and the fixed code with ` ```rust `. `tests/explain.rs` checks that the wrong code only causes the errors of that number, and that the fixed code compiles.
- Show the message with the names and the types in the program, and how to fix it with `help` if it is clear. If an editor can apply it without the decisions of the user, also attach `Fix` with `suggest` or `fix`.

## Tests

Add tests for every change in behavior.

- `tests/*.ad`: programs that must compile and exit successfully. Check the values with `assert_eq!`. If the program prints something, write the expected output in comments after `// stdout:` at the end of the file. Add the name of a new file to `e2e_tests!` in `tests/e2e.rs`.
- `tests/compile_error/*.rs`: programs that must not compile, one file for each topic. Add the name of a new file to `main.rs`. Check the message and its position. A wrong program must always be reported as an error, and must never make the compiler panic or ilasm fail.
- `tests/linked`: programs that use `.dll` files, which are assembled from the `.il` files in the same directory. Write the tests in `mod.rs`.
- `tests/local_library`: a program that uses the libraries in the same directory, and the commands for libraries.
- `tests/package`: programs that use NuGet packages, which are created by the tests and fetched from a directory. The tests must not use the network.
- `tests/examples`: the programs in `examples`. Test the calculations with `#[test]` in the programs, and add them to `test_example` in `tests/cli.rs`.
- `tests/http`: a program that uses `std::http`. The server that it communicates with is in `mod.rs`.
- `tests/cli.rs`: the command line options.
- `tests/lsp.rs`: `adelie lsp`. It sends the messages of an editor. `src/lsp/worker.rs` also checks that the compiler does not panic for broken programs, `src/lsp/index.rs` that it finds what every name in `tests` and `examples` refers to, `src/lsp/assistant.rs` that some of these names are in the candidates at their places, `src/lsp/rename.rs` that they can be renamed, and `src/lsp/fix` that the fixes of the errors in the docs and `tests/compile_error` remove these errors. They check only some of the programs. After changing them, set `STEP` to a smaller number, and check more.
- `tests/fmt.rs`: `adelie fmt`, and whether the files in this repository are formatted.
- `tests/doc.rs`: `adelie doc`, and the code and the links in the descriptions of the standard library.
- `tests/guide.rs`: the code in `docs/src` and `README.md`. See [docs/README.md](docs/README.md#code).
- `tests/explain.rs`: `adelie explain`, and the code in the explanations of the errors.
- `src/syntax/grammar`: whether the compiler accepts the same programs as the grammar in `docs/src/syntax/grammar.md`. It compares all of the programs in this repository, and programs that are created from the grammar and by changing `sample.ad`. When the syntax changes, update the page, and write every new syntax in `sample.ad`.
- `tests/vim.rs`: `editors/vim`. It requires Vim, so it is not run by default. After changing `editors/vim` or the style of `adelie fmt`, run `cargo test --test vim -- --ignored`. When a keyword or a built-in function is added, a test of `src/syntax/lexer.rs` fails until it is also added to `syntax/adelie.vim`.
- `tests/webview`: a program that opens a window with `std::webview`. It is not run by default. After changing `std::webview`, run `cargo test --test e2e webview -- --ignored` on Windows.
- The tests must pass on both Windows and Linux. Mark the ones that require Windows with `#[cfg_attr(not(windows), ignore = "..")]`.

## Benchmarks

`cargo bench` measures the speed of the compiler, and of the programs that it compiled. Run `cargo bench -- --base main` after refactoring, or after changing what is done for every program. To measure only some of them, write a part of their names, such as `cargo bench -- --base main check`.

- With `--base`, the compiler of the commit is built, and is run at the same time as the current one, which includes the changes that are not committed, so that other programs affect both of them. `slower` and `faster` are shown only if the difference is at least 2% and is not a coincidence with a probability of 99%. To find a smaller difference, measure longer with `--seconds 30`. The default is 3 seconds for each of them.
- `the same IL` means that the compiler generates the same program as the one of the commit, so the program is not measured. Refactoring of `codegen` should show it for all of the programs.
- `benches/programs`: the programs whose speed is measured. Every file is measured as `run <name>`. Check the results with `assert_eq!`, and make it finish within about half a second.
- `benches/module.ad`: a module with various syntax. Its copies form a large program, which is used to measure the compiler. `benches/dotnet.ad` uses many .NET libraries.
- If a program cannot be compiled by the compiler of the commit, `error` is shown for it. Do not use new syntax in these files without a reason.
- `cargo test` runs each of them only once, and checks that it succeeds. The speed is not checked in the workflows, because it depends on the computer.

## Security

People compile programs written by others, so do not trust the source files, the linked `.dll` files, or the names of the files. Only running a compiled program may execute its code.

- Do not use `unsafe`. It is forbidden in `Cargo.toml`.
- Wrong input must be reported as an error. Do not use `unwrap`, indexing or unchecked arithmetic on values read from a file unless they have been checked, and make sure that every loop and recursion ends, even if a `.dll` contains circular references. In `syntax/parser`, recurse only through `Parser::nested`, which limits the depth.
- Escape everything that comes from the input: names in the IL with `escape_il_name`, strings in the IL with `Inst::Ldstr`, and text shown in the terminal with `printable`.
- Start other programs with `std::process::Command` and separate arguments, never through a shell. Pass paths with `to_argument`, so that they are not taken as options. Do not search for programs in the current directory or in relative paths.
- Only `adelie fetch`, `adelie add` and `adelie update` may access the network, because the user runs them for this purpose. The other commands must not access it, including network paths such as `\\server\share` and the symbolic links to them. Call `check_links` in `src/network.rs` before opening a file or checking if it exists.
- The commands that access the network must not execute the code in the packages, or use the settings of MSBuild and NuGet in the directory of the program. `adelie.lock` may be written by others, so check its values before using them as paths.
- `adelie lsp` checks programs written by others as soon as they are opened, so it must only read files. It must not write them or start other programs. The only exception is `extract_std` in `src/output.rs`, which copies a file of the standard library to open it in the editor. The content and the place of the copy do not depend on the program.
- Create temporary files only in `TempDir`, which other users cannot access.
- Do not write to the default places of the output through links, or trust the files that are already there, because `.target` may be a part of a program written by others. Call `refuse_links` in `src/output.rs`.
- In the workflows, give each job only the permissions that it needs, and pass values to `run` through `env` instead of `${{ }}`.
- Add a test that reproduces the problem when fixing a vulnerability.

## Rules

- Base the syntax on Rust, but do not simply copy it. If there is a better way to write something than in Rust, choose it, such as `0..<5` instead of `0..5`. Also adopt the strengths of .NET languages such as C# and F# where Adelie can benefit from them. Write the main differences from Rust in `docs/src/syntax/syntax.md`.
- Programs can use the .NET libraries (`System::*`) directly, but do not assume that they usually do. Provide what is commonly needed in the standard library, with names and types that suit Adelie.
- Write comments and commit messages in Japanese, except for the descriptions (`///` and `//!`) of the public items in `library/std`, which are published as the docs of the standard library. Write them in English. Write the messages of the compiler, the README files, and the comments in `examples` and the workflows in English.
- Write `docs` in English in `docs/src`, and translate every text into Japanese in `docs/po/ja.po`. The docs of the standard library are created from the comments in `library/std`, and translated in `docs/std/po/ja.po`. See [docs/README.md](docs/README.md#translation).
- When the language, the standard library or the command line options change, update `docs` and its translation in the same commit. The code in the docs must compile. Do not explain the language in the README files.
- Write the changes that affect programs or their authors in `Unreleased` of `CHANGELOG.md` in the same commit, in English. Start with what the programs have to change. Right before a release, replace `Unreleased` with the version and the date, and create the release notes from it.
- Support the versions of .NET that [Microsoft supports](https://dotnet.microsoft.com/platform/support/policy), which are 10.0 and 11.0 now. The oldest one is `OLDEST_DOTNET` in `src/dotnet/assembly.rs`. Run the tests with each of them in `.github/workflows/test.yaml`, or only with the oldest and the newest ones if there are more than two.
- Features that require a newer version of .NET than the oldest one can be added. Only the programs that use them may require that version, and using them with an older one must be reported as an error. The other programs must run on the oldest one.
- Until 1.0.0, increase the minor version for incompatible changes, such as dropping a version of .NET, and the patch version for the others, such as supporting a new one. Do not increase the version just because a new version of .NET is released.
- Change the version in `Cargo.toml` and `Cargo.lock` only right before a release, in a pull request that changes nothing else, and tag the commit that it adds to `main`. Do not change it in the pull requests of other changes, even if they are incompatible.
- Code that is included in the compiled programs must be licensed under MIT-0, so that users can distribute their programs without the license of Adelie. Do not add features that can make users violate other licenses unintentionally, such as embedding the .NET runtime.
- Do not install external tools such as ilasm automatically, and do not add files to manage them. Only show how to install them.
- Windows Forms is the only GUI library to support, except for `std::webview`, which shows HTML in a window of Windows Forms. Do not add cross-platform ones. Programs use `System::Windows::Forms` directly, so do not add a module that wraps it, such as `std::gui`.
- After changing `uses` in `.github/workflows`, update `actions.lock` with [`gh actions-lock`](https://github.com/github/gh-actions-lock). Do not edit it by hand.
- Commit each change separately, and do not push unless asked.
