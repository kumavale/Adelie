# Changelog

The changes that affect programs written in Adelie. Until 1.0.0, a new minor version such as 0.4.0 can contain incompatible changes.

## Unreleased

### Incompatible changes

- Ranges always show whether they include the end. Write `0..<5` instead of `0..5`, and `0..<=5` instead of `0..=5` ([#288](https://github.com/kumavale/Adelie/pull/288))
- A `Result` that is not used is an error. Handle it with `?`, `match` and so on, or call `.ignore()`. A statement that does not use an iterator, such as `v.iter().map(f);`, is also an error ([#298](https://github.com/kumavale/Adelie/pull/298))
- .NET objects are created with `Size(300, 180)` instead of `Size::.ctor(300, 180)` ([#293](https://github.com/kumavale/Adelie/pull/293))
- `as` is only for the conversions that always succeed. To get the actual type of a .NET object, write `downcast::<i32>(object)` of `std::any` instead of `object as i32` ([#308](https://github.com/kumavale/Adelie/pull/308))
- A thread cannot change the variables outside of it, or use a value of .NET that may not be thread-safe, such as `StringBuilder`. Return the result from the closure, or use `std::sync` ([#268](https://github.com/kumavale/Adelie/pull/268))
- A closure in a `Mutex` or a channel needs `+ Send` in its type ([#298](https://github.com/kumavale/Adelie/pull/298))
- The type arguments of .NET types must be `Copy`. For example, use `HashMap` instead of `Dictionary<string, Vec<i32>>` ([#268](https://github.com/kumavale/Adelie/pull/268))
- While the result of a method such as `Enumerable::Where(&v, ..)` is in use, `v` cannot be changed ([#268](https://github.com/kumavale/Adelie/pull/268))
- `read_line!` returns `Option<string>`, which is `None` at the end of the input ([#266](https://github.com/kumavale/Adelie/pull/266))
- The messages of `panic!`, `assert!` and so on are written to the standard error output ([#266](https://github.com/kumavale/Adelie/pull/266))
- `unwrap` and `expect` of `Result` require `Debug` or `Display` for the type of the error ([#266](https://github.com/kumavale/Adelie/pull/266))
- Dividing an integer by the literal `0` is a compile error. An index of a `Vec` that is out of range throws `IndexOutOfRangeException` instead of `ArgumentOutOfRangeException` ([#300](https://github.com/kumavale/Adelie/pull/300))
- A program whose first file is named `lib.ad` is a library ([#307](https://github.com/kumavale/Adelie/pull/307))
- `adelie run` no longer creates files next to the source file. For a program without `adelie.toml`, they are in a directory for temporary files
- `dyn` is a keyword, so it cannot be used as a name ([#298](https://github.com/kumavale/Adelie/pull/298))
- Some mistakes that were ignored are errors: a type or a function named `_`, a space between a number and its type as in `1 u8`, anything between the type and `;` in `type Item = i32;` of an `impl`, an operator after a closure with a return type as in `|x| -> i32 { x } + 2`, `+ Send` after brackets as in `(dyn Show) + Send`, generic arguments of a type without generic parameters as in `i32::<i64>::MAX`, and `where` in an `extern` block
- Every error has a new number, such as `E0603` instead of `E0030` ([#309](https://github.com/kumavale/Adelie/pull/309))

### Added

- Language
  - Constants with `const`, type aliases, traits with type parameters, `let .. else`, `break` with a value, conditions such as `if let Some(n) = x && n > 0`, `Point { x: 1, ..base }`, `n @ 1..<=9`, and literals such as `r"C:\dir"`, `0xff` and `1_000` ([#288](https://github.com/kumavale/Adelie/pull/288))
  - `main` can return a `Result`, and `?` converts the error with `From` ([#288](https://github.com/kumavale/Adelie/pull/288))
  - Named arguments and default values, patterns of arrays and `Vec`, expressions in strings such as `"{user.age + 1}"`, and types that contain themselves without `Box` ([#295](https://github.com/kumavale/Adelie/pull/295))
  - References in fields, `Vec` and type arguments, slices (`&[T]`), and `dyn` types ([#298](https://github.com/kumavale/Adelie/pull/298))
  - `grid[x, y]` for your own types, structs with one field such as `struct Meters(f64);`, and `impl` for specific types such as `impl Stack<i32>` ([#299](https://github.com/kumavale/Adelie/pull/299))
  - `for` over your own collections, and types in functions ([#310](https://github.com/kumavale/Adelie/pull/310))
  - .NET objects can be created with their properties and events, as in `Form { Text: "Example" }` ([#293](https://github.com/kumavale/Adelie/pull/293))
- Standard library, which now has its own [docs](https://kumavale.github.io/Adelie/std/)
  - `std::collections` (`HashMap`, `HashSet`, `VecDeque` and `BinaryHeap`), `std::random`, dates and times in `std::time`, `std::io::stdin`, `parse`, `Debug`, the formats such as `{:>8.2}`, and many methods of `Vec` and `string` ([#266](https://github.com/kumavale/Adelie/pull/266))
  - `std::sync`, which shares values between threads safely ([#268](https://github.com/kumavale/Adelie/pull/268))
  - `std::process::Command`, `std::regex`, `std::path`, more functions in `std::fs` and `std::env`, mathematical functions, and calculations that detect an overflow such as `checked_add` ([#297](https://github.com/kumavale/Adelie/pull/297))
  - `std::any::downcast` ([#308](https://github.com/kumavale/Adelie/pull/308)) and `std::iter::unfold` ([#311](https://github.com/kumavale/Adelie/pull/311))
- Commands
  - `adelie new hello` creates a new program in the directory `hello`, and `adelie new --lib` creates a library. The source files are in `src`, and the files that the compiler creates in `.target`, which `adelie clean` deletes. The commands can also be run in `src`
  - `adelie test` runs the functions with `#[test]`, and `adelie fmt` formats the files ([#300](https://github.com/kumavale/Adelie/pull/300))
  - `adelie add`, `adelie update` and `adelie fetch` for the packages of NuGet, which are written in `adelie.toml` ([#305](https://github.com/kumavale/Adelie/pull/305), [#306](https://github.com/kumavale/Adelie/pull/306))
  - Libraries written in Adelie can be used with `path` in `adelie.toml` ([#307](https://github.com/kumavale/Adelie/pull/307))
  - `adelie explain E0101` shows the causes of an error and how to fix it ([#309](https://github.com/kumavale/Adelie/pull/309))
  - `adelie doc` writes the docs of a program ([#265](https://github.com/kumavale/Adelie/pull/265))
- Support for Vim and Neovim, in [editors/vim](editors/vim) ([#300](https://github.com/kumavale/Adelie/pull/300))
- A language server, `adelie lsp`. In [editors](https://kumavale.github.io/Adelie/getting-started/editors.html), it shows the errors and what you can write next while you write a program, fixes the errors, shows the types and the descriptions of the names, moves to their definitions, renames them, and formats the files
- The whole [grammar](https://kumavale.github.io/Adelie/syntax/grammar.html) of the language, in the docs

### Changed

- The lines in the source are shown when an exception is not handled, as in `at crate.main() in main.ad:line 4`
- The paths of the source files in the messages of `panic!` and so on start from the directory of `adelie.toml`, or of the first file if there is none. They no longer contain your user name when the file is specified with its full path
- `adelie --version` also shows the commit that the compiler was built from
- The exceptions of an index that is out of range, a key that is not in a `HashMap` and a division by `0` contain the position in the source ([#300](https://github.com/kumavale/Adelie/pull/300))
- Large programs compile faster. Programs also run faster, especially the ones that finish within a second, the ones that create closures in a loop, and the ones that use `HashMap`, `HashSet`, `VecDeque`, `File::write` or ranges of strings such as `text[1..<3]`
- More errors show how to fix them ([#293](https://github.com/kumavale/Adelie/pull/293), [#310](https://github.com/kumavale/Adelie/pull/310))

### Fixed

- A `Vec` or an array of values larger than 64 KB crashed the program. It is now a compile error, so put the values into `Box` ([#268](https://github.com/kumavale/Adelie/pull/268))
- `Eq` and `Hash` that were implemented for a type were not used in .NET, such as for the keys of a `Dictionary` ([#268](https://github.com/kumavale/Adelie/pull/268))
- On Windows, characters such as `é` and emojis were lost when the output was passed to a file or another program. It is now always UTF-8 ([#268](https://github.com/kumavale/Adelie/pull/268))
- A struct without fields could crash the program on .NET 11 ([#288](https://github.com/kumavale/Adelie/pull/288))
- `impl Trait<[i32; 3]> for Type`, `break 'a: loop { .. }`, and negative numbers, `..<10` and `i32::MAX` after `let`, as in `let -1 = n else { return };`, could not be compiled

### Security

- On Windows, the compiler followed symbolic links to the network, which could send the credentials of the user to others ([#268](https://github.com/kumavale/Adelie/pull/268))

## [0.3.0](https://github.com/kumavale/Adelie/releases/tag/v0.3.0) - 2026-12-27

- The .NET SDK 10.0 or later is required. The support for .NET 8 and 9 has ended
- On Linux, the executable files could not be run if the .NET SDK was the one distributed by Microsoft

## [0.2.0](https://github.com/kumavale/Adelie/releases/tag/v0.2.0) - 2026-12-27

Rebuilt for .NET 8.0 or later. Generics, traits, pattern matching, ownership and most of the standard library were added. See the [release notes](https://github.com/kumavale/Adelie/releases/tag/v0.2.0) for the details and the incompatible changes.

## [0.1.1](https://github.com/kumavale/Adelie/releases/tag/v0.1.1) - 2023-04-04

The last version for .NET Framework and Mono.

## [0.1.0](https://github.com/kumavale/Adelie/releases/tag/v0.1.0) - 2023-03-02

The first release.
