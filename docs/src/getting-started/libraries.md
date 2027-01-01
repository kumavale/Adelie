# Libraries

Code that is used by several programs can be written as a library.

## Creating a library

A library is a directory that contains `src/lib.ad` instead of `src/main.ad`. The programs that use it can only use the items with `pub`.

`adelie new --lib` creates a library that contains a small function and its test.

```
$ adelie new --lib my_utils
   Created 'my_utils'
```

Then write your own functions and types in `src/lib.ad`.

```rust
// my_utils/src/lib.ad
pub struct Circle { radius: f64 }
impl Circle {
    pub fn new(radius: f64) -> Self { Self { radius } }
    pub fn radius(&self) -> f64 { self.radius }
}

pub fn greet(name: string) -> string { "Hello, " + name }

#[test]
fn greeting() { assert_eq!(greet("Adelie"), "Hello, Adelie"); }
```

It does not need a `main` function. Use `adelie check` to find the errors in it, and `adelie test` to run its [tests](../syntax/test.md).

```
$ cd my_utils
$ adelie check
$ adelie test
```

## Using a library

Write the directory of the library in `[dependencies]` of `adelie.toml` of the program.

```toml
[dependencies]
"MyUtils" = { path = "../my_utils" }
```

The name is used in the program in the same way as the name of a [module](../syntax/module.md).

```rust
use MyUtils::Circle;

fn main() {
    println!(MyUtils::greet("Adelie")); // Hello, Adelie
    println!(Circle::new(1.5).radius()); // 1.5
}
```

- You can choose any name, which does not have to be the same as the name of the directory. A name with dots, such as `"Taro.Markdown"`, is written as `Taro::Markdown` in the program
- If the name is the same as the one of a module or a type in the first file, or of an item that can be used without `use`, such as `Vec`, an error is shown. Write another name in `adelie.toml`
- The path is relative to the directory of `adelie.toml`. Separate the names of the directories with `/` on every OS
- A library without `adelie.toml` contains `lib.ad` directly, not in `src`

The library is compiled together with the program, and becomes a part of the executable file. If you use a library written by others, check its license before you distribute the program.

## Differences from modules

- In the library, `crate` is the library itself. The items with `pub(crate)` cannot be used by the program
- The files of [`mod name;`](../syntax/module.md#splitting-files), `include_str!` and so on, and [`#[link]`](../syntax/foreign-function-interface.md) are searched for in the directory of the library
- `adelie test` of the program does not run the tests of the library
- Variables that are not used in the library are errors only when you check the library itself

## Using other libraries in a library

A library can also use other libraries and [packages](packages.md). Write them in `adelie.toml` in the directory of the library.

- The names in this file can be used only in this library. To let the program use the items of another library, write `pub use`
- If several libraries use the same directory, it is only one library, even if its names are different. Libraries cannot use each other
- To download the packages that the libraries use, run `adelie fetch` in the directory of the program. If the libraries need different versions of the same package, the newest one of those is used. If it is newer than the one written in `adelie.toml` of the program, an error is shown, so write the newer version

## Implementing traits

A program can implement every [trait](../syntax/trait.md) for the types of the libraries, even if the trait is also defined in a library.

```rust
use MyUtils::Circle;

impl Display for Circle {
    fn to_string(&self) -> string { format!("a circle of {self.radius()}") }
}

fn main() {
    println!(Circle::new(1.5)); // a circle of 1.5
}
```

A library can do this only if the trait or the type is defined in the library itself. Otherwise, two libraries that contain the same `impl` could not be used together. Define a struct that contains the value, and implement the trait for it instead.

`Copy`, `Drop` and `Send` change how the values can be used, so only the library that defines the type can implement them. Programs cannot, either.
