# Comments

## Line comments

The characters from `//` to the end of the line are a line comment.

```rust
// this is a comment
let n = 1 + 1; // comment too
println!(n); // 2
```

## Block comments

The characters enclosed in `/*` and `*/` are a block comment.  
Block comments can be nested, and can span several lines.

```rust
/* comment */
/*
    /* comment
       // comment
    */
*/
println!(/* 1 + */ 1); // 1
```

## Doc comments

The lines that start with `///` describe the item after them, such as a function, a type, a field or a method. The lines that start with `//!` at the start of a file or a `mod` describe the whole module. Both are written in Markdown.

```rust
//! Functions for temperatures.

/// Converts a temperature from Celsius to Fahrenheit.
///
/// It returns `32.0` for `0.0`.
pub fn to_fahrenheit(celsius: f64) -> f64 { celsius * 1.8 + 32.0 }

fn main() { println!(to_fahrenheit(100.0)); } // 212
```

`adelie doc` writes the docs of everything that is `pub`, one page for each module. They are written to `.target/doc`, or to `doc` if there is no [`adelie.toml`](../getting-started/compile-and-run.md#where-the-files-are-created). The directory can be changed with `-o`.

```
$ adelie doc -o docs/src
```

The pages are written in Markdown, together with a table of contents, `SUMMARY.md`, so that [mdBook](https://rust-lang.github.io/mdBook/) can convert them to HTML. The docs of the [standard library](../standard-library/standard-library.md) are also created like this.

The command only reads the declarations. To find mistakes in the program, use `adelie check`.

