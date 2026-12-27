# Built-in functions

Built-in functions are called by adding `!` after their names.

## `print!`

Calls `System.Console.Write()`, and writes to the standard output of the console.  
If the first argument is a string literal, the [format](#format) is checked at compile time.

| Arguments             | Description                                                                                          |
| :-------------------- | :--------------------------------------------------------------------------------------------------- |
| `print!(i32)`         | The same as `Write(Int32)`. The other integer types are also shown in decimal                        |
| `print!(f32)`         | The same as `Write(Single)`                                                                          |
| `print!(f64)`         | The same as `Write(Double)`                                                                          |
| `print!(bool)`        | The same as `Write(Boolean)`                                                                         |
| `print!(char)`        | The same as `Write(Char)`                                                                            |
| `print!(string)`      | The same as `Write(String)`                                                                          |
| `print!(T)`           | Shows the result of `to_string()` if `T` implements [`Display`](../syntax/standard-trait.md#display) |
| `print!(string, ...)` | The same as `Write(String, Object[])`                                                                |

```rust
print!("hello");
print!(42);
print!("{}", 42);
```

## `println!`

Calls `System.Console.WriteLine()`, and writes to the standard output of the console.  
If the first argument is a string literal, the [format](#format) is checked at compile time.

| Arguments               | Description                                                                                          |
| :---------------------- | :--------------------------------------------------------------------------------------------------- |
| `println!()`            | The same as `WriteLine()`                                                                            |
| `println!(i32)`         | The same as `WriteLine(Int32)`. The other integer types are also shown in decimal                    |
| `println!(f32)`         | The same as `WriteLine(Single)`                                                                      |
| `println!(f64)`         | The same as `WriteLine(Double)`                                                                      |
| `println!(bool)`        | The same as `WriteLine(Boolean)`                                                                     |
| `println!(char)`        | The same as `WriteLine(Char)`                                                                        |
| `println!(string)`      | The same as `WriteLine(String)`                                                                      |
| `println!(T)`           | Shows the result of `to_string()` if `T` implements [`Display`](../syntax/standard-trait.md#display) |
| `println!(string, ...)` | The same as `WriteLine(String, Object[])`                                                            |

```rust
println!();
println!("hello");
println!(42);
println!("{}", 42);
```

## Format

The `{}` in the string are replaced with the values of the arguments after it, in order. To show `{` and `}`, write `{{` and `}}`.

```rust
println!("{} + {} = {}", 1, 2, 1 + 2);  // 1 + 2 = 3
println!("{{{}}}", "a");  // {a}
```

To show a variable, you can also write its name in `{}`. To show the value of an expression, such as a field, pass it as an argument.

```rust
let name = "Adelie";
let age = 3;
println!("{name}: {age}");  // Adelie: 3
println!("{name}: {}", age + 1);  // Adelie: 4
```

Numbers are always shown in the same way, such as `-1.5`, regardless of the regional settings (the culture of .NET) of the computer. This also applies to `to_string()`, `panic!` and `assert_eq!`. Only when you call a function of .NET yourself, such as `ToString`, the result depends on the settings.

Specifiers such as `{:?}` and `{0}` are not supported yet. To specify the number of digits and so on, use `ToString` or `String.Format` of .NET.

```rust
println!(3.14159.ToString("F2"));  // 3.14
println!(System::String::Format("{0:D5}", 42));  // 00042
```

## `read_line!`

Calls `System.Console.ReadLine()`, and waits for input from the console.

| Arguments      | Description                                |
| :------------- | :----------------------------------------- |
| `read_line!()` | Calls `ReadLine()`, and returns a `string` |

```rust
let input: string = read_line!();
println!(input);
```

## `include_str!`

Reads a file when the program is compiled, and embeds it in the program. The file is not needed to run the program.

| Arguments                 | Description                                                                                                  |
| :------------------------ | :----------------------------------------------------------------------------------------------------------- |
| `include_str!("a.txt")`   | Returns the text of the file as a `string`. It is a compile error if the file is not in UTF-8                |
| `include_bytes!("a.png")` | Returns the content of the file as a `Vec<u8>`                                                               |
| `include_dir!("assets")`  | Embeds all files in the directory and its subdirectories, and returns a [`std::embed::Dir`](std.md#stdembed) |

```rust
fn main() {
    let help = include_str!("help.txt");
    println!(help.trim());

    let assets = include_dir!("assets");
    match assets.get("images/logo.png") {
        Some(bytes) => println!("{} bytes", bytes.len()),
        None => println!("not found"),
    }
}
```

Write the path as a string literal. It is relative to the directory of the source file, and separated by `/`.

To prevent unrelated files from being embedded when you compile a program written by someone else, there are the following restrictions.

- Only the files in the directory of the first source file, or in its subdirectories, can be embedded
- Symbolic links cannot be embedded
- `include_dir!` ignores the files and directories whose names start with `.`, such as `.env` and `.git`. It cannot embed the directory of the first source file itself

The total size of the files is limited to 256 MiB.

Anyone who has the program can take the files out of it, so do not embed secrets such as passwords. If you embed files made by others, follow their licenses when you distribute the program.

## `assert!`

Asserts at runtime that the given value is `true`.  
If the assertion fails, it `panic!`s, and the program exits.

```rust
assert!(true);
assert!(1 == 1);
assert!(1 != 2);
```

If it fails, the expression is shown as it is written.

```rust
fn main() {
    assert!(1 == 2);
}
```

```text
panicked at 'assertion failed: 1 == 2', main.ad:2:5
```

## `assert_eq!`

Asserts at runtime that the two given values are equal.  
If the assertion fails, it `panic!`s, and the program exits.

The values are compared with [`Eq`](../syntax/standard-trait.md#eq-and-ord) if the type implements it. Otherwise, they are compared with the `Equals` method of .NET.

```rust
assert_eq!(true, true);
assert_eq!(1, 1);
assert_eq!("foo", "foo");
```

If it fails, both values are shown. If the type does not implement [`Display`](../syntax/standard-trait.md#display), the result of the `ToString` method of .NET is shown.

```rust
fn main() {
    assert_eq!(1 + 1, 3);
}
```

```text
panicked at 'assertion failed: `(left == right)`
  left: `2`
 right: `3`', main.ad:2:5
```

## `panic!`

Shows the message and the position of the `panic!`, and then calls `System.Environment.Exit(Int32)` to exit the current program.  
The exit code is `101`.

| Arguments             | Description                                           |
| :-------------------- | :---------------------------------------------------- |
| `panic!()`            | Shows `explicit panic`                                |
| `panic!(string, ...)` | Shows the message, with the same format as `println!` |

```rust
fn main() {
    panic!("panic with a message: {}", 42);
}
```

```text
panicked at 'panic with a message: 42', main.ad:2:5
```
