# Methods of primitive types

These methods can be used without `use`.

```rust
println!("adelie".to_uppercase());  // ADELIE
println!(2.pow(10).max(1000));  // 1024
```

To call a method of a negative literal, enclose it in `()`. `-5.abs()` means the same as `-(5.abs())`.

```rust
println!((-5).abs());  // 5
println!(-5.abs());  // -5
```

You can also use the functions of the [standard traits](../syntax/standard-trait.md).

```rust
println!(1.cmp(&2) == std::cmp::Ordering::Less);  // True
println!(i32::default());  // 0
```

You can also use the methods of the corresponding .NET type, such as `System.String` for `string`.

```rust
println!("adelie".Substring(0, 3));  // ade
println!((255).ToString("X"));  // FF
println!(3.14159.ToString("F2"));  // 3.14
```

## Integer types

| Method          | Description                                       |
| :-------------- | :------------------------------------------------ |
| `abs()`         | The absolute value. Unsigned types do not have it |
| `min(other)`    | The smaller value                                 |
| `max(other)`    | The larger value                                  |
| `pow(exponent)` | The power. `exponent` is an `i32`                 |
| `to_string()`   | Converts it to a string                           |

## f32, f64

| Method           | Description                      |
| :--------------- | :------------------------------- |
| `abs()`          | The absolute value               |
| `min(other)`     | The smaller value                |
| `max(other)`     | The larger value                 |
| `powf(exponent)` | The power                        |
| `sqrt()`         | The square root                  |
| `floor()`        | Rounds it down                   |
| `ceil()`         | Rounds it up                     |
| `round()`        | Rounds it to the nearest integer |
| `to_string()`    | Converts it to a string          |

## bool

| Method        | Description                                    |
| :------------ | :--------------------------------------------- |
| `to_string()` | Converts it to a string: `"True"` or `"False"` |

## char

| Method            | Description                                              |
| :---------------- | :------------------------------------------------------- |
| `is_alphabetic()` | Whether it is a letter                                   |
| `is_numeric()`    | Whether it is a number, including characters such as `½` |
| `is_whitespace()` | Whether it is a whitespace character                     |
| `to_string()`     | Converts it to a string                                  |

## string

| Method                 | Description                                           |
| :--------------------- | :---------------------------------------------------- |
| `len()`                | The length: the number of UTF-16 characters           |
| `is_empty()`           | Whether the string is empty                           |
| `contains(pattern)`    | Whether it contains `pattern`                         |
| `starts_with(pattern)` | Whether it starts with `pattern`                      |
| `ends_with(pattern)`   | Whether it ends with `pattern`                        |
| `to_uppercase()`       | Converts it to uppercase                              |
| `to_lowercase()`       | Converts it to lowercase                              |
| `trim()`               | Removes the whitespace at both ends                   |
| `trim_start()`         | Removes the whitespace at the start                   |
| `trim_end()`           | Removes the whitespace at the end                     |
| `split(separator)`     | Splits it at `separator`, and returns a `Vec<string>` |
| `chars()`              | Returns a `Vec<char>` of the characters               |
| `to_bytes()`           | Returns a `Vec<u8>` of the text in UTF-8              |
| `to_string()`          | Returns the same string                               |

```rust
let words = "Hello, world".split(", ");
println!(words[1]);  // world
println!(words[0].chars()[4]);  // o
```

`string::from_utf8(&bytes)` converts a `Vec<u8>` in UTF-8 to a `string`. The result is a [`Result`](std.md#result). If the bytes are not in UTF-8, it is an error of [`std::io`](std.md#stdio).

```rust
let bytes = "π".to_bytes();
println!(bytes.len());  // 2
println!(string::from_utf8(&bytes).unwrap());  // π
```
