# std

The standard library is written in Adelie itself. The source is in [library/std](https://github.com/kumavale/Adelie/tree/main/library/std).  
Only the items that are used by the program are included in the output.

| Name                                           | `use`      | Description                                    |
| :--------------------------------------------- | :--------- | :--------------------------------------------- |
| [Built-in functions](builtin.md)               | Not needed | `println!` and so on                           |
| [Methods of primitive types](primitive.md)     | Not needed | `"a".len()` and so on                          |
| [`Box`](#box), [`Vec`](#vec)                   | Not needed | Types that contain values                      |
| [`Option`](#option), [`Result`](#result)       | Not needed | Types for missing values and failures          |
| [`Shared`](../syntax/dotnet-library.md#shared) | Not needed | References to .NET objects without owning them |
| [Standard traits](../syntax/standard-trait.md) | Not needed | `Copy`, `Eq`, `Display` and so on              |
| [`std::cmp`](#stdcmp)                          | Needed     | The result of a comparison                     |
| [`std::env`](#stdenv)                          | Needed     | The environment of the program                 |
| [`std::exception`](#stdexception)              | Needed     | Handling the exceptions of .NET                |
| [`std::fs`](#stdfs)                            | Needed     | Files                                          |
| [`std::io`](#stdio)                            | Needed     | The errors of reading and writing files        |
| [`std::iter`](#stditer)                        | Needed     | The results of the methods of iterators        |
| [`std::mem`](#stdmem)                          | Needed     | Replacing the values of variables              |
| [`std::ops`](#stdops)                          | Needed     | The operator traits, and ranges                |
| [`std::process`](#stdprocess)                  | Needed     | Exiting the program                            |
| [`std::thread`](#stdthread)                    | Needed     | Threads                                        |
| [`std::time`](#stdtime)                        | Needed     | Time                                           |

The items that need `use` can also be used by writing the whole path, as in `std::process::exit(0)`.  
The names that you define take precedence over the names of the standard library.

## Box

| Function          | Description                |
| :---------------- | :------------------------- |
| `Box::new(value)` | Puts the value on the heap |

```rust
let mut a = Box::new(42);
*a += 1;
println!(*a);  // 43
```

## Vec

| Function                 | Description                                                                                                                                                |
| :----------------------- | :--------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Vec::new()`             | Creates an empty `Vec`                                                                                                                                     |
| `v.push(value)`          | Adds a value to the end                                                                                                                                    |
| `v.pop()`                | Removes the last element, and returns it as an [`Option`](#option). Returns `None` if it is empty                                                          |
| `v.insert(index, value)` | Inserts a value at `index`, and shifts the elements after it                                                                                               |
| `v.remove(index)`        | Removes the element at `index`, and returns it                                                                                                             |
| `v.truncate(len)`        | Keeps the first `len` elements, and removes the rest                                                                                                       |
| `v.clear()`              | Removes all elements                                                                                                                                       |
| `v.len()`                | Returns the number of elements                                                                                                                             |
| `v[index]`               | Reads or writes an element                                                                                                                                 |
| `v.iter()`               | Creates an [iterator](../syntax/iterator.md#arrays-and-vec) that copies the elements one by one. It can only be used if the type of the elements is `Copy` |
| `v.into_iter()`          | Moves `v`, and creates an iterator that takes the elements out one by one                                                                                  |

```rust
let mut v = Vec::new();
v.push(1);
v.push(2);
v[0] = 10;
v[1] += 1;
println!(v[0] + v[1]);  // 13
```

`Vec` implements the [standard traits](../syntax/standard-trait.md#types-that-already-implement-them) `Clone`, `Default`, `Eq` and `Ord`.

```rust
let mut a = Vec::new();
a.push(1);
let mut b = a.clone();
println!(a == b);  // True
b.push(2);
println!(a < b);  // True
```

## Option

An enum that is either `Some(value)`, which shows that there is a value, or `None`, which shows that there is none. See [Option and Result](../syntax/option-result.md) for how to use it.

| Function                            | Description                                                                             |
| :---------------------------------- | :-------------------------------------------------------------------------------------- |
| `o.is_some()`, `o.is_none()`        | Whether there is a value, or none                                                       |
| `o.is_some_and(f)`                  | Whether there is a value, and `f` returns `true` for it                                 |
| `o.unwrap()`                        | Takes the value out. `panic!`s if it is `None`                                          |
| `o.expect(message)`                 | The same as `unwrap()`, but shows `message` if it is `None`                             |
| `o.unwrap_or(value)`                | Takes the value out. Returns `value` if it is `None`                                    |
| `o.unwrap_or_else(f)`               | Takes the value out. Returns the result of `f()` if it is `None`                        |
| `o.unwrap_or_default()`             | Takes the value out. Returns `T::default()` if it is `None`                             |
| `o.map(f)`                          | Converts the value with `f`                                                             |
| `o.map_or(value, f)`                | Converts the value with `f`, and returns it. Returns `value` if it is `None`            |
| `o.and_then(f)`                     | Passes the value to `f`, and returns the resulting `Option`                             |
| `o.filter(f)`                       | Becomes `None` if `f` returns `false`. A reference to the value is passed to `f`        |
| `o.or(other)`, `o.or_else(f)`       | Returns `other` or the result of `f()` if it is `None`                                  |
| `o.ok_or(error)`, `o.ok_or_else(f)` | Converts it to a `Result`. If it is `None`, the error is `error` or the result of `f()` |
| `o.take()`                          | Returns the current value, and leaves `None` in its place                               |
| `o.replace(value)`                  | Returns the current value, and leaves `Some(value)` in its place                        |

```rust
let mut o = Some(3);
println!(o.filter(|n| *n > 5));  // None
println!(o.or(Some(1)));  // Some(3)
println!(o.replace(4));  // Some(3)
println!(o.take());  // Some(4)
println!(o.is_none());  // True
```

## Result

An enum that is either `Ok(value)`, which shows success, or `Err(error)`, which shows failure.

| Function                  | Description                                                                         |
| :------------------------ | :---------------------------------------------------------------------------------- |
| `r.is_ok()`, `r.is_err()` | Whether it succeeded, or failed                                                     |
| `r.ok()`                  | Returns the value of `Ok` as an `Option`                                            |
| `r.err()`                 | Returns the error of `Err` as an `Option`                                           |
| `r.unwrap()`              | Takes the value out. If it is `Err`, shows the error and `panic!`s                  |
| `r.expect(message)`       | The same as `unwrap()`, but shows `message` and the error if it is `Err`            |
| `r.unwrap_err()`          | Takes the error out. If it is `Ok`, shows the value and `panic!`s                   |
| `r.unwrap_or(value)`      | Takes the value out. Returns `value` if it is `Err`                                 |
| `r.unwrap_or_else(f)`     | Takes the value out. If it is `Err`, returns the result of passing the error to `f` |
| `r.unwrap_or_default()`   | Takes the value out. Returns `T::default()` if it is `Err`                          |
| `r.map(f)`                | Converts the value with `f`                                                         |
| `r.map_or(value, f)`      | Converts the value with `f`, and returns it. Returns `value` if it is `Err`         |
| `r.map_err(f)`            | Converts the error with `f`                                                         |
| `r.and_then(f)`           | Passes the value to `f`, and returns the resulting `Result`                         |
| `r.or_else(f)`            | Passes the error to `f`, and returns the resulting `Result`                         |

```rust
let ok: Result<i32, string> = Ok(3);
let err: Result<i32, string> = Err("failed");
println!(ok.map(|n| n + 1));  // Ok(4)
println!(err.map_err(|e| e.len()));  // Err(6)
println!(err.ok());  // None
println!(err.unwrap_or_else(|e| e.len()));  // 6
```

To use `unwrap()` and `expect()`, the type of the error must implement [`Display`](../syntax/standard-trait.md#display).

## std::cmp

`Ordering` is an enum that represents the result of a comparison with [`cmp`](../syntax/standard-trait.md#eq-and-ord): `Less`, `Equal` or `Greater`.

| Function        | Description                                         |
| :-------------- | :-------------------------------------------------- |
| `o.reverse()`   | Reverses the order                                  |
| `o.then(other)` | Returns `other` if it is `Equal`, and `o` otherwise |

```rust
use std::cmp::Ordering;

fn main() {
    let order = 1.cmp(&2);
    println!(order == Ordering::Less);  // True
    println!(order.reverse() == Ordering::Greater);  // True
    println!(Ordering::Equal.then(order) == Ordering::Less);  // True
}
```

## std::env

| Function | Description                                                                                                |
| :------- | :--------------------------------------------------------------------------------------------------------- |
| `args()` | Returns the command line arguments as a `Vec<string>`. The first element is the path of the program itself |

```rust
use std::env;

fn main() {
    let args = env::args();
    for i in 1..args.len() {
        println!(args[i]);
    }
}
```

```
$ adelie run -q main.ad foo bar
foo
bar
```

## std::exception

| Function         | Description                                                                                                                                      |
| :--------------- | :----------------------------------------------------------------------------------------------------------------------------------------------- |
| `catch(closure)` | Calls `closure`, and returns its value in `Ok`. If an [exception](../syntax/dotnet-library.md#exceptions) of .NET is thrown, returns it in `Err` |

## std::fs

Reads and writes files. The text is in UTF-8. The results are a [`Result`](#result) whose error is [`std::io::Error`](#stdio), except for `exists`.

| Function               | Description                                                                      |
| :--------------------- | :------------------------------------------------------------------------------- |
| `read_to_string(path)` | Returns the whole text of the file                                               |
| `write(path, text)`    | Writes `text` to the file. The original text is removed                          |
| `copy(from, to)`       | Copies the file. If `to` already exists, it is overwritten                       |
| `rename(from, to)`     | Renames or moves the file or the directory. If `to` is a file, it is overwritten |
| `remove_file(path)`    | Removes the file                                                                 |
| `create_dir_all(path)` | Creates the directory, together with the directories that contain it             |
| `exists(path)`         | Returns whether there is a file or a directory, as a `bool`                      |

`File` is an open file. It is closed when it is [dropped](../syntax/ownership.md#dropping-values), so you do not need to close it yourself.

| Function             | Description                                                                                                                         |
| :------------------- | :---------------------------------------------------------------------------------------------------------------------------------- |
| `File::open(path)`   | Opens the file for reading                                                                                                          |
| `File::create(path)` | Opens the file for writing. The original text is removed                                                                            |
| `File::append(path)` | Opens the file for adding text to the end                                                                                           |
| `f.read_line()`      | Reads the next line as an `Option<string>`, without the line break (`\n` or `\r\n`). It is `None` at the end of the file            |
| `f.read_to_string()` | Reads the rest of the text                                                                                                          |
| `f.lines()`          | Moves `f`, and creates an [iterator](../syntax/iterator.md) that reads the lines one by one. The values are `Result<string, Error>` |
| `f.write(text)`      | Writes `text`. It does not add a line break                                                                                         |
| `f.flush()`          | Writes the text that is still in memory to the file. This is also done when the file is closed                                      |

```rust
use std::fs::{self, File};
use std::io::Error;

fn main() {
    match count_fruits("fruits.txt") {
        Ok(count) => println!(count),  // 2
        Err(error) => println!("cannot count: {error}"),
    }
}
fn count_fruits(path: string) -> Result<i32, Error> {
    save(path)?;
    let mut count = 0;
    for line in File::open(path)?.lines() {
        if line? != "" { count += 1; }
    }
    fs::remove_file(path)?;
    Ok(count)
}
fn save(path: string) -> Result<(), Error> {
    let mut file = File::create(path)?;
    file.write("apple\n\n")?;
    file.write("banana\n")
}
```

If the text cannot be written when the file is closed, a .NET exception is thrown. Call `flush()` at the end to receive the error as a `Result`. If `write` or `flush` fails, the file is closed.

## std::io

`Error` is the error of reading and writing files. `println!` shows its message.

| Function                    | Description                                      |
| :-------------------------- | :----------------------------------------------- |
| `e.kind()`                  | Returns the kind of the error, as an `ErrorKind` |
| `e.to_string()`             | Returns the message                              |
| `Error::new(kind, message)` | Creates an error                                 |

| `ErrorKind`        | Description                                                      |
| :----------------- | :--------------------------------------------------------------- |
| `NotFound`         | The file or the directory does not exist                         |
| `PermissionDenied` | You are not allowed to read or write it                          |
| `InvalidInput`     | The path is not correct                                          |
| `InvalidData`      | The text is not in UTF-8                                         |
| `Other`            | The other errors, such as when another program is using the file |

```rust
use std::fs;
use std::io::ErrorKind;

fn main() {
    let settings = match fs::read_to_string("settings.txt") {
        Ok(text) => text,
        // Use the default settings if there is no file
        Err(error) if error.kind() == ErrorKind::NotFound => "default",
        Err(error) => panic!("cannot read the settings: {error}"),
    };
    println!(settings);  // default
}
```

## std::iter

[`Iterator`](../syntax/iterator.md) can be used without `use`. The others are used when you write their types.

| Name                                                                                       | Description                                                                        |
| :----------------------------------------------------------------------------------------- | :--------------------------------------------------------------------------------- |
| `Iterator`                                                                                 | The types whose values can be taken out one by one                                 |
| `Map`, `Filter`, `Take`, `TakeWhile`, `Skip`, `StepBy`, `Chain`, `Rev`, `Enumerate`, `Zip` | The results of the methods with the same names                                     |
| `Step`                                                                                     | The types that can be used in ranges: integer types and `char`                     |

```rust
use std::iter::Step;
use std::ops::Range;

fn last<T: Step>(range: Range<T>) -> Option<T> { range.rev().next() }
fn main() {
    println!(last(0..5));  // Some(4)
    println!(last('a'..'c'));  // Some(b)
}
```

## std::mem

These functions are used to take a value out of a place that must always contain a value, such as a field that `&mut self` refers to.

| Function                | Description                                                                             |
| :---------------------- | :-------------------------------------------------------------------------------------- |
| `replace(place, value)` | Puts `value` in `place`, and returns the original value                                 |
| `take(place)`           | Puts `T::default()` in `place`, and returns the original value                          |
| `swap(a, b)`            | Swaps the values of `a` and `b`                                                         |
| `drop(value)`           | [Drops](../syntax/ownership.md#dropping-values) the value. It can be used without `use` |

```rust
use std::mem;

struct Editor { text: Vec<string> }
impl Editor {
    fn save(&mut self) -> Vec<string> { mem::take(&mut self.text) }
}
fn main() {
    let mut editor = Editor { text: Vec::new() };
    editor.text.push("Hello");
    println!(editor.save().len());  // 1
    println!(editor.text.len());  // 0

    let mut a = 1;
    let mut b = 2;
    mem::swap(&mut a, &mut b);
    println!("{} {}", a, b);  // 2 1
    println!(mem::replace(&mut a, 3));  // 2
    println!(a);  // 3
}
```

## std::ops

These traits represent the types that can calculate with [operators](../syntax/standard-trait.md#operators) such as `+`. You do not need `use` if you only use the operators.

| Trait                             | Types that implement it |
| :-------------------------------- | :---------------------- |
| `Add`                             | Numbers, `string`       |
| `Sub`, `Mul`, `Div`, `Rem`, `Neg` | Numbers                 |

```rust
use std::ops::{Add, Mul};

fn square_sum<T: Add + Mul + Copy>(a: T, b: T) -> T { a * a + b * b }
fn main() {
    println!(square_sum(3, 4));  // 25
    println!(square_sum(0.5, 1.0));  // 1.25
}
```

The types of [ranges](../syntax/iterator.md#ranges) are also in `std::ops`.

| Type                | How to create it                     | Fields         |
| :------------------ | :----------------------------------- | :------------- |
| `Range<T>`          | `a..b`                               | `start`, `end` |
| `RangeInclusive<T>` | `a..=b`, `RangeInclusive::new(a, b)` | None           |

## std::process

| Function     | Description                                                       |
| :----------- | :---------------------------------------------------------------- |
| `exit(code)` | Exits the program. `code` is the exit code, and `0` means success |

```rust
use std::process::exit;

fn main() {
    println!("done");
    exit(0);
}
```

## std::thread

| Function          | Description                                      |
| :---------------- | :----------------------------------------------- |
| `sleep(duration)` | Stops the current thread for at least `duration` |

## std::time

`Duration` represents a length of time.

| Function                                                        | Description                                          |
| :-------------------------------------------------------------- | :--------------------------------------------------- |
| `Duration::from_secs(n)`                                        | Creates it from seconds                              |
| `Duration::from_millis(n)`                                      | Creates it from milliseconds                         |
| `Duration::from_micros(n)`                                      | Creates it from microseconds                         |
| `Duration::from_nanos(n)`                                       | Creates it from nanoseconds                          |
| `d.as_secs()`, `d.as_millis()`, `d.as_micros()`, `d.as_nanos()` | Converts it to an integer. The fraction is discarded |
| `d.as_secs_f64()`                                               | Returns the seconds as an `f64`                      |

`Instant` represents a point in time. It is used to measure how much time has passed.

| Function               | Description                 |
| :--------------------- | :-------------------------- |
| `Instant::now()`       | The current time            |
| `a.elapsed()`          | The time from `a` until now |
| `b.duration_since(&a)` | The time from `a` to `b`    |

Both can be compared with `==`, `<` and so on. They are [`Copy`](../syntax/standard-trait.md#copy), so they are not moved.

```rust
use std::thread;
use std::time::{Duration, Instant};

fn main() {
    let start = Instant::now();
    thread::sleep(Duration::from_millis(100));
    println!(start.elapsed() >= Duration::from_millis(100));  // True
    println!(Duration::from_millis(1500).as_secs_f64());  // 1.5
}
```
