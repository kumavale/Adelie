# std

The standard library is written in Adelie itself. The source is in [library/std](https://github.com/kumavale/Adelie/tree/main/library/std).  
Only the items that are used by the program are included in the output.

| Name                                           | `use`      | Description                             |
| :--------------------------------------------- | :--------- | :-------------------------------------- |
| [Built-in functions](builtin.md)               | Not needed | `println!` and so on                    |
| [Methods of primitive types](primitive.md)     | Not needed | `"a".len()` and so on                   |
| [`Box`](#box), [`Vec`](#vec)                   | Not needed | Types that contain values               |
| [`Option`](#option), [`Result`](#result)       | Not needed | Types for missing values and failures   |
| [Standard traits](../syntax/standard-trait.md) | Not needed | `Copy`, `Eq`, `Display` and so on       |
| [`std::cmp`](#stdcmp)                          | Needed     | The result of a comparison              |
| [`std::env`](#stdenv)                          | Needed     | The environment of the program          |
| [`std::iter`](#stditer)                        | Needed     | The results of the methods of iterators |
| [`std::ops`](#stdops)                          | Needed     | The operator traits, and ranges         |
| [`std::process`](#stdprocess)                  | Needed     | Exiting the program                     |
| [`std::thread`](#stdthread)                    | Needed     | Threads                                 |
| [`std::time`](#stdtime)                        | Needed     | Time                                    |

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

| Function        | Description                                                                                                                                     |
| :-------------- | :---------------------------------------------------------------------------------------------------------------------------------------------- |
| `Vec::new()`    | Creates an empty `Vec`                                                                                                                          |
| `v.push(value)` | Adds a value to the end                                                                                                                         |
| `v.pop()`       | Removes the last element, and returns it as an [`Option`](#option). Returns `None` if it is empty                                               |
| `v.len()`       | Returns the number of elements                                                                                                                  |
| `v[index]`      | Reads or writes an element                                                                                                                      |
| `v.iter()`      | Creates an [iterator](../syntax/iterator.md#vec) that copies the elements one by one. It can only be used if the type of the elements is `Copy` |
| `v.into_iter()` | Moves `v`, and creates an iterator that takes the elements out one by one                                                                       |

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

## std::iter

[`Iterator`](../syntax/iterator.md) can be used without `use`. The others are used when you write their types.

| Name                                                                   | Description                                                                        |
| :--------------------------------------------------------------------- | :--------------------------------------------------------------------------------- |
| `Iterator`                                                             | The types whose values can be taken out one by one                                 |
| `Map`, `Filter`, `Take`, `TakeWhile`, `Skip`, `StepBy`, `Chain`, `Rev` | The results of the methods with the same names                                     |
| `Step`                                                                 | The types that can be used in ranges. It is implemented by `i32`, `i64` and `char` |

```rust
use std::iter::Step;
use std::ops::Range;

fn last<T: Step>(range: Range<T>) -> Option<T> { range.rev().next() }
fn main() {
    println!(last(0..5));  // Some(4)
    println!(last('a'..'c'));  // Some(b)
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
