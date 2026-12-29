# Option and Result

`Option` is an [enum](data-types.md#enum-types) that shows that a value may be missing, and `Result` is one that shows that an operation may fail. Unlike `null` and the exceptions of .NET, it is a compile error if you forget to handle a missing value or a failure.

Both are defined in the standard library. They can be used without `use`, including `Some`, `None`, `Ok` and `Err`.

## Option

The value of an `Option<T>` is either `Some(value)`, which contains a value of type `T`, or `None`, which contains no value.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(3);
    numbers.push(8);
    println!(find_even(&numbers));  // Some(8)
    // Remove the last element and return it
    println!(numbers.pop());  // Some(8)
    println!(find_even(&numbers));  // None
}
fn find_even(numbers: &Vec<i32>) -> Option<i32> {
    for n in numbers {
        if *n % 2 == 0 {
            return Some(*n);
        }
    }
    None
}
```

Use [`match`](pattern.md), [`if let`](pattern.md#if-let-and-while-let) or [`let` with `else`](pattern.md#let-with-else) to take the value out.

```rust
fn main() {
    println!(message(Some("Taro")));  // Hello, Taro
    println!(message(None));  // Hello, guest
}
fn message(name: Option<string>) -> string {
    match name {
        Some(name) => "Hello, " + name,
        None => "Hello, guest",
    }
}
```

## Result

The value of a `Result<T, E>` is either `Ok(value)` if it succeeded, or `Err(error)` if it failed. The error can be of any type.

```rust
enum AgeError { Negative, TooLarge(i32) }

fn main() {
    show(check(20));  // OK: 20
    show(check(-1));  // negative
    show(check(999));  // too large: 999
}
fn check(age: i32) -> Result<i32, AgeError> {
    match age {
        ..<0 => Err(AgeError::Negative),
        0..<=150 => Ok(age),
        _ => Err(AgeError::TooLarge(age)),
    }
}
fn show(result: Result<i32, AgeError>) {
    match result {
        Ok(age) => println!("OK: {}", age),
        Err(AgeError::Negative) => println!("negative"),
        Err(AgeError::TooLarge(age)) => println!("too large: {}", age),
    }
}
```

If there is no value to return on success, use the [`()` type](data-types.md#unit-type) and write `Result<(), E>`. The value on success is `Ok(())`.

```rust
fn main() {
    println!(check_name("Taro"));  // Ok(())
    match check_name("") {
        Ok(()) => println!("ok"),
        Err(error) => println!(error),  // empty name
    }
}
fn check_name(name: string) -> Result<(), string> {
    if name.len() == 0 {
        return Err("empty name");
    }
    Ok(())
}
```

### Results that are not used

If you do not use a `Result`, it is a compile error, because you would not notice a failure. To show that a failure does not matter, call `ignore`.

```rust
use std::fs;

fn main() {
    fs::write("no_such_directory/a.txt", "a");  // compile error
    fs::remove_file("no_such_file.txt").ignore();
}
```

- `let _ = f();` and `f().ok();` are also errors, so that there is only one way to ignore a failure.
- A value of a type argument is not checked. In `fn repeat<T>(f: fn() -> T)`, a failure is not noticed if `T` is a `Result`. If you do not need the value, receive `fn()` instead.

## The ? operator

If you add `?` after an expression, the value inside `Some` or `Ok` is taken out. If it is `None` or `Err`, the function returns that value.

```rust
fn main() {
    println!(add("1", "2"));  // Ok(3)
    println!(add("1", "x"));  // Err(not a digit: x)
}
fn add(a: string, b: string) -> Result<i32, string> {
    Ok(digit(a)? + digit(b)?)
}
fn digit(text: string) -> Result<i32, string> {
    match text {
        "0" => Ok(0),
        "1" => Ok(1),
        "2" => Ok(2),
        _ => Err("not a digit: " + text),
    }
}
```

`digit(a)?` means the same as the following `match`.

```rust
fn double(a: string) -> Result<i32, string> {
    let n = match digit(a) {
        Ok(value) => value,
        Err(error) => return Err(error),
    };
    Ok(n * 2)
}
fn digit(text: string) -> Result<i32, string> {
    if text == "1" { Ok(1) } else { Err("not a digit: " + text) }
}
fn main() {
    println!(double("1"));  // Ok(2)
    println!(double("x"));  // Err(not a digit: x)
}
```

If you add it to a value of type `Result<(), E>`, the function returns only if it failed.

```rust
fn main() {
    println!(check_range(5, 1, 10));  // Ok(())
    println!(check_range(5, 6, 10));  // Err(5 is less than 6)
}
fn check_range(n: i32, min: i32, max: i32) -> Result<(), string> {
    check_order(min, n)?;
    check_order(n, max)?;
    Ok(())
}
fn check_order(a: i32, b: i32) -> Result<(), string> {
    if a <= b { Ok(()) } else { Err(b.to_string() + " is less than " + a.to_string()) }
}
```

`?` can only be used in functions that return the same kind of value: a function that returns an `Option` for an `Option`, and a function that returns a `Result` for a `Result`.

```rust
fn first(numbers: &Vec<i32>) -> Option<i32> {
    numbers.get(0)
}
fn main() {
    let numbers: Vec<i32> = Vec::new();
    println!(first(&numbers));  // None
    println!(first(&numbers)?);  // compile error
}
```

If the kinds are different, convert the value with a [method](../std/option.html#option).

```rust
fn main() {
    println!(total(Some(1), Ok(2)));  // Ok(3)
    println!(total(None, Ok(2)));  // Err(no value)
}
fn total(a: Option<i32>, b: Result<i32, string>) -> Result<i32, string> {
    let a = a.ok_or("no value")?;
    Ok(a + b?)
}
```

`?` in a [closure](closure.md) returns from the closure, not from the outer function.

```rust
fn main() {
    let add = |a: Option<i32>, b: Option<i32>| Some(a? + b?);
    println!(add(Some(1), Some(2)));  // Some(3)
    println!(add(Some(1), None));  // None
}
```

`main` can also return `Result<(), E>`, so you can use `?` in it. If it returns `Err`, the program writes the error to the standard error output, and exits with the exit code `1`. The type of the error must implement [`Display`](standard-trait.md#display).

```rust
use std::{fs, io};

fn main() -> Result<(), io::Error> {
    let text = fs::read_to_string("no_such_file.txt")?;
    println!(text);
    Ok(())
}
```

### Converting errors

If the error has a different type from the error of the function, `?` converts it with the trait [`From`](../std/convert.html). To collect several kinds of errors, define an `enum` with a value for each of them, and write `#[derive(From)]`. Every value that has exactly one field without a name can then be created from the type of the field.

```rust
use std::{fs, io};
use std::str::ParseError;

#[derive(From)]
enum ConfigError {
    Io(io::Error),
    Parse(ParseError),
    OutOfRange,
}
impl Display for ConfigError {
    fn to_string(&self) -> string {
        match self {
            ConfigError::Io(error) => "cannot read the file: " + error.to_string(),
            ConfigError::Parse(error) => "not a number: " + error.to_string(),
            ConfigError::OutOfRange => "the port must be from 1 to 65535",
        }
    }
}

fn read_port(path: string) -> Result<i32, ConfigError> {
    parse_port(fs::read_to_string(path)?)  // `io::Error` becomes `ConfigError::Io`
}
fn parse_port(text: string) -> Result<i32, ConfigError> {
    let port: i32 = text.parse()?;  // `ParseError` becomes `ConfigError::Parse`
    if port < 1 || port > 65535 { return Err(ConfigError::OutOfRange); }
    Ok(port)
}
fn main() {
    println!(parse_port("8080"));  // Ok(8080)
    println!(parse_port("0"));  // Err(the port must be from 1 to 65535)
    println!(read_port("no_such_file.txt").is_err());  // True
}
```

To convert an error in another way, implement the trait yourself, such as `impl From<ParseError> for ConfigError { .. }`.

If you do not need to distinguish the errors, use `string` as the type of the error. Every error that implements [`Display`](standard-trait.md#display) is converted to its message. This is useful for `main` and small programs.

```rust
use std::fs;

fn main() -> Result<(), string> {
    println!(add("1", "2")?);  // 3
    println!(add("1", "x").is_err());  // True
    let text = fs::read_to_string("no_such_file.txt")?;
    println!(text);
    Ok(())
}
fn add(a: string, b: string) -> Result<i32, string> {
    let b: i32 = b.parse().map_err(|error| "the second number is wrong: " + error.to_string())?;
    Ok(a.parse::<i32>()? + b)
}
```

Use `map_err`, as in `add`, to add more information to the error.

## Methods

This section shows the methods that are used often. See the page of the [standard library](../std/option.html#option) for all of them.

```rust
fn main() {
    let some = Some(5);
    let none: Option<i32> = None;
    // Use another value if there is no value
    println!(some.unwrap_or(0) + none.unwrap_or(1));  // 6
    // Convert the value only if there is one
    println!(some.map(|n| n * 2));  // Some(10)
    println!(none.map(|n| n * 2));  // None
    // Do the next step only if there is a value
    println!(some.and_then(|n| if n > 5 { Some("large") } else { None }));  // None
}
```

`unwrap()` takes the value out. If it is `None` or `Err`, the program shows where `unwrap()` was called and exits. Use it only when you know that there is a value.

```rust
fn main() {
    let none: Option<i32> = None;
    println!(none.unwrap());
}
```

```text
panicked at 'called `Option::unwrap()` on a `None` value', main.ad:3:19
```

If you take out the value of a type that is [not copied](ownership.md#types-that-are-copied), such as `Vec` and `Box`, the `Option` is moved. If the variable is `mut`, `take()` takes the value out and leaves `None` in its place.

```rust
struct Node { value: i32, next: Option<Node> }
struct Stack { head: Option<Node> }

impl Stack {
    fn push(&mut self, value: i32) {
        let next = self.head.take();
        self.head = Some(Node { value, next });
    }
    fn pop(&mut self) -> Option<i32> {
        let node = self.head.take()?;
        self.head = node.next;
        Some(node.value)
    }
}
fn main() {
    let mut stack = Stack { head: None };
    stack.push(1);
    stack.push(2);
    println!(stack.pop());  // Some(2)
    println!(stack.pop());  // Some(1)
    println!(stack.pop());  // None
}
```

## Implemented traits

If the type of the value inside implements them, `Option` and `Result` also implement the [standard traits](standard-trait.md) `Copy`, `Clone`, `Eq`, `Ord` and `Display`. `Option` also implements `Default`, whose value is `None`.

```rust
#[derive(Eq, Default)]
struct User { name: string, age: Option<i32> }

fn main() {
    println!(Some(1) == Some(1));  // True
    println!(None < Some(0));  // True
    println!(User::default().age);  // None
}
```

## References

To use the value inside without moving it, add `&` to match a reference.

```rust
fn main() {
    let items = Some(Vec::<i32>::new());
    if let Some(items) = &items {
        println!(items.len());  // 0
    }
    println!(items.is_some());  // True
}
```

They can also contain [references](ownership.md#storing-references), as in `Option<&T>`. This is useful to return a value that was found without copying it.

```rust
struct User { name: string, age: i32 }
fn oldest(users: &Vec<User>) -> Option<&User> {
    let mut found: Option<&User> = None;
    for user in users {
        match found {
            Some(other) if other.age >= user.age => {}
            _ => found = Some(user),
        }
    }
    found
}
fn main() {
    let users = Vec::from([User { name: "Taro", age: 20 }, User { name: "Hanako", age: 25 }]);
    if let Some(user) = oldest(&users) {
        println!(user.name);  // Hanako
    }
}
```
