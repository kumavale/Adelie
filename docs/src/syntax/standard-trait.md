# Standard traits

To compare the structs and enums that you define with `==`, calculate with `+`, or show them with `println!`, implement the [traits](trait.md) of the standard library.

| Trait                                                  | What it lets you do                                                                     | Can be derived |
| :----------------------------------------------------- | :-------------------------------------------------------------------------------------- | :------------: |
| [`Copy`](#copy)                                        | Copy the value instead of moving it                                                     | Yes            |
| [`Clone`](#clone)                                      | Copy the value with `a.clone()`                                                         | Yes            |
| [`Default`](#default)                                  | Create a fixed initial value with `T::default()`                                        | Yes            |
| [`Eq`](#eq-and-ord)                                    | Compare with `==` and `!=`                                                              | Yes            |
| [`Ord`](#eq-and-ord)                                   | Compare with `<`, `<=`, `>` and `>=`                                                    | Yes            |
| [`Hash`](../std/hash.html)                             | Use the value as a key of [`HashMap`](data-types.md#other-collections)                  | Yes            |
| [`Display`](#display)                                  | Show the value with `println!` and so on, and convert it to a string with `to_string()` | No             |
| [`Debug`](#debug)                                      | Show the contents with `{:?}`, to find mistakes                                         | Yes            |
| [`From`](option-result.md#converting-errors)           | Create the value from a value of another type, and convert errors with `?`              | Only for enums |
| [`Drop`](#drop)                                        | Do something when the value is not used anymore                                         | No             |
| [`Send`](#send)                                        | Use the value on another thread                                                         | Not necessary  |
| [`Add`, `Mul`, `BitAnd`, `Not` and so on](#operators)  | Calculate with operators such as `+`, `*`, `&` and `!`                                  | Only for [structs with one field](struct.md#structs-with-one-field) |
| [`Index`, `IndexMut`](#indexing)                       | Use the elements with `x[i]`                                                            | No             |
| [`Iterator`](iterator.md)                              | Take the values out one by one with `for`, and use `map` and so on                      | No             |
| [`ToJson`, `FromJson`](../std/json.html)               | Convert to and from JSON                                                                | Yes            |

Import the names of the operator traits, `Index`, `IndexMut`, `Debug`, `Hash`, `ToJson` and `FromJson` before using them, as in `use std::ops::Add;`. This is not necessary to derive them. The other traits can be used without `use`.

## Deriving traits

The traits with "Yes" in the table above are implemented automatically if you write `#[derive(..)]` before the declaration.

```rust
#[derive(Copy, Eq)]
struct Point { x: i32, y: i32 }

fn main() {
    let a = Point { x: 1, y: 2 };
    let b = a;
    println!(a == b);  // True
    println!(a == Point { x: 1, y: 3 });  // False
}
```

The types of all fields must implement the same trait.

```rust
struct Name { value: string }
#[derive(Eq)]  // compile error
struct User { id: i32, name: Name }
```

For a [generic](generics.md) struct, the trait can be used only if the type arguments also implement it.

```rust
#[derive(Copy, Clone, Eq)]
struct Pair<A, B> { first: A, second: B }

fn main() {
    let a = Pair { first: 1, second: "a" };
    let b = a;
    println!(a == b);  // True

    let c = Pair { first: 1, second: Vec::<i32>::new() };
    println!(c == c.clone());  // True
    // `Vec` is not `Copy`, so it is moved
    let d = c;
    println!(d.first);  // 1
    println!(c.first);  // compile error
}
```

## Copy

The values of a type that implements `Copy` are copied instead of [moved](ownership.md). The original variable can still be used.

`Copy` has no functions, so write nothing in `impl`. It cannot be implemented if the type has a field whose type is not `Copy`, such as `Vec` and `Box`.

```rust
struct Point { x: i32, y: i32 }
impl Copy for Point {}

struct Line { points: Vec<Point> }
impl Copy for Line {}  // compile error
```

## Clone

`clone()` creates another copy of the same value. For an array or a `Vec`, the elements are also copied.

```rust
#[derive(Clone)]
struct Line { name: string, points: Vec<i32> }

fn main() {
    let mut a = Line { name: "a", points: Vec::new() };
    let b = a.clone();
    a.points.push(1);
    println!("{} {}", a.points.len(), b.points.len());  // 1 0
}
```

The types that implement `Copy` can use `clone()` even if they do not implement `Clone`.

## Default

`default()` creates a fixed initial value: `0` for numbers, `false` for `bool`, `'\0'` for `char`, and an empty one for `string` and `Vec`.

For an enum, add `#[default]` to the variant that is the initial value. It cannot be added to a variant with fields. The fields of the other variants do not have to implement `Default`.

```rust
#[derive(Copy, Eq, Default)]
enum Mode { Slow, #[default] Normal, Fast }

#[derive(Default)]
struct Config { size: i32, name: string, mode: Mode }

fn main() {
    let config = Config::default();
    println!("{} [{}]", config.size, config.name);  // 0 []
    println!(config.mode == Mode::Normal);  // True
    // The type is also determined by how the value is used
    let n: f64 = Default::default();
    println!(n);  // 0
}
```

## Eq and Ord

`Eq` lets you compare with `==` and `!=`, and `Ord` with `<`, `<=`, `>` and `>=`. To implement `Ord`, you must also implement `Eq`.

If they are implemented with `#[derive(..)]`, the order is as follows.

- Structs: the fields are compared in the order of their declaration, and the first one that is different decides
- Enums: the order of the values converted to integers. If you do not specify them, the variant written first is smaller. If the variants are the same, the fields are compared in the same way as for structs

```rust
#[derive(Copy, Eq, Ord)]
struct Version { major: i32, minor: i32 }
#[derive(Copy, Eq, Ord)]
enum Level { Low, Middle, High }
#[derive(Copy, Eq, Ord)]
enum Rank { None, Number(i32) }

fn main() {
    println!(Version { major: 1, minor: 9 } < Version { major: 2, minor: 0 });  // True
    println!(Version { major: 1, minor: 9 } < Version { major: 1, minor: 10 });  // True
    println!(Level::High > Level::Middle);  // True
    println!(Rank::None < Rank::Number(-1));  // True
    println!(Rank::Number(1) < Rank::Number(2));  // True
}
```

To implement them yourself, write the function `eq` for `Eq`, and `cmp` for `Ord`. `cmp` returns the enum `std::cmp::Ordering`.

```rust
use std::cmp::Ordering;

struct Task { priority: i32, name: string }
impl Eq for Task {
    fn eq(&self, other: &Self) -> bool {
        self.priority == other.priority && self.name == other.name
    }
}
// The one with the larger `priority` comes first. If it is the same, sort by `name`
impl Ord for Task {
    fn cmp(&self, other: &Self) -> Ordering {
        other.priority.cmp(&self.priority).then(self.name.cmp(&other.name))
    }
}
fn main() {
    println!(Task { priority: 5, name: "b" } < Task { priority: 1, name: "a" });  // True
    println!(Task { priority: 5, name: "b" } < Task { priority: 5, name: "a" });  // False
}
```

| `a.cmp(&b)`         | Meaning        |
| :------------------ | :------------- |
| `Ordering::Less`    | `a` is smaller |
| `Ordering::Equal`   | They are equal |
| `Ordering::Greater` | `a` is larger  |

`Ordering` has the methods `reverse()`, which reverses the order, and `then(other)`, which uses another result if they are equal.

### Comparing references

Comparing values does not move them. Comparing two references compares the values they refer to. You cannot compare a reference with a value.

```rust
#[derive(Eq)]
struct Name { value: string }

fn is_same(a: &Name, b: &Name) -> bool { a == b }
fn main() {
    let a = Name { value: "a" };
    println!(is_same(&a, &Name { value: "a" }));  // True
    println!(a == *&a);  // True
    println!(a == &a);  // compile error
}
```

### Values that are not numbers

If you directly compare two `f64` values and one of them is not a number (`NaN`), such as `0.0 / 0.0`, the result is always `false`, except for `!=`.

In comparisons through a bound such as `T: Ord`, and in the ones implemented with `#[derive(..)]`, `NaN` is equal to `NaN`, and smaller than any other number.

```rust
fn is_less<T: Ord>(a: T, b: T) -> bool { a < b }
fn main() {
    let nan = 0.0 / 0.0;
    println!(nan < 1.0);  // False
    println!(is_less(nan, 1.0));  // True
}
```

`f64` also implements `Eq` and `Ord`, so there are no traits that correspond to `PartialEq` and `PartialOrd` of Rust.

## Display

For `Display`, write the function `to_string`. It is used when the value is shown with `println!`, `print!`, `panic!` and so on.

```rust
struct Point { x: i32, y: i32 }
impl Display for Point {
    fn to_string(&self) -> string {
        "(" + self.x.to_string() + ", " + self.y.to_string() + ")"
    }
}
fn main() {
    let a = Point { x: 1, y: 2 };
    println!(a);  // (1, 2)
    println!("{} - {}", a, Point { x: 3, y: 4 });  // (1, 2) - (3, 4)
    println!(a.to_string().len());  // 6
}
```

## Debug

`{:?}` shows the contents of a value. For the structs and enums that you define, write `#[derive(Debug)]`. `{:#?}` shows each field in its own line.

```rust
#[derive(Debug, Eq)]
struct Point { x: i32, y: i32 }
fn main() {
    let points = [Point { x: 1, y: 2 }, Point { x: 3, y: 4 }];
    println!("{:?}", points);  // [Point { x: 1, y: 2 }, Point { x: 3, y: 4 }]
    println!("{:?}", Some("a"));  // Some("a")
    assert_eq!(points[0], points[1]);
}
```

`assert_eq!` uses it to show the values, and `unwrap()` of `Result` uses it to show the error.

```text
panicked at 'assertion `left == right` failed
  left: Point { x: 1, y: 2 }
 right: Point { x: 3, y: 4 }', main.ad:7:5
```

A type that implements only `Display` is shown in the same way as `{}`. To choose what to show, such as to hide a password, implement [`std::fmt::Debug`](../std/fmt.html#formatter) yourself.

## Drop

`drop` is called automatically when a value is [dropped](ownership.md#dropping-values), which is when it is not used anymore.

```rust
struct Timer { name: string }
impl Drop for Timer {
    fn drop(&mut self) { println!("stop {self.name}"); }
}
fn main() {
    let timer = Timer { name: "first" };
    println!("start {timer.name}");
}
```

```text
start first
stop first
```

`Drop` can be implemented for structs, and for enums whose values have fields. A type that implements `Copy` cannot implement `Drop`, because the same value would be dropped more than once. Implement it for a generic type with all type arguments, as in `impl<T> Drop for Stack<T>`.

## Send

Implemented by the types whose values can be used by several threads at the same time. Only the values of these types can be used by the [closures on other threads](closure.md#closures-on-other-threads).

You do not need to implement it, because it is determined by the types that a type contains.

| Type                                                 | `Send`                                           |
| :--------------------------------------------------- | :----------------------------------------------- |
| Numbers, `bool`, `char`, `string`, `()`              | Yes                                              |
| Structs, enums, tuples, `Vec<T>`, `Box<T>` and so on | If all of the types that they contain are `Send` |
| `fn()`                                               | No                                               |
| `fn() + Send`                                        | Yes                                              |
| `dyn Shape`                                          | No                                               |
| `dyn Shape + Send`                                   | Yes                                              |
| Classes of .NET libraries                            | Only the ones that are known to be safe          |

The .NET classes that are `Send` are `Regex`, `HttpClient`, `Uri`, `Version`, exceptions and so on, and the ones in `System::Threading`, `System::Collections::Concurrent` and `System::Collections::Immutable`. Create the other ones in the closure that uses them.

```rust
use std::thread;
use System::Text::StringBuilder;

fn main() {
    let shared = StringBuilder();
    thread::spawn(|| { shared.Append("a"); });  // compile error

    let handle = thread::spawn(|| {
        let text = StringBuilder();
        text.Append("a");
        text.ToString()
    });
    println!(handle.join().unwrap());  // a
}
```

If your struct contains a value that is not `Send`, but only one thread uses it at a time, you can implement `Send` for it.

```rust
use std::thread;
use System::Text::StringBuilder;

struct Log { text: StringBuilder }
// Only the thread started in `main` uses it
impl Send for Log {}

fn main() {
    let log = Log { text: StringBuilder() };
    thread::spawn(|| { log.text.Append("a"); }).join().unwrap();
}
```

`Send` cannot be implemented for a type that contains a reference, or a closure or a `dyn` value without `+ Send`, because the value that they refer to may no longer exist when the other thread uses it.

> The compiler cannot check whether such an `impl` is correct. If several threads use the value at the same time, the result is not predictable. Implement it only when there is no other way.

For generic functions and structs, write `T: Send` to pass a value of the type `T` to another thread.

## Operators

If you implement the traits in `std::ops`, you can calculate with operators such as `+` and `-`.

```rust
use std::ops::{Add, Neg};

#[derive(Copy)]
struct Point { x: i32, y: i32 }
impl Add for Point {
    fn add(self, other: Point) -> Point {
        Point { x: self.x + other.x, y: self.y + other.y }
    }
}
impl Neg for Point {
    fn neg(self) -> Point { Point { x: -self.x, y: -self.y } }
}
fn main() {
    let a = Point { x: 1, y: 2 };
    let mut b = a + Point { x: 10, y: 20 };
    println!("{}, {}", b.x, b.y);  // 11, 22
    b += -a;
    println!("{}, {}", b.x, b.y);  // 10, 20
    b - a;  // compile error
}
```

| Trait                | Function                              | Operators              |
| :------------------- | :------------------------------------ | :--------------------- |
| `Add<Rhs = Self>`    | `fn add(self, other: Rhs) -> Self`    | `a + b`, `a += b`      |
| `Sub<Rhs = Self>`    | `fn sub(self, other: Rhs) -> Self`    | `a - b`, `a -= b`      |
| `Mul<Rhs = Self>`    | `fn mul(self, other: Rhs) -> Self`    | `a * b`, `a *= b`      |
| `Div<Rhs = Self>`    | `fn div(self, other: Rhs) -> Self`    | `a / b`, `a /= b`      |
| `Rem<Rhs = Self>`    | `fn rem(self, other: Rhs) -> Self`    | `a % b`, `a %= b`      |
| `Neg`                | `fn neg(self) -> Self`                | `-a`                   |
| `BitAnd<Rhs = Self>` | `fn bitand(self, other: Rhs) -> Self` | `a & b`, `a &= b`      |
| `BitOr<Rhs = Self>`  | `fn bitor(self, other: Rhs) -> Self`  | `a \| b`, `a \|= b`    |
| `BitXor<Rhs = Self>` | `fn bitxor(self, other: Rhs) -> Self` | `a ^ b`, `a ^= b`      |
| `Shl<Rhs = i32>`     | `fn shl(self, other: Rhs) -> Self`    | `a << b`, `a <<= b`    |
| `Shr<Rhs = i32>`     | `fn shr(self, other: Rhs) -> Self`    | `a >> b`, `a >>= b`    |
| `Not`                | `fn not(self) -> Self`                | `!a`                   |

For a struct with one field, such as `struct Meters(f64);`, some of them can be derived with `#[derive(Add, Sub)]`. See [Structs with one field](struct.md#structs-with-one-field).

`a += b` calculates the same as `a = a + b`. There is no trait that corresponds to `AddAssign` of Rust.

If the type implements `Drop`, or contains such a type, `a` must be a variable or its field. The value cannot be moved out of a reference or a `Vec`, not even for the calculation.

### Calculating with different types

To calculate with a value of a different type, write the type of the right operand as the type argument, such as `Mul<f64>`. If you omit it, the right operand has the same type as the left one, or is an `i32` for `Shl` and `Shr`. One type can implement the same operator for several types.

```rust
use std::ops::{Add, Mul};

#[derive(Copy)]
struct Vector { x: f64, y: f64 }
impl Add for Vector {
    fn add(self, other: Vector) -> Vector { Vector { x: self.x + other.x, y: self.y + other.y } }
}
impl Mul<f64> for Vector {
    fn mul(self, scale: f64) -> Vector { Vector { x: self.x * scale, y: self.y * scale } }
}
fn main() {
    let v = Vector { x: 1.0, y: 2.0 };
    let mut moved = v + v * 0.5;
    println!("{}, {}", moved.x, moved.y);  // 1.5, 3
    moved *= 2.0;
    println!("{}, {}", moved.x, moved.y);  // 3, 6
    v * v;  // compile error
    2.0 * v;  // compile error
}
```

The result always has the same type as the left operand. This means that `2.0 * v` cannot be used, and that bounds such as `T: Mul<f64>` do not need the type of the result. If the result has another type, such as the number of days between two dates, use a normal method.

The operators of numbers, `!` of `bool`, `+` of `string`, and `&`, `|` and `^` of .NET enums cannot be changed.

### Moving the values

Calculating with an operator [moves](ownership.md) the values. To use the same value many times, implement `Copy` like `Point` above, or copy it with `clone()`.

```rust
use std::ops::Add;

#[derive(Clone)]
struct Log { lines: Vec<string> }
impl Add for Log {
    fn add(mut self, other: Log) -> Log {
        for line in other.lines {
            self.lines.push(line);
        }
        self
    }
}
fn main() {
    let mut a = Log { lines: Vec::new() };
    a.lines.push("start");
    let b = a.clone() + a.clone();
    println!(b.lines.len());  // 2
    let c = a + b;
    println!(c.lines.len());  // 3
    println!(b.lines.len());  // compile error
}
```

## Indexing

If you implement `Index`, you can write `x[i]` for the type that you define. The type argument is the type of the index, and `Output` is the type of the element. If you write several indexes, as in `grid[x, y]`, they are passed as a tuple.

To allow the elements to be changed, also implement `IndexMut`. It is used when you write `grid[x, y] = 1`, `grid[x, y] += 1`, `&mut grid[x, y]` and so on.

```rust
use std::ops::{Index, IndexMut};

struct Grid { width: i32, cells: Vec<i32> }
impl Index<(i32, i32)> for Grid {
    type Output = i32;
    fn index(&self, (x, y): (i32, i32)) -> &i32 { &self.cells[y * self.width + x] }
}
impl IndexMut<(i32, i32)> for Grid {
    // The type of the result can also be written as `&mut i32`
    fn index_mut(&mut self, (x, y): (i32, i32)) -> &mut Self::Output {
        &mut self.cells[y * self.width + x]
    }
}
fn main() {
    let mut grid = Grid { width: 2, cells: Vec::from([1, 2, 3, 4]) };
    println!(grid[1, 0]);  // 2
    grid[1, 0] = 10;
    grid[1, 0] += 5;
    println!("{:?}", grid.cells);  // [1, 15, 3, 4]
    grid[0];  // compile error
}
```

The functions return a reference to the element. If there is no such element, `panic!`, or provide another method that returns an `Option`. One type can implement `Index` for several types of indexes, such as `Index<i32>` and `Index<string>`.

`Vec`, arrays, [slices](data-types.md#slices) and the [other collections](data-types.md#other-collections) also implement `Index`, so you can write functions that receive any of them.

```rust
use std::ops::Index;

fn first<L: Index<i32>>(list: &L) -> &L::Output { &list[0] }
fn main() {
    println!(first(&Vec::from([1, 2])));  // 1
    println!(first(&["a", "b"]));  // a
}
```

Ranges such as `x[1..<3]` cannot be used for the types that you define.

## Using them as bounds

If you write a standard trait as a [bound](trait.md#trait-bounds), you can use operators, `println!` and so on with values of type `T`.

```rust
fn largest<T: Ord + Copy>(items: &[T]) -> T {
    let mut result = items[0];
    for item in items {
        if *item > result { result = *item; }
    }
    result
}
fn show<T: Display>(value: T) { println!("[{}]", value); }

fn main() {
    let mut numbers = Vec::new();
    numbers.push(3);
    numbers.push(8);
    numbers.push(5);
    println!(largest(&numbers));  // 8
    show("a");
}
```

```text
8
[a]
```

With the operator traits, you can write functions that calculate both with numbers and with the types that you define.

```rust
use std::ops::Add;

#[derive(Copy, Default)]
struct Money { yen: i32 }
impl Add for Money {
    fn add(self, other: Money) -> Money { Money { yen: self.yen + other.yen } }
}
fn sum<T: Add + Default + Copy>(items: &[T]) -> T {
    let mut total = T::default();
    for item in items {
        total += *item;
    }
    total
}
fn main() {
    let mut numbers = Vec::new();
    numbers.push(1.5);
    numbers.push(2.0);
    println!(sum(&numbers));  // 3.5
    let mut prices = Vec::new();
    prices.push(Money { yen: 100 });
    prices.push(Money { yen: 250 });
    println!(sum(&prices).yen);  // 350
}
```

## Types that already implement them

| Type                              | `Copy` | `Clone` | `Default` | `Eq`       | `Ord` | `Display` | `Debug` |
| :-------------------------------- | :----: | :-----: | :-------: | :--------: | :---: | :-------: | :-----: |
| Numbers, `bool`, `char`, `string` | Yes    | Yes     | Yes       | Yes        | Yes   | Yes       | Yes     |
| `()`                              | Yes    | Yes     | Yes       | Yes        | Yes   | Yes       | Yes     |
| `(T, U)`                          | Yes    | Yes     | Yes       | Yes        | Yes   | No        | Yes     |
| `[T; N]`                          | No     | Yes     | No        | Yes        | Yes   | No        | Yes     |
| `Vec<T>`                          | No     | Yes     | Yes       | Yes        | Yes   | No        | Yes     |
| `Box<T>`                          | No     | Yes     | Yes       | Yes        | Yes   | Yes       | Yes     |
| Function types                    | Yes    | Yes     | No        | No         | No    | No        | No      |
| Types of .NET libraries           | Yes    | Yes     | No        | Only enums | No    | No        | No      |

For tuples, `[T; N]`, `Vec<T>` and `Box<T>`, the types that they contain must implement the same trait. However, `Default` of `Vec<T>` can be used with any `T`.

Integers implement the operator traits, but unsigned integers do not implement `Neg`. Floating-point numbers implement `Add`, `Sub`, `Mul`, `Div`, `Rem` and `Neg`, `string` implements only `Add`, and `bool` implements only `Not`. To combine `bool` values, use `&&`, `||` and `!=` instead of `&`, `|` and `^`.

A copy of the value of a .NET class refers to the same object as the original.

To compare .NET types with `==`, implement `Eq` yourself, or use the `Equals` method.

```rust
use System::DateTime;

impl Eq for DateTime {
    fn eq(&self, other: &Self) -> bool { self.Equals(*other) }
}
fn main() {
    let date = DateTime(2020, 1, 1);
    println!(date == date.AddDays(0.0));  // True
}
```

### Comparisons inside .NET libraries

.NET libraries also use `Eq` and [`Hash`](../std/hash.html) of your types, such as when a `Dictionary` looks for a key. If the type does not implement `Hash`, it takes longer to find a key.

The following are different from `==` of Adelie. [`HashMap`](data-types.md#other-collections) does not have these differences.

- `Ord` is not used. To sort values, use `sort` of `Vec`
- If you implement `Eq` yourself for a type with type parameters, such as `impl<T: Eq> Eq for Pair<T>`, a .NET exception is thrown when .NET compares the values. `#[derive(Eq)]` works
- If you implement `Eq` yourself for an `enum` without values, .NET does not use it
- `Vec` and arrays are equal only if they are the same object
