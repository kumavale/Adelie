# Data types

All primitive types of Adelie correspond to .NET types.

## Value types

### Integer types

| Adelie | Range                                                   | Size                    | .NET type     |
| :----- | :------------------------------------------------------ | :---------------------- | :------------ |
| i8     | -128 to 127                                             | Signed 8-bit integer    | System.SByte  |
| i16    | -32,768 to 32,767                                       | Signed 16-bit integer   | System.Int16  |
| i32    | -2,147,483,648 to 2,147,483,647                         | Signed 32-bit integer   | System.Int32  |
| i64    | -9,223,372,036,854,775,808 to 9,223,372,036,854,775,807 | Signed 64-bit integer   | System.Int64  |
| u8     | 0 to 255                                                | Unsigned 8-bit integer  | System.Byte   |
| u16    | 0 to 65,535                                             | Unsigned 16-bit integer | System.UInt16 |
| u32    | 0 to 4,294,967,295                                      | Unsigned 32-bit integer | System.UInt32 |
| u64    | 0 to 18,446,744,073,709,551,615                         | Unsigned 64-bit integer | System.UInt64 |

Integers are written in decimal, in hexadecimal with `0x`, in octal with `0o`, or in binary with `0b`. You can separate the digits with `_`.

```rust
println!("{} {} {}", 0xff, 0b1010, 1_000_000); // 255 10 1000000
```

You can add the name of a type, such as `i64` or `u8`, to specify it.  
If the type is not specified, it is [inferred](type-inference.md) from how the value is used. If that does not determine it, it is `i32`.

```rust
let a: i32 = 42;
let b = 3000000000i64;
let c = 42; // i32
let d: u8 = 200;
println!("{a} {b} {c} {d}"); // 42 3000000000 42 200
```

The smallest and the largest values of each type are `MIN` and `MAX`, such as `i32::MAX`. A literal that is out of range is a compile error.

```rust
let a: u8 = 256; // compile error
let b = -1 as u32; // compile error
```

`b'a'` is the `u8` value of an ASCII character. It is useful for processing bytes.

```rust
fn is_digit(byte: u8) -> bool {
    matches!(byte, b'0'..<=b'9')
}
fn main() {
    println!("{} {}", b'a', is_digit(b'5')); // 97 True
}
```

If the result of a calculation is out of range, it does not `panic!`, and the overflowing part is discarded.

```rust
println!(i32::MAX + 1); // -2147483648
println!(u8::MAX + 1); // 0
println!(i32::MIN / -1); // -2147483648
```

To handle that case, use the [methods](../std/primitive/i32.html) such as `checked_add`, which returns `None`, and `saturating_add`, which returns the smallest or the largest value.

```rust
fn total(price: i32, count: i32) -> Option<i32> {
    price.checked_mul(count)?.checked_add(500)
}
fn main() {
    println!(total(1200, 3)); // Some(4100)
    println!(total(1200, 3000000)); // None
}
```

`<<` and `>>` shift by the remainder of the right side divided by the number of bits, so `1 << 33` is the same as `1 << 1`.

Dividing an integer by `0` is a compile error if the `0` is written as a literal. Otherwise, it throws an [exception](dotnet-library.md#exceptions). If the divisor may be `0`, use `checked_div()` or `checked_rem()`, which return `None`.

### Floating-point types

| Adelie | Approximate range                                   | Precision     | Size    | .NET type     |
| :----- | :-------------------------------------------------- | :------------ | :------ | :------------ |
| f32    | ±1.5 x 10<sup>−45</sup> to ±3.4 x 10<sup>38</sup>   | ~6-9 digits   | 4 bytes | System.Single |
| f64    | ±5.0 x 10<sup>−324</sup> to ±1.7 x 10<sup>308</sup> | ~15-17 digits | 8 bytes | System.Double |

They are written with `.` or an exponent, such as `1.5` and `1e-3`. You can add `f32` or `f64` to specify the type.  
If the type is not specified, it is inferred from how the value is used. If that does not determine it, it is `f64`.

```rust
let a: f32 = 3.14f32;
let b = 1.5e3; // f64
println!("{a} {b}"); // 3.14 1500
```

There are constants such as `f64::PI`, `f64::INFINITY` and `f64::NAN`. See [f64](../std/primitive/f64.html).

### Boolean type

| Adelie | .NET type      |
| :----- | :------------- |
| bool   | System.Boolean |

The value is `true` or `false`.

```rust
let a: bool = true;
let b: bool = false;
println!("{a} {b}"); // True False
```

### Character type

| Adelie | Range            | Size    | .NET type   |
| :----- | :--------------- | :------ | :---------- |
| char   | U+0000 to U+FFFF | 16 bits | System.Char |

The `char` type represents a Unicode UTF-16 character.

Write a single character enclosed in `'` (single quotes).

```rust
let a: char = 'a';
let b: char = '☺';
let c: char = '\n';
println!(a < b && c < a); // True
```

You can use the following escape sequences. They are the same in strings.

| Notation   | Character                                                           |
| :--------- | :------------------------------------------------------------------ |
| `\n`       | Line feed                                                           |
| `\r`       | Carriage return                                                     |
| `\t`       | Tab                                                                 |
| `\0`       | Null character                                                      |
| `\\`       | `\`                                                                 |
| `\'`, `\"` | `'`, `"`                                                            |
| `\x1b`     | The ASCII character with the hexadecimal code, up to `\x7f`         |
| `\u{3042}` | The character with the hexadecimal code point. This example is `あ` |

The characters that change the direction of the text (U+202A to U+202E and U+2066 to U+2069) cannot be written directly in the source, because they can make the source look different from what it really is. If you need them, write them as in `\u{202e}`.

### Unit type

| Adelie | .NET type                                    |
| :----- | :------------------------------------------- |
| `()`   | System.ValueTuple (`void` as a return value) |

This type has only one value, which is also written as `()`.

It is the type of expressions that do not return a value, such as [functions without a return type](function.md#return-values), `if` without `else`, and `while`.

```rust
fn hello() { println!("hello"); }
fn main() {
    let a: () = ();
    let b = hello();
    assert_eq!(a, b);
    println!(b); // ()
}
```

It is mainly used as a type argument that shows that there is no value to return, as in [`Result<(), E>`](option-result.md#result).

```rust
fn main() {
    // The result of a closure that returns no value is `()`, so this is a value of type `Option<()>`
    let result = Some(1).map(|n| println!(n)); // 1
    println!(result); // Some(())
}
```

To put several values together, use a [tuple](#tuple-types).

### Tuple types

| Adelie           | .NET type                         |
| :--------------- | :-------------------------------- |
| `(i32, string)`  | System.ValueTuple\<int, string\> |

A tuple puts several values together without naming them. The types of the values can be different.

The values are named `0`, `1` and so on, in the order in which they are written.

```rust
fn main() {
    let mut user = (1, "Taro");
    println!("{} {}", user.0, user.1); // 1 Taro
    user.0 = 5;
    println!(user.0); // 5

    // Store each value in a variable
    let (id, name) = user;
    println!("{id} {name}"); // 5 Taro
}
```

It is useful for functions that return more than one value. The part of `let` such as `(id, name)` is a [pattern](pattern.md).

```rust
fn divide(a: i32, b: i32) -> (i32, i32) { (a / b, a % b) }

fn main() {
    let (quotient, remainder) = divide(7, 2);
    println!("{quotient} {remainder}"); // 3 1
}
```

You can also assign the values to variables that are already declared. The right side is calculated first, so this can swap values without another variable. Write `_` for the values that you do not need, or `..` for the rest of them.

```rust
fn main() {
    let (mut a, mut b) = (0, 1);
    for _ in 0..<10 {
        (a, b) = (b, a + b);
    }
    println!(a); // 55

    let mut v = Vec::from([1, 2, 3]);
    (v[0], v[2]) = (v[2], v[0]);
    println!(v.join(", ")); // 3, 2, 1
}
```

- Tuples can be compared with `==` and `<`, if all of their values can. The order is determined by the first values that are different, so `(1, 9) < (2, 0)` is `true`.
- A tuple is copied if all of its values are [`Copy`](standard-trait.md#copy). Otherwise, it is [moved](ownership.md).
- A tuple with one value needs `,`, as in `(5,)`. `(5)` is the same as `5`.
- A tuple can have up to 7 values. If you need more, or if it is hard to tell what each value means, define a [struct](struct.md).

### Struct types

| Adelie | .NET type        |
| :----- | :--------------- |
| struct | System.ValueType |

```rust
// Definition of a struct
struct Rectangle {
    width: i32,
    height: i32,
}
// Definition of a method
impl Rectangle {
    fn new(w: i32, h: i32) -> Rectangle {
        Rectangle {
            width: w,
            height: h,
        }
    }
    fn area(&self) -> i32 {
        self.width * self.height
    }
}
fn main() {
    // Create an instance
    let rect1: Rectangle = Rectangle::new(30, 50);
    assert_eq!(rect1.area(), 1500);
}
```

See [Structs and methods](struct.md) for the details.

### Enum types

| Adelie                | .NET type        |
| :-------------------- | :--------------- |
| enum (without fields) | System.Enum      |
| enum (with fields)    | System.ValueType |

The value of an enum is one of several variants.

Internally, the variants are named constants numbered from 0. You can also specify the numbers with `=`. Each variant needs a different number.

```rust
enum Color {
    Red,
    Green,
    Blue,
}
fn main() {
    let blue: Color = Color::Blue;
    assert_eq!(blue as i32, 2);
}
```

```rust
enum Status {
    Ok = 200,
    Created,
    NotFound = 404,
}
fn main() {
    assert_eq!(Status::Created as i32, 201);
    assert_eq!(Status::NotFound as i32, 404);
}
```

You can define methods with `impl`, in the same way as for [structs](struct.md#methods).

```rust
enum Color { Red, Green, Blue }
impl Color {
    fn first() -> Self { Color::Red }
    fn is_red(&self) -> bool {
        match self { Color::Red => true, _ => false }
    }
}
fn main() {
    println!(Color::first().is_red()); // True
    println!(Color::Blue.is_red()); // False
}
```

If you write `#[derive(Copy, Eq)]` before the declaration, the values can be compared with `==`, and are no longer moved when they are assigned to another variable. See [Standard traits](standard-trait.md) for the details.

```rust
#[derive(Copy, Eq)]
enum Color { Red, Green, Blue }
fn main() {
    let color = Color::Green;
    println!(color == Color::Green); // True
    println!(color != Color::Red); // True
}
```

#### Variants with fields

The variants of an enum can have fields. Declare them by writing only the types in `( )`, or the names and the types in `{ }`.

```rust
enum Message {
    Quit,
    Write(string),
    Move { x: i32, y: i32 },
}
impl Message {
    fn run(&self) {
        match self {
            Message::Quit => println!("bye"),
            Message::Write(text) => println!(text),
            Message::Move { x, y } => println!("{}, {}", x, y),
        }
    }
}
fn main() {
    Message::Write("hello").run(); // hello
    // Write the names and the values of the fields, like a struct
    Message::Move { x: 1, y: 2 }.run(); // 1, 2
    Message::Quit.run(); // bye
}
```

To use the values of the fields, find out which variant it is with [`match`](pattern.md#enums).

An enum can contain itself, and so can a struct, as in `struct Node { value: i32, next: Option<Node> }`.

```rust
enum Expr {
    Number(f64),
    Add(Expr, Expr),
    Negate(Expr),
}
impl Expr {
    fn eval(&self) -> f64 {
        match self {
            Expr::Number(x) => *x,
            Expr::Add(left, right) => left.eval() + right.eval(),
            Expr::Negate(value) => -value.eval(),
        }
    }
}
fn main() {
    let expr = Expr::Add(Expr::Number(1.5), Expr::Negate(Expr::Number(2.0)));
    println!(expr.eval()); // -0.5
}
```

The fields that can contain a value of the same type are automatically stored in another place on the heap, so each of them takes a little time and memory, like a [`Box`](#box-type). The [ownership](ownership.md) of the values is the same as that of the other fields, but these types cannot implement [`Copy`](standard-trait.md#copy).

It is a compile error if a value always needs another value of the same type, as in `struct Node { next: Node }`, because it can never be created.

An enum that has a variant with fields cannot be converted to an integer with `as`, and the numbers cannot be specified with `=`.

You can also define [generic](generics.md#enums) enums.

## Reference types

### Strings

| Adelie | .NET type     |
| :----- | :------------ |
| string | System.String |

In Adelie, the `string` type represents a sequence of UTF-16.

```rust
let a: string = "foo";
println!(a); // foo
```

A string can contain line breaks. If you add `r` before a string, `\` in it is not an escape, but a normal character. If it also contains `"`, enclose it in `r#"` and `"#`. The number of `#` can be increased if the string contains `"#`.

```rust
println!(r"C:\new\text.txt"); // C:\new\text.txt
println!(r#"{"name": "Taro"}"#.len()); // 16
```

Strings can be concatenated with `+`, and compared with `==`, `<` and so on. The order is determined by the UTF-16 values of the characters, so `"Z" < "a"` is `true` on every computer.

```rust
let a: string = "foo" + "bar";
assert_eq!(a.len(), 6);
assert!(a == "foobar");
```

The positions in a string are counted in UTF-16 characters. The methods that may not find anything return an [`Option`](option-result.md).

```rust
let line = "name = Taro ";
let (key, value) = line.split_once("=").unwrap();
assert_eq!(key.trim(), "name");
assert_eq!(value.trim(), "Taro");
assert_eq!(line.find("="), Some(5));
assert_eq!(line.replace("Taro", "Hanako").trim(), "name = Hanako");
```

A part of a string can be taken out with a range of positions. The result is a new string. If the range is out of range, an [exception](dotnet-library.md#exceptions) is thrown.

```rust
let date = "2026-12-29";
assert_eq!(date[..<4], "2026");
assert_eq!(date[5..<=6], "12");
assert_eq!(date[8..], "29");
```

See [`string`](../std/primitive/string.html) for the methods you can use.

### Box type

Puts a value on the heap. Use `*` to get the value inside. The methods and fields of the value inside can be used without `*`.

| Adelie | .NET type                                      |
| :----- | :--------------------------------------------- |
| Box    | A class that inherits from `System.Object`     |

```rust
let a: Box<i32> = Box::new(42);
assert_eq!(*a, 42);
assert_eq!(a.pow(2), 1764);

let mut name = Box::new("a");
*name = "b";
assert_eq!(*name, "b");
```

[Structs and enums that contain themselves](#enum-types) do not need `Box`. Use it to avoid copying a large value when it is moved, for example.

An item of an array, a `Vec` and so on can be up to 64 KB, because .NET cannot create an array of larger values. To store larger structs, put each of them in a `Box`, as in `Vec<Box<T>>`.

### Array type

A sequence of values of the same type. The length is part of the type, and cannot be changed.

| Adelie   | .NET type |
| :------- | :-------- |
| `[T; N]` | `T[]`     |

Write the elements in `[ ]`. `[x; N]` creates an array that repeats `x` `N` times. `x` is calculated only once, and its type must be [`Copy`](standard-trait.md#copy).

```rust
let a: [i32; 3] = [1, 2, 3];
let mut b = [0; 5];
b[1] = a[2];
assert_eq!(b, [0, 3, 0, 0, 0]);
assert_eq!(b.len(), 5);
```

The length must be an `i32` value that is decided when the program is compiled: a literal, a [constant](variable.md#constants), or a calculation with them. If it is decided when the program runs, use [`Vec`](#vec-type).

```rust
const WIDTH: i32 = 3;
const HEIGHT: i32 = 2;
let cells: [i32; WIDTH * HEIGHT] = [0; WIDTH * HEIGHT];
assert_eq!(cells.len(), 6);
```

An element can also be an array.

```rust
let mut table = [[0; 3], [1, 2, 3]];
table[0][1] = table[1][2];
assert_eq!(table[0], [0, 3, 0]);
```

To store the elements in variables, write a [pattern](pattern.md#arrays-and-vec). The same applies to `Vec`.

```rust
let [x, y, z] = [1, 2, 3];
assert_eq!(x + y + z, 6);
```

Unlike Rust, arrays are [moved](ownership.md) even if their elements are `Copy`. Use `clone()` to copy an array.

If the index is a literal, using an element that is out of range is a compile error. Otherwise, it throws an [exception](dotnet-library.md#exceptions) that contains the position in the source. If the index may be out of range, use [`get()`](#vec-type).

See [arrays](../std/primitive/array.html) for the methods you can use, such as `sort()` and `contains()`.

### Vec type

An array whose length can be changed.

| Adelie | .NET type                       |
| :----- | :------------------------------ |
| Vec    | System.Collections.Generic.List |

```rust
let mut a: Vec<i32> = Vec::new();
a.push(42);
assert_eq!(a[0], 42);
assert_eq!(a.len(), 1);
assert_eq!(a.pop(), Some(42));
assert_eq!(a.len(), 0);

let mut b = Vec::from([3, 1, 2]);
b.sort();
assert_eq!(b.join(", "), "1, 2, 3");
assert!(b.contains(&2));
```

`pop()` removes the last element, and returns it as an [`Option`](option-result.md). `Vec::from([..])` creates a `Vec` that contains the elements of an array. See [`Vec`](../std/vec.html) for the other methods.

Using an element that is out of range, such as `a[5]`, throws an [exception](dotnet-library.md#exceptions). If the index may be out of range, use `get()`, which returns an `Option`. Arrays also have `get()`.

```rust
let ports = [80, 443];
assert_eq!(ports.get(1), Some(443));
assert_eq!(ports.get(2), None);
println!(ports.get(5).unwrap_or(8080)); // 8080
```

`get()` copies the element if its type is [`Copy`](standard-trait.md#copy). For the other types, it returns a [reference](ownership.md#references) to the element, so the element is not moved.

```rust
let rows = Vec::from([Vec::from([1, 2]), Vec::from([3])]);
if let Some(row) = rows.get(0) { println!(row.len()); } // 2
```

### Slices

`&[T]` refers to the elements of an array or a `Vec`, or to some of them. It can be used in the same way for both.

```rust
fn sum(numbers: &[i32]) -> i32 {
    let mut total = 0;
    for n in numbers { total += *n; }
    total
}
fn main() {
    let v = Vec::from([1, 2, 3, 4]);
    println!(sum(&v)); // 10
    println!(sum(&[5, 6])); // 11
    println!(sum(&v[1..<3])); // 5
}
```

If a function only reads the elements, use `&[T]` for its parameter instead of `&Vec<T>`.

To refer to some of the elements, write a range in `[ ]`. The elements are not copied, and the indexes of the slice start at 0.

| Notation                  | Elements                                           |
| :------------------------ | :------------------------------------------------- |
| `&v[a..<b]`               | From `v[a]` to the element before `v[b]`           |
| `&v[a..<=b]`              | From `v[a]` to `v[b]`                              |
| `&v[a..]`                 | From `v[a]` to the last one                        |
| `&v[..<b]`, `&v[..<=b]`   | From the first one to the end of the range         |
| `&v[..]`                  | All elements                                       |

`&` can be omitted when you call a method, as in `v[1..].len()`. If the range is out of range, an exception is thrown. If it may be out of range, use `get_range()`, which returns an `Option`.

```rust
let v = Vec::from([1, 2, 3, 4, 5]);
let middle = &v[1..<4];
assert_eq!(middle, &[2, 3, 4]);
assert_eq!(middle[0], 2);
assert_eq!(v.get_range(3..<=5), None);
for pair in v.chunks(2) { println!("{pair:?}"); }
// [1, 2]
// [3, 4]
// [5]
```

A slice is a [reference](ownership.md#references), so you cannot change `v` while it is in use. You cannot change the elements through a slice either, and there is no `&mut [T]`. Use `&mut Vec<T>` instead.

`&v` is converted to a slice when it is passed to a function, returned and so on, but not when it is in another value: `Some(&v)` is of type `Option<&Vec<T>>`. Write `Some(&v[..])` instead.

See [`Slice`](../std/slice.html#slice) for the methods you can use. To take out the elements one by one, write a [pattern](pattern.md#arrays-and-vec) such as `[first, rest @ ..]`.

### Other collections

[`std::collections`](../std/collections.html) has the following types.

- `HashMap` finds a value from a key
- `HashSet` finds out whether a value is included
- `VecDeque` adds and removes values at both ends
- `BinaryHeap` takes out the largest value first

```rust
use std::collections::HashMap;

struct User { age: i32, tags: Vec<string> }

fn main() {
    let mut users = HashMap::new();
    users.insert("Taro", User { age: 20, tags: Vec::new() });
    users.modify(&"Taro", |user| user.tags.push("admin"));
    println!(users[&"Taro"].tags[0]); // admin
    if let Some(user) = users.get(&"Taro") {
        println!(user.tags.len()); // 1
    }
    for (name, user) in &users {
        println!("{name}: {user.age}"); // Taro: 20
    }
}
```

`map[&key]` refers to a value. If the map does not have the key, an exception is thrown. `get()` returns an [`Option`](option-result.md) of the value or a reference to it, as in `Vec`.

The keys are numbers, strings, and the types that implement `Eq` and [`Hash`](../std/hash.html). Write `#[derive(Eq, Hash)]` to use the types that you define.

### Classes

| Adelie | .NET type     |
| :----- | :------------ |
| class  | System.Object |

These are the classes of the [.NET libraries](dotnet-library.md). You cannot define new classes in Adelie.

```rust
use System::Text::StringBuilder;

fn main() {
    let text: StringBuilder = StringBuilder();
    text.Append("foo").Append(42);
    println!(text.ToString()); // foo42
}
```

### Function types

| Adelie              | .NET type                      |
| :------------------ | :----------------------------- |
| `fn(i32)`           | `System.Func<int, ValueTuple>` |
| `fn(i32) -> string` | `System.Func<int, string>`     |

These are the types of functions and [closures](closure.md). `fn(i32)` is the same type as `fn(i32) -> ()`. When they are passed to a .NET method, they are [converted to `System.Action<int>`](dotnet-library.md#corresponding-types).

```rust
let double: fn(i32) -> i32 = |x| x * 2;
assert_eq!(double(21), 42);
```

### `dyn` types

A value of the type `dyn Shape` can be a value of any type that implements the trait `Shape`. See [Traits](trait.md#dyn-types) for the details.

## References

`&T` is the type that represents the place of a value of type `T`. To change the value, use `&mut T`. See [Ownership and references](ownership.md#references) for the details.

```rust
let a: i32 = 42;
let r: &i32 = &a;
assert_eq!(*r, 42);

let mut b: i32 = 1;
let r: &mut i32 = &mut b;
*r += 1;
assert_eq!(b, 2);
```

## Type conversion

You cannot calculate with two different numeric types. Convert them with `as`.

```rust
let a: i32 = 42;
let b: i64 = 3000000000;
println!(a as i64 + b); // 3000000042
println!(3.9 as i32);   // 3
println!('a' as i32);   // 97
println!(97 as char);   // a
println!(true as i32);  // 1
```

If an integer does not fit into the type after the conversion, only the lower digits in binary remain.

```rust
let a = 300;
println!(a as u8); // 44
let b = -1;
println!(b as u32); // 4294967295
```

If a floating-point number does not fit into an integer type, it becomes the minimum or the maximum value of the type. `NaN` becomes `0`.

```rust
println!(300.5 as u8); // 255
println!(-1.5 as u8);  // 0
```

| Type after the conversion | Types that can be converted                                                             |
| :------------------------ | :-------------------------------------------------------------------------------------- |
| Integer types             | Integer types, floating-point types, boolean type, character type, enums without fields |
| Floating-point types      | Integer types, floating-point types                                                     |
| `char`                    | Integer types                                                                           |

See [.NET libraries](dotnet-library.md#converting-types) for the conversion of .NET classes.

To convert a value to a string, use `to_string()`. To convert a string to a number and so on, use `parse()`, which returns a [`Result`](option-result.md). If the type cannot be inferred, write it as in `parse::<i32>()`.

```rust
let text: string = 42.to_string();
let number: i32 = text.parse().unwrap();
assert_eq!(number, 42);
assert!("4x".parse::<i32>().is_err());
assert_eq!("1.5".parse::<f64>(), Ok(1.5));
```

See [`std::str`](../std/str.html) for the strings that can be converted, and how to convert strings to your own types.

## Type aliases

`type` gives another name to a type. Use it to give a short name to a long type, or to explain what the values are.

```rust
use std::collections::HashMap;

type Scores = HashMap<string, Vec<i32>>;
type Callback = fn(i32) -> bool;
type Pair<T> = (T, T);

fn swap<T>(pair: Pair<T>) -> Pair<T> {
    (pair.1, pair.0)
}

fn count(scores: &Scores, name: string, is_counted: Callback) -> i32 {
    let mut count = 0;
    for score in &scores[&name] {
        if is_counted(*score) {
            count += 1;
        }
    }
    count
}

fn main() {
    let mut scores = Scores::new();
    scores.insert("math", Vec::from([90, 60, 80]));
    println!(count(&scores, "math", |score| score >= 70)); // 2
    let (a, b) = swap((1, 2));
    println!("{a} {b}"); // 2 1
}
```

The alias is the same type as the original one, not a new type. You can assign the values to each other, and use the alias to call the functions and write the variants, as in `Scores::new()`. If you want to distinguish the types, define a [struct](struct.md).

- As with structs, aliases can have type parameters, but not their bounds. Write `pub` to use the alias in other [modules](module.md), and import it with `use`.
- A `&mut T` reference cannot be an alias. Write `&mut` where you use the alias.
- `impl` must be written for the original type.
- An alias cannot refer to itself. To define a type that contains itself, use a struct or an enum.
