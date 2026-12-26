# Data types

All primitive types of Adelie correspond to .NET types.

## Value types

### Integer types

| Adelie | Range                                                   | Size                  | .NET type    |
| :----- | :------------------------------------------------------ | :-------------------- | :----------- |
| i32    | -2,147,483,648 to 2,147,483,647                         | Signed 32-bit integer | System.Int32 |
| i64    | -9,223,372,036,854,775,808 to 9,223,372,036,854,775,807 | Signed 64-bit integer | System.Int64 |

Integers are written in decimal. You can add `i32` or `i64` to specify the type.  
If the type is not specified, it is [inferred](type-inference.md) from how the value is used. If that does not determine it, it is `i32`.

```rust
let a: i32 = 42;
let b = 3000000000i64;
let c = 42;  // i32
```

If the result of a calculation is out of range, it does not `panic!`, and the overflowing part is discarded.

```rust
let max: i32 = 2147483647;
println!(max + 1);  // -2147483648
```

### Floating-point types

| Adelie | Approximate range                                   | Precision     | Size    | .NET type     |
| :----- | :-------------------------------------------------- | :------------ | :------ | :------------ |
| f32    | ±1.5 x 10<sup>−45</sup> to ±3.4 x 10<sup>38</sup>   | ~6-9 digits   | 4 bytes | System.Single |
| f64    | ±5.0 x 10<sup>−324</sup> to ±1.7 x 10<sup>308</sup> | ~15-17 digits | 8 bytes | System.Double |

You can add `f32` or `f64` to specify the type.  
If the type is not specified, it is inferred from how the value is used. If that does not determine it, it is `f64`.

```rust
let a: f32 = 3.14f32;
let b = 1.0;
```

### Boolean type

| Adelie | .NET type      |
| :----- | :------------- |
| bool   | System.Boolean |

The value is `true` or `false`.

```rust
let a: bool = true;
let a: bool = false;
```

### Character type

| Adelie | Range            | Size    | .NET type   |
| :----- | :--------------- | :------ | :---------- |
| char   | U+0000 to U+FFFF | 16 bits | System.Char |

The `char` type represents a Unicode UTF-16 character.

Write a single character enclosed in `'` (single quotes).

```rust
let a: char = 'a';
let a: char = '☺';
let a: char = '\n';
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
    println!(b);  // ()
}
```

It is mainly used as a type argument that shows that there is no value to return, as in [`Result<(), E>`](option-result.md#result).

```rust
fn main() {
    // The result of a closure that returns no value is `()`, so this is a value of type `Option<()>`
    let result = Some(1).map(|n| println!(n));  // 1
    println!(result);  // Some(())
}
```

There are no types that contain several values yet, such as `(i32, string)`.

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

Internally, the variants are named constants numbered from 0. You can also specify the numbers with `=`.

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
    println!(Color::first().is_red());  // True
    println!(Color::Blue.is_red());  // False
}
```

If you write `#[derive(Copy, Eq)]` before the declaration, the values can be compared with `==`, and are no longer moved when they are assigned to another variable. See [Standard traits](standard-trait.md) for the details.

```rust
#[derive(Copy, Eq)]
enum Color { Red, Green, Blue }
fn main() {
    let color = Color::Green;
    println!(color == Color::Green);  // True
    println!(color != Color::Red);  // True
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
    Message::Write("hello").run();  // hello
    // Write the names and the values of the fields, like a struct
    Message::Move { x: 1, y: 2 }.run();  // 1, 2
    Message::Quit.run();  // bye
}
```

To use the values of the fields, find out which variant it is with [`match`](pattern.md#enums).

For an enum that contains itself, use [`Box`](#box-type).

```rust
enum Expr {
    Number(f64),
    Add(Box<Expr>, Box<Expr>),
    Negate(Box<Expr>),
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
    let two = Box::new(Expr::Number(2.0));
    let expr = Expr::Add(Box::new(Expr::Number(1.5)), Box::new(Expr::Negate(two)));
    println!(expr.eval());  // -0.5
}
```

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
```

Strings can be concatenated with `+`, and compared with `==`, `<` and so on.

```rust
let a: string = "foo" + "bar";
assert_eq!(a.len(), 6);
assert!(a == "foobar");
```

See [Methods of primitive types](../standard-library/primitive.md#string) for the methods you can use.

### Box type

Puts a value on the heap. Use `*` to get the value inside. The methods and fields of the value inside can be used without `*`.

| Adelie | .NET type     |
| :----- | :------------ |
| Box    | System.Object |

```rust
let a: Box<i32> = Box::new(42);
assert_eq!(*a, 42);
assert_eq!(a.pow(2), 1764);
```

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
```

`pop()` removes the last element, and returns it as an [`Option`](option-result.md).

Using an element that is out of range throws a .NET exception, and the program exits.

### Classes

| Adelie | .NET type     |
| :----- | :------------ |
| class  | System.Object |

These are the classes of the [.NET libraries](dotnet-library.md). You cannot define new classes in Adelie.

```rust
use System::Text::StringBuilder;

fn main() {
    let text: StringBuilder = StringBuilder::.ctor();
    text.Append("foo").Append(42);
    println!(text.ToString());  // foo42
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

## References

`&T` is the type that represents the place of a value of type `T`. See [Ownership and references](ownership.md) for the details.

```rust
let a: i32 = 42;
let r: &i32 = &a;
assert_eq!(*r, 42);
```

## Type conversion

You cannot calculate with two different numeric types. Convert them with `as`.

```rust
let a: i32 = 42;
let b: i64 = 3000000000;
println!(a as i64 + b);  // 3000000042
println!(3.9 as i32);    // 3
println!('a' as i32);    // 97
println!(97 as char);    // a
println!(true as i32);   // 1
```

| Type after the conversion | Types that can be converted                                                             |
| :------------------------ | :-------------------------------------------------------------------------------------- |
| `i32`, `i64`              | Integer types, floating-point types, boolean type, character type, enums without fields |
| `f32`, `f64`              | Integer types, floating-point types                                                     |
| `char`                    | Integer types                                                                           |

See [.NET libraries](dotnet-library.md#converting-types) for the conversion of .NET classes.

To convert a value to a string, use `to_string()`. To convert a string to a number, use `System::Int32::Parse()` and so on.

```rust
let text: string = 42.to_string();
let number: i32 = System::Int32::Parse(text);
assert_eq!(number, 42);
```

