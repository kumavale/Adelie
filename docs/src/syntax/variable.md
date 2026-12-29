# Variables

## Declaration and assignment

Variables are declared with `let`.  
In most cases, the type can be omitted.

```rust
fn main() {
    let a: i32 = 42;
    let b = 42;
    println!(a + b);  // 84
}
```

See [Type inference](type-inference.md) for how the type is determined if it is omitted.

You do not have to initialize a variable when you declare it, but you cannot use it before it is initialized.

```rust
fn main() {
    let a: i32;
    println!(a);  // compile error
    a = 1;
    println!(a);  // 1
}
```

To store the values of a [tuple](data-types.md#tuple-types) or the fields of a struct in separate variables, write a [pattern](pattern.md#let-parameters-and-for).

```rust
fn main() {
    let (a, b) = (1, 2);
    println!(a + b);  // 3
}
```

## Mutability

Variables are **immutable** by default.

```rust
fn main() {
    let a: i32 = 42;
    a = 57;  // compile error
    println!(a);  // 42
}
```

To change the value, make the variable mutable with the `mut` keyword.

```rust
fn main() {
    let mut a: i32 = 42;
    println!(a);  // 42
    a = 57;  // OK!!
    println!(a);  // 57
}
```

## Shadowing

A variable hides the previous variables with the same name in its scope.  
The types of the variables do not have to be the same.

```rust
fn main() {
    let a: i32 = 1;
    let a: i32 = a + 1;

    {
        let a: i32 = 5;
        assert_eq!(a, 5);
    }

    assert_eq!(a, 2);
}
```

## Constants

A value that never changes, and is decided when the program is compiled, can be named with `const`. Unlike variables, constants can be declared outside of functions, and used before the declaration.

```rust
const WIDTH: i32 = 80;
const HEIGHT: i32 = WIDTH / 4;
const TITLE: string = "Adelie " + "0.1";
const PRIMES: [i32; 4] = [2, 3, 5, 7];

fn main() {
    println!("{TITLE}: {}", WIDTH * HEIGHT);  // Adelie 0.1: 1600
    println!(PRIMES[2]);  // 5
}
```

- The type cannot be omitted.
- The name must be in uppercase, such as `MAX_SIZE`, so that constants can be distinguished from variables in [patterns](pattern.md#constants).
- The value can be made of literals, operators, `as`, other constants, the constants of .NET, and the arrays, tuples, structs and enums that contain them. Functions cannot be called. If the value needs them, write a function that returns the value instead.
- If the calculation overflows or divides a number by zero, it is a compile error.
- As with functions, write `pub` to use the constant in other [modules](module.md), and import it with `use`.

Constants can also be declared in functions, and in the `impl` of a type without type parameters.

```rust
#[derive(Copy)]
struct Point { x: i32, y: i32 }
impl Point {
    pub const ORIGIN: Point = Point { x: 0, y: 0 };
}

fn main() {
    const OFFSET: i32 = 10;
    println!(Point::ORIGIN.x + OFFSET);  // 10
}
```

The value is copied each time you use it, so changing the copy does not change the constant. The constant itself cannot be changed. If you only read the elements, or pass a reference such as `&PRIMES`, the value is not copied.

```rust
const PRIMES: [i32; 4] = [2, 3, 5, 7];
fn main() {
    let mut numbers = PRIMES;
    numbers[0] = 100;
    println!(PRIMES[0]);  // 2
    PRIMES[0] = 100;  // compile error
}
```

There is no `static`. To share a value that changes, pass it to the functions that need it.

## Unused variables

If the value of a variable is never used, it is a compile error, because it is probably a mistake. Only assigning values to the variable does not count as using it.

```rust
fn main() {
    let width = 30;
    let height = 50;  // compile error
    println!(width * width);  // 900
}
```

If you do not need the value, write `_` instead of the name, or start the name with `_`.

```rust
fn main() {
    let (first, _) = (1, 2);
    let _second = 2;
    println!(first);  // 1

    for _ in 0..<2 {
        println!("Hello");
    }
}
```

This applies to the variables of `let`, `for` and [patterns](pattern.md). The parameters of functions and closures do not have to be used.

