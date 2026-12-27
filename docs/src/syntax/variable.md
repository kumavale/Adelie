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

    for _ in 0..2 {
        println!("Hello");
    }
}
```

This applies to the variables of `let`, `for` and [patterns](pattern.md). The parameters of functions and closures do not have to be used.

