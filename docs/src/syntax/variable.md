# Variables

## Declaration and assignment

Variables are declared with `let`.  
In most cases, the type can be omitted.

```rust
fn main() {
    let a: i32 = 42;
    let b = 42;
}
```

See [Type inference](type-inference.md) for how the type is determined if it is omitted.

You do not have to initialize a variable when you declare it, but you cannot use it before it is initialized.

```rust
fn main() {
    let a: i32;
    let b: i32 = a;  // compile error
}
```

## Mutability

Variables are **immutable** by default.

```rust
fn main() {
    let a: i32 = 42;
    a = 57;  // compile error
}
```

To change the value, make the variable mutable with the `mut` keyword.

```rust
fn main() {
    let mut a: i32 = 42;
    a = 57;  // OK!!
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

