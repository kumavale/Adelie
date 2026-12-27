# Type inference

In most cases, the type of a variable can be omitted. It is determined not only by the first value, but also by how the variable is used later.

```rust
fn main() {
    let a = 42;           // i32
    let b = "foo";        // string
    println!("{a} {b}");  // 42 foo

    let mut names = Vec::new();
    names.push("adelie"); // This makes it a `Vec<string>`
    println!(names[0].len());  // 6
}
```

The types of literals are also determined by how they are used. If only one `impl` of a [trait](trait.md) fits the value, its type is determined by that `impl`. If nothing determines it, an integer is `i32`, and a floating-point number is `f64`.

```rust
fn main() {
    let a = 1;  // `i64`, because of the type of the parameter of `add`
    println!(add(a, 3000000000));  // 3000000001
}
fn add(a: i64, b: i64) -> i64 { a + b }
```

## Omitting a part of a type

Write `_` for the part of the type that you want to omit.

```rust
fn main() {
    let words: Vec<_> = "a b c".split(" ");
    println!(words.len());  // 3
}
```

## Where the types are required

The types cannot be omitted in the following places.

- The parameters and the return value of a function
- The fields of a struct

It is also a compile error if there is nothing that determines the type.

```rust
fn main() {
    let names = Vec::new();  // compile error
}
```

```rust
fn main() {
    let names: Vec<string> = Vec::new();
    println!(names.len());  // 0
}
```

The types of the parameters and the return value of a [closure](closure.md) are also inferred from how it is used.
