# Ownership and references

## Moving values

When you assign the value of a struct or a `Vec` to another variable, or pass it to a function, the value is **moved**. The variable cannot be used after the move.

```rust
fn main() {
    let mut a = Vec::new();
    a.push(1);
    let b = a;
    println!(b.len());  // 1
    println!(a.len());  // compile error
}
```

```rust
fn main() {
    let numbers: Vec<i32> = Vec::new();
    consume(numbers);
    consume(numbers);  // compile error
}
fn consume(numbers: Vec<i32>) {}
```

A value is also moved in the following cases.

- Calling a method that receives [`self`](struct.md#methods) without `&`
- Calculating with an [operator](standard-trait.md#operators) such as `+`
- Taking a value out into a variable with [`match` or `if let`](pattern.md#moving-values)
- Taking a value out with [`?`](option-result.md#the--operator)

Comparing values with `==` and so on, or passing them to built-in functions such as `println!`, does not move them.

To keep the original value, pass a copy created with [`clone()`](standard-trait.md#clone).

```rust
fn main() {
    let mut a = Vec::new();
    a.push(1);
    let mut b = a.clone();
    b.push(2);
    println!(a.len());  // 1
    println!(b.len());  // 2
}
```

A `mut` variable can be used again after assigning a new value to it.

```rust
fn main() {
    let mut a = Vec::new();
    a.push(1);
    let b = a;
    a = Vec::new();
    println!(a.len());  // 0
    println!(b.len());  // 1
}
```

## Types that are copied

The values of the following types are copied instead of moved. The original variable can still be used.

- Integer types, floating-point types, the boolean type, the character type and the unit type
- `string`
- Function types
- `&T`
- The types of .NET libraries. For classes, both variables refer to the same object

The values of the following types are moved.

- `Vec<T>` and `Box<T>`
- Structs and enums that you define
- The type parameter `T` of [generics](generics.md), because it is not known which type it will be

The types that you define are copied if they implement [`Copy`](standard-trait.md#copy). Type parameters are copied if they have the bound `T: Copy`.

```rust
#[derive(Copy)]
struct Point { x: i32, y: i32 }
fn main() {
    let a = Point { x: 1, y: 2 };
    let mut b = a;
    b.x = 5;
    println!("{} {}", a.x, b.x);  // 1 5
}
```

## References

To pass a value to a function without moving it, use a reference. `&T` is the type of a reference, and `&a` is a reference to `a`.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(3);
    numbers.push(4);
    println!(sum(&numbers));  // 7
    println!(numbers.len());  // 2
}
fn sum(numbers: &Vec<i32>) -> i32 {
    let mut total = 0;
    for n in numbers {
        total += *n;
    }
    total
}
```

Add `*` to use the value that a reference refers to. You can omit `*` when you call a method, or use a field or an element.

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let mut n = 1;
    let mut p = Point { x: 1, y: 2 };
    increment(&n);
    move_right(&p);
    println!(n);    // 2
    println!(p.x);  // 11
}
fn increment(n: &i32) { *n += 1; }
fn move_right(p: &Point) { p.x += 10; }
```

As in this example, you can also change the value through a `&T` reference.

> Changes through references are not checked yet. They can also change the value of a variable that is not `mut`, so it is recommended to make the variables you change `mut`.

## Restrictions on references

There are restrictions on references, so that they never refer to a variable that no longer exists.

- You cannot return a reference to a local variable. You can return a reference to a field and so on of a reference that was received as an argument.
- You cannot store references in the fields of structs or the elements of a `Vec`.
- You cannot use references in [closures](closure.md#capturing-variables).

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let mut p = Point { x: 1, y: 2 };
    *larger(&p) = 0;
    println!(p.y);  // 0
}
fn larger(p: &Point) -> &i32 {
    if p.x > p.y { &p.x } else { &p.y }
}
```

```rust
fn local() -> &i32 {
    let n = 1;
    &n  // compile error
}
```
