# Functions

A function declaration starts with `fn`.  
In Adelie, the program starts at the function `main()`.

```rust
fn main() {
    foo();
}
fn foo() {
    println!("foo!");
}
```

## Parameters

A function receives arguments if you specify the names and the types of the parameters.

```rust
fn main() {
    area(30, 50);
}
fn area(width: i32, height: i32) {
    println!(width * height);
}
```

## Return values

A function returns a value if you specify the type after `->`.  
If you do not specify it, the function returns the [`()` type](data-types.md#unit-type). `fn foo()` means the same as `fn foo() -> ()`.

```rust
fn main() {
    assert_eq!(area(30, 50), 1500);
}
fn area(width: i32, height: i32) -> i32 {
    return width * height;
}
```

In the last expression, `return` and `;` can be omitted.

```rust
fn main() {
    assert_eq!(area(30, 50), 1500);
}
fn area(width: i32, height: i32) -> i32 {
    width * height
}
```

## Functions that never return

If a function never returns to its caller, for example because it exits the program, write `!` as the type of the return value.  
It can be called wherever a value of any type is needed.

```rust
fn main() {
    println!(divide(6, 3));  // 2
}
fn divide(a: i32, b: i32) -> i32 {
    if b == 0 { fail("division by zero") } else { a / b }
}
fn fail(message: string) -> ! {
    panic!("error: {}", message);
}
```

## Functions as values

Functions can be stored in variables and passed to other functions. See [Closures](closure.md) for the details.

```rust
fn main() {
    println!(twice(increment, 5));  // 7
}
fn increment(x: i32) -> i32 { x + 1 }
fn twice(f: fn(i32) -> i32, x: i32) -> i32 { f(f(x)) }
```

