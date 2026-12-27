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

To return more than one value, use a [tuple](data-types.md#tuple-types).

## Variadic functions

A function receives any number of values if you write `...` before the type of the last parameter. In the function, the parameter is a [`Vec`](data-types.md#vec-type) of the values.

```rust
fn main() {
    println!(sum());         // 0
    println!(sum(1, 2, 3));  // 6

    show("fruits", "apple", "orange");
}
fn sum(values: ...i32) -> i32 {
    let mut total = 0;
    for value in values {
        total += value;
    }
    total
}
fn show(title: string, items: ...string) {
    println!("{title}: {}", items.len());  // fruits: 2
}
```

If the values are already in a `Vec`, pass the `Vec` itself.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(10);
    numbers.push(20);
    println!(max(numbers));  // Some(20)
}
fn max(values: ...i32) -> Option<i32> {
    values.into_iter().max()
}
```

Methods can also be variadic, but closures cannot. The type of a variadic parameter cannot be a reference.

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

## Functions in functions

A function that is used only in one place can be written in the function that uses it. It can be used anywhere in the block where it is written, even before its declaration. It hides the variables with the same name outside of the block.

```rust
fn main() {
    println!(square_sum(3, 4));  // 25

    fn square_sum(a: i32, b: i32) -> i32 {
        square(a) + square(b)
    }
    fn square(x: i32) -> i32 {
        x * x
    }
}
```

It cannot use the variables and the generic parameters of the function outside of it. Pass the values as arguments, or use a [closure](closure.md).

```rust
fn main() {
    let rate = 3;
    let with_rate = |x| x * rate;
    println!(with_rate(5));  // 15

    fn show(x: i32) {
        println!(x * rate);  // compile error
    }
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

