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

### Named arguments

You can write the name of the parameter before an argument. It makes the meaning of numbers and `bool` values clear. No declaration is needed, so it can be used for every function.

```rust
fn main() {
    println!(area(width: 30, height: 50)); // 1500
    println!(area(height: 50, width: 30)); // 1500
    println!(area(30, height: 50));        // 1500
}
fn area(width: i32, height: i32) -> i32 {
    width * height
}
```

- Named arguments can be written in any order. They are evaluated in the order in which you write them
- Arguments without names are passed in order, and must be written before the named ones
- The arguments of [closures](closure.md), values of function types, macros, and variants of enums such as `Some(1)` cannot have names

### Default values

If you write `=` and a value after the type of a parameter, the argument can be omitted.

```rust
fn main() {
    println!(greet("Alice"));               // Hello, Alice!
    println!(greet("Bob", "Good morning")); // Good morning, Bob!
    println!(greet("Carol", mark: "?"));    // Hello, Carol?
}
fn greet(name: string, greeting: string = "Hello", mark: string = "!") -> string {
    format!("{greeting}, {name}{mark}")
}
```

- The value must be one that can be written as a [constant](variable.md#constants). A new value is made for every call, so changing it in the function does not affect the next call
- The parameters with default values must come after the ones without them. Only a [variadic parameter](#variadic-functions) can follow them
- For the functions of a [trait](trait.md), write the default values in the declaration of the trait, not in the `impl`
- The type of the parameter cannot contain a [generic parameter](generics.md)
- When you use the function as a [value](#functions-as-values), all the arguments are needed

If the value depends on another argument or has to be calculated, receive an `Option`.

```rust
fn main() {
    println!(area(30));                   // 900
    println!(area(30, height: Some(50))); // 1500
}
fn area(width: i32, height: Option<i32> = None) -> i32 {
    width * height.unwrap_or(width)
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
    println!(sum());        // 0
    println!(sum(1, 2, 3)); // 6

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
    println!("{title}: {items.len()}"); // fruits: 2
}
```

If the values are already in a `Vec`, pass the `Vec` itself.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(10);
    numbers.push(20);
    println!(max(numbers)); // Some(20)
}
fn max(values: ...i32) -> Option<i32> {
    values.into_iter().max()
}
```

Methods can also be variadic, but closures cannot. The type of a variadic parameter cannot be a `&mut T` reference.

## Functions that never return

If a function never returns to its caller, for example because it exits the program, write `!` as the type of the return value.  
It can be called wherever a value of any type is needed.

```rust
fn main() {
    println!(divide(6, 3)); // 2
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
    println!(square_sum(3, 4)); // 25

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
    println!(with_rate(5)); // 15

    fn show(x: i32) {
        println!(x * rate); // compile error
    }
}
```

## Types in functions

`struct`, `enum`, `trait`, `impl`, `type` and `const` can also be written in a function, in the same way as functions. This is useful for a type that is used only in one function.

```rust
fn main() {
    let mut stats = Stats { count: 0, total: 0 };
    for score in [70, 85, 91] {
        stats.add(score);
    }
    println!(stats.average()); // 82

    struct Stats {
        count: i32,
        total: i32,
    }

    impl Stats {
        fn add(&mut self, score: i32) {
            self.count += 1;
            self.total += score;
        }

        fn average(&self) -> i32 {
            self.total / self.count
        }
    }
}
```

- The names can be used only in the block where they are written, so `pub` is not written for them.
- If there is a type with the same name outside of the function, the one in the function is used.
- They cannot use the variables and the generic parameters of the function, or `Self` of the `impl` that contains it.
- An `impl` applies to the type itself, so what it adds to a type outside of the function can be used outside of the function too.
- `mod`, `extern` and the functions with `#[test]` cannot be written in a function.

## Functions as values

Functions can be stored in variables and passed to other functions. See [Closures](closure.md) for the details.

```rust
fn main() {
    println!(twice(increment, 5)); // 7
}
fn increment(x: i32) -> i32 { x + 1 }
fn twice(f: fn(i32) -> i32, x: i32) -> i32 { f(f(x)) }
```

