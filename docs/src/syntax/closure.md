# Closures

A closure is a function that can be written directly in an expression. It can be stored in a variable, or passed to another function.

```rust
fn main() {
    let add = |a: i32, b: i32| a + b;
    println!(add(1, 2));  // 3
}
```

Write the parameters between `|` and `|`, followed by the expression that is the body.

| Notation                   | Description                                                 |
| :------------------------- | :---------------------------------------------------------- |
| `\|x: i32\| x + 1`         | One parameter                                               |
| `\|\| 42`                  | No parameters                                               |
| `\|x: i32\| { .. }`        | The body is a block. `return` can also be used              |
| `\|x: i32\| -> i64 { .. }` | With the type of the return value. The body must be a block |

## Omitting the types

The types of the parameters can be omitted if they can be inferred from how the closure is used.

```rust
fn main() {
    // Determined by the arguments of the first call
    let add = |a, b| a + b;
    println!(add(1, 2));  // 3

    // Determined by the type of the parameter it is passed to
    println!(apply(|x| x * 10, 5));  // 50
}
fn apply(f: fn(i32) -> i32, x: i32) -> i32 { f(x) }
```

A closure cannot be called with arguments of different types.  
It is a compile error if nothing determines the type.

```rust
fn main() {
    let ignore = |x| {};  // compile error
}
```

## Capturing variables

A closure can use the variables of the outer function. The variables are **shared** by the outer function and the closure.

```rust
fn main() {
    let mut count = 0;
    let increment = || { count += 1; };
    increment();
    increment();
    println!(count);  // 2
}
```

While a [reference](ownership.md#rules-for-borrowing) to a shared variable is in use, you cannot call a closure that changes the variable.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(1);
    let add = || numbers.push(2);
    let first = &numbers[0];
    add();  // compile error
    println!(*first);  // 1
    add();
    println!(numbers.len());  // 2
}
```

If a variable that a closure uses is moved, you cannot call the closure until you assign a new value to the variable.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(1);
    let count = || numbers.len();
    let moved = numbers;
    println!(count());  // compile error
    numbers = Vec::new();
    println!("{} {}", count(), moved.len());  // 0 1
}
```

The shared variables can be used even after the outer function has ended.

```rust
fn main() {
    let a = counter();
    let b = counter();
    println!(a());  // 1
    println!(a());  // 2
    println!(b());  // 1
}
fn counter() -> fn() -> i32 {
    let mut count = 0;
    || { count += 1; count }
}
```

However, `&T` [references](ownership.md) and the values that call [`drop`](ownership.md#dropping-values) cannot be used in a closure. `&self` is also a reference, so store the fields you need in variables first. To pass a value that calls `drop` to another thread, use [`std::thread::spawn_with`](../standard-library/std.md#stdthread).

```rust
struct Button {
    label: string,
}
impl Button {
    fn on_click(&self) -> fn() {
        let label = self.label;
        || println!("clicked: {}", label)
    }
}
fn main() {
    let button = Button { label: "OK" };
    let click = button.on_click();
    click();
}
```

```text
clicked: OK
```

An [iterator](iterator.md#arrays-and-vec) created with `v.iter()` also refers to `v`. If `v` is a reference received as an argument, a closure that uses the iterator cannot be returned from the function. Create the iterator with `v.clone().into_iter()` instead.

If the type of a variable contains a [type parameter](generics.md) `T`, add the bound `T: Copy` to use it in a closure, because `T` may be a type that calls `drop`.

```rust
fn main() {
    let greet = repeater("Hi");
    println!(greet(3));  // Hi Hi Hi
}
fn repeater<T: Copy + Display>(value: T) -> fn(i32) -> string {
    |count| {
        let mut text = value.to_string();
        for _ in 1..count { text += " " + value.to_string(); }
        text
    }
}
```

## Function types

The type of a function or a closure is written as `fn(types of the parameters) -> type of the return value`. If there is no return value, omit `->` and everything after it.

```rust
struct Command {
    name: string,
    run: fn(i32) -> i32,
}
fn main() {
    let mut commands: Vec<Command> = Vec::new();
    commands.push(Command { name: "double", run: |x| x * 2 });
    commands.push(Command { name: "square", run: |x| x * x });

    for command in &commands {
        // Enclose the field in `()` to call the function in it
        println!("{}: {}", command.name, (command.run)(7));
    }
}
```

```text
double: 14
square: 49
```

A function can also receive a function and return a new one.

```rust
fn main() {
    let f = compose(|x| x + 1, double);
    println!(f(3));  // 8
}
fn compose(f: fn(i32) -> i32, g: fn(i32) -> i32) -> fn(i32) -> i32 {
    |x| g(f(x))
}
fn double(x: i32) -> i32 { x * 2 }
```

Functions declared with `fn` can also be used as values, like `double` in the example above.  
[Generic functions](generics.md) can be used if you write the type arguments, as in `id::<i32>`, or if the type they are assigned to determines them.  
Methods, constructors, `Vec::new` and overloaded .NET methods cannot be used as values. Call them in a closure instead.

```rust
fn main() {
    let max: fn(i32, i32) -> i32 = |a, b| System::Math::Max(a, b);
    println!(max(3, 5));  // 5
}
```

## Closures that do not return a value

A closure that returns a value cannot be used where the type is `fn(i32)`, which has no return value. Add `;` to discard the value.

```rust
fn main() {
    let mut numbers = Vec::new();
    each(3, |x| { numbers.push(x); });
    each(3, |x| x + 1);  // compile error
    each(3, |x| { x + 1; });
    println!(numbers.len());  // 3
}
fn each(count: i32, f: fn(i32)) {
    for i in 0..count {
        f(i);
    }
}
```
