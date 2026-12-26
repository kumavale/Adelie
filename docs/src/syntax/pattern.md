# Pattern matching

`match` compares a value with **patterns** from top to bottom, and runs the arm of the first one that matches.

```rust
fn main() {
    println!(describe(0));  // zero
    println!(describe(7));  // small odd number
    println!(describe(8));  // small even number
    println!(describe(-1));  // negative number
}
fn describe(n: i32) -> string {
    match n {
        0 => "zero",
        1 | 3 | 5 | 7 | 9 => "small odd number",
        2..=8 => "small even number",
        ..0 => "negative number",
        _ => "large number",
    }
}
```

Write the arms in the form `pattern => expression,`. If the expression is a block, the `,` after it can be omitted.

`match` is an **expression** like `if`, so it returns a value. The types of all arms must be the same.

```rust
fn main() {
    let mut count = 0;
    loop {
        match count {
            3 => break,
            n => {
                println!(n);
                count += 1;
            }
        }
    }
    println!(count);  // 3
}
```

## Kinds of patterns

| Pattern                           | Values that match                                                                   |
| :-------------------------------- | :---------------------------------------------------------------------------------- |
| `1`, `-2.5`, `'a'`, `"a"`, `true` | The same value                                                                      |
| `1..=5`, `1..5`, `1..`, `..5`     | The values in the range. They can be used with numeric types and the character type |
| `Color::Red`                      | The variant of an [enum](data-types.md#enum-types)                                       |
| `Shape::Circle(x)`                | The variant of an enum with fields. The fields are also compared with patterns      |
| `Point { x, y: 0 }`               | The value of a [struct](struct.md). The fields are also compared with patterns      |
| `x`, `mut x`                      | All values. The value is stored in the variable `x`                                 |
| `_`                               | All values                                                                          |
| `1 \| 2`                          | The values that match either of the patterns                                        |

Names that start with an uppercase letter are variants of enums, and names that start with a lowercase letter are variables.

If you write `if condition` after the pattern, it matches only if the condition is also true.

```rust
fn main() {
    println!(grade(95, false));  // A
    println!(grade(95, true));  // B
    println!(grade(20, true));  // C
}
fn grade(score: i32, is_late: bool) -> string {
    match score {
        90.. if !is_late => "A",
        n if n >= 60 => "B",
        _ => "C",
    }
}
```

## Enums

The fields of a variant are received with the variables in the pattern.

```rust
enum Shape {
    Point,
    Circle(f64),
    Rect { width: f64, height: f64 },
}
impl Shape {
    fn area(&self) -> f64 {
        match self {
            Shape::Point => 0.0,
            Shape::Circle(r) => *r * *r * 3.14,
            // `Self` is the same as `Shape`
            Self::Rect { width, height } => *width * *height,
        }
    }
}
fn main() {
    println!(Shape::Point.area());  // 0
    println!(Shape::Circle(2.0).area());  // 12.56
    println!(Shape::Rect { width: 2.0, height: 1.5 }.area());  // 3
}
```

If you import the variants with `use`, you can omit the name of the enum.

```rust
enum Answer { Yes, No, Other(string) }
use Answer::*;

fn main() {
    println!(message(Yes));  // OK
    println!(message(Other("maybe")));  // maybe?
}
fn message(answer: Answer) -> string {
    match answer {
        Yes => "OK",
        No => "NG",
        Other(text) => text + "?",
    }
}
```

## Patterns of fields

In `( )`, write the patterns of the fields in the order of their declaration. In `{ }`, write the names and the patterns of the fields, such as `x: 0`, in any order. If you write only the name, such as `x`, the value is stored in the variable `x`.

Write `_` as the pattern of the fields you do not use. If you do not use any of the remaining fields, write `..` at the end.

You can also write patterns inside patterns.

```rust
struct Point { x: i32, y: i32 }
enum Event { Click { at: Point, button: i32 }, Key(char, bool), Close }

fn main() {
    show(Event::Click { at: Point { x: 0, y: 5 }, button: 1 });  // left edge: 5
    show(Event::Click { at: Point { x: 3, y: 4 }, button: 2 });  // right button
    show(Event::Click { at: Point { x: 3, y: 4 }, button: 1 });  // 3, 4
    show(Event::Key('q', false));  // quit
}
fn show(event: Event) {
    match event {
        Event::Click { at: Point { x: 0, y }, .. } => println!("left edge: {}", y),
        Event::Click { button: 2, .. } => println!("right button"),
        Event::Click { at: Point { x, y }, .. } => println!("{}, {}", x, y),
        Event::Key('q', _) | Event::Close => println!("quit"),
        Event::Key(..) => {}
    }
}
```

To store the value of a field in a variable with a different name, write the name of the variable as the pattern.

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let p = Point { x: 1, y: 2 };
    match &p {
        Point { x: a, y: b } => println!(*a + *b),  // 3
    }
    match &p { Point { x } => println!(*x) }  // compile error
}
```

> You cannot write the value of a struct directly after `match`, as in `match Point { 1, 2 } { .. }`. Enclose it in `( )`, as in `match (Point { 1, 2 }) { .. }`.

## Handling all values

`match` must handle all values. If some are missing, the error shows which ones.

```rust
enum Color { Red, Green, Blue }
fn main() {
    let color = Color::Red;
    match color { Color::Red => println!("red"), Color::Green => println!("green") }  // compile error
}
```

```console
error: non-exhaustive patterns: `Color::Blue` is not covered
```

This also helps you notice what you forgot to handle when you add a variant to the enum later.

- A pattern with `if` is treated as missing even if it is written, because the condition may not be true.
- Enums of .NET need `_`, because their values can be ones that are not declared.

A pattern that is never used, because the patterns above it match all of its values, is also an error.

```rust
fn main() {
    match 5 {
        0..=9 => println!("one digit"),
        5 => println!("five"),  // compile error
        _ => {}
    }
}
```

## if let and while let

If you check only one pattern, `if let` is shorter than `match`. It runs the code in `{ }` if the value matches the pattern. The variables of the pattern can be used only in `{ }`.

```rust
enum Event { Click { x: i32, y: i32 }, Key(char), Close }

fn main() {
    show(Event::Click { x: 3, y: 4 });  // click: 3, 4
    show(Event::Key('q'));  // quit
    show(Event::Key('a'));  // other
    show(Event::Close);  // other
}
fn show(event: Event) {
    if let Event::Click { x, y } = event {
        println!("click: {}, {}", x, y);
    } else if let Event::Key('q') = event {
        println!("quit");
    } else {
        println!("other");
    }
}
```

It can also return a value, like `if`. In that case, `else` is required.

```rust
fn main() {
    let score = Some(80);
    let text = if let Some(n) = score { n.to_string() } else { "no score" };
    println!(text);  // 80
}
```

`while let` repeats the body while the value matches the pattern.

```rust
fn main() {
    let mut stack = Vec::new();
    stack.push(1);
    stack.push(2);
    stack.push(3);
    let mut sum = 0;
    // `pop` removes the last element, and returns it as an `Option`
    while let Some(n) = stack.pop() {
        sum += n;
    }
    println!(sum);  // 6
}
```

[`Some` and `None`](option-result.md) are the variants of an enum in the standard library.

A pattern that matches all values is an error, because there is no point in checking it.

```rust
fn main() {
    if let x = 5 { println!(x); }  // compile error
}
```

> You cannot combine it with other conditions using `&&` yet, as in `if let Some(n) = score && n > 60`. Write another `if` in `{ }`.

You can also write patterns before `in` of [`for`](control.md#for). Unlike `if let`, only patterns that match all values can be used.

## Moving values

The values that are stored in variables with `match`, `if let`, `while let` and `for` are [moved](ownership.md). After a value has been taken out, the original variable cannot be used.

```rust
enum Command { Add(Vec<i32>), Quit }
fn main() {
    let command = Command::Add(Vec::new());
    match command {
        Command::Add(items) => println!(items.len()),  // 0
        Command::Quit => {}
    }
    let other = command;  // compile error
}
```

If you add `&` to match a reference, the variables refer to the fields. The value is not moved, so the original variable can still be used. This also applies to matching `self` in a method with `&self`.

You can also change the values of the fields through the references.

```rust
enum Command { Add(Vec<i32>), Move(i32), Quit }
fn main() {
    let mut command = Command::Move(1);
    match &command {
        Command::Add(items) => println!(items.len()),
        Command::Move(n) => *n += 10,
        Command::Quit => {}
    }
    match command {
        Command::Move(n) => println!(n),  // 11
        _ => {}
    }
}
```

You cannot take a value out of a reference or an element of a `Vec`. In this case, also add `&` to match a reference.

```rust
enum Command { Add(Vec<i32>), Quit }
fn run(commands: &Vec<Command>) {
    match commands[0] { Command::Add(items) => println!(items.len()), _ => {} }  // compile error
    match &commands[0] {
        Command::Add(items) => println!(items.len()),  // 0
        Command::Quit => {}
    }
}
fn main() {
    let mut commands = Vec::new();
    commands.push(Command::Add(Vec::new()));
    run(&commands);
}
```
