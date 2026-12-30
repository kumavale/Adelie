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
        2..<=8 => "small even number",
        ..<0 => "negative number",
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
| `1..<=5`, `1..<5`, `1..`, `..<5`  | The values in the range. They can be used with numeric types and the character type |
| `MAX`, `Self::MAX`                | The value of the [constant](#constants)                                             |
| `Color::Red`                      | The variant of an [enum](data-types.md#enum-types)                                  |
| `Shape::Circle(x)`                | The variant of an enum with fields. The fields are also compared with patterns      |
| `Point { x, y: 0 }`, `Meters(x)`  | The value of a [struct](struct.md). The fields are also compared with patterns      |
| `[x, 0]`, `[x, ..]`               | The [array or `Vec`](#arrays-and-vec). The elements are also compared with patterns |
| `(x, 0)`                          | The [tuple](data-types.md#tuple-types). The values are also compared with patterns  |
| `x`, `mut x`                      | All values. The value is stored in the variable `x`                                 |
| `n @ 1..<=5`                      | The values that match the pattern after `@`. The whole value is stored in `n`       |
| `_`                               | All values                                                                          |
| `1 \| 2`                          | The values that match either of the patterns                                        |

Names that start with an uppercase letter are variants of enums or constants, and names that start with a lowercase letter are variables.

If you write `if condition` after the pattern, it matches only if the condition is also true. The condition can only read the value and the variables of the pattern. It cannot change or move them, because the next patterns are checked with the same value if the condition is false.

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

To use the value that matched a range or a variant, write the name of a variable and `@` before the pattern. To write several patterns after `@`, enclose them in `( )`. There cannot be other variables in the patterns after `@`.

```rust
fn main() {
    println!(describe(Some(7)));  // one digit: 7
    println!(describe(Some(50)));  // round: 50
    println!(describe(None));  // None
}
fn describe(value: Option<i32>) -> string {
    match value {
        Some(n @ 0..<=9) => format!("one digit: {n}"),
        Some(n @ (10 | 50 | 100)) => format!("round: {n}"),
        other @ (Some(_) | None) => format!("{other:?}"),
    }
}
```

## Constants

A [constant](variable.md#constants) in a pattern matches the same value. It can also be used at the ends of a range. The type of the constant must be a number, a character, `bool`, `string` or an enum whose variants have no fields.

```rust
const FREEZING: i32 = 0;
const BOILING: i32 = 100;

fn state(temperature: i32) -> string {
    match temperature {
        FREEZING => "freezing",
        ..<FREEZING => "ice",
        FREEZING..<BOILING => "water",
        BOILING.. => "steam",
    }
}
fn main() {
    println!(state(25));  // water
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

Write `_` as the pattern of the fields you do not use. If you do not use any of the remaining fields, write `..` instead of them.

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

In `( )`, `..` can also be written at the beginning or in the middle. The same applies to tuples.

```rust
fn main() {
    let (first, .., last) = (1, 2, 3, 4);
    println!("{first} {last}");  // 1 4
    show((0, 5));  // on the vertical axis
    show((3, 4));  // 3, 4
}
fn show(point: (i32, i32)) {
    match point {
        (0, 0) => println!("origin"),
        (0, _) => println!("on the vertical axis"),
        (_, 0) => println!("on the horizontal axis"),
        (x, y) => println!("{x}, {y}"),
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

> You cannot write the value of a struct directly after `match`, as in `match Point { x: 1, y: 2 } { .. }`. Enclose it in `( )`, as in `match (Point { x: 1, y: 2 }) { .. }`.

## Arrays and Vec

In `[ ]`, write the patterns of the elements of an [array](data-types.md#array-type), a [`Vec`](data-types.md#vec-type) or a [slice](data-types.md#slices). The value matches only if it has the same number of elements as the pattern.

If you write `..`, there can be any number of elements in its place. It can be written at the beginning, in the middle or at the end, but only once.

```rust
fn main() {
    println!(run(Vec::from(["add", "milk"])));  // added milk
    println!(run(Vec::from(["add", "milk", "eggs"])));  // too many names
    println!(run(Vec::new()));  // usage: add <name>
    println!(run(Vec::from(["remove"])));  // unknown command: remove
}
fn run(args: Vec<string>) -> string {
    match args {
        [] | ["add"] => "usage: add <name>",
        ["add", name] => format!("added {name}"),
        ["add", ..] => "too many names",
        [command, ..] => format!("unknown command: {command}"),
    }
}
```

The length of an array is known when the program is compiled, so a pattern that has a different number of elements is an error. Its elements can be taken out with `let`.

```rust
fn main() {
    let [x, y, z] = [1, 2, 3];
    println!(x + y + z);  // 6
    let [first, .., last] = ["a", "b", "c", "d"];
    println!("{first} {last}");  // a d

    let [a, b] = [1, 2, 3];  // compile error
}
```

The lengths of a `Vec` and a slice are not known, so the other lengths must be handled too, for example with `else`.

```rust
fn parse(line: string) -> Option<(string, string)> {
    let [key, value] = line.split("=") else { return None; };
    Some((key.trim(), value.trim()))
}
fn main() {
    println!("{:?}", parse("name = Taro"));  // Some(("name", "Taro"))
    println!("{:?}", parse("name"));  // None
}
```

To store the elements in the place of `..` in a variable, write `rest @ ..`. The variable becomes a [slice](data-types.md#slices), so this can only be used when you match a [reference](#moving-values).

```rust
fn sum(numbers: &[i32]) -> i32 {
    match numbers {
        [] => 0,
        [first, rest @ ..] => *first + sum(rest),
    }
}
fn main() {
    println!(sum(&[1, 2, 3]));  // 6
    let args = Vec::from(["run", "a.ad", "b.ad"]);
    if let ["run", files @ ..] = &args {
        println!("{files:?}");  // ["a.ad", "b.ad"]
    }
}
```

## Handling all values

`match` must handle all values. If some are missing, the error shows which ones.

```rust
enum Color { Red, Green, Blue }
fn main() {
    show(Color::Red);
}
fn show(color: Color) {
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
        0..<=9 => println!("one digit"),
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

[`matches!`](../std/builtin.html#matches) returns whether a value matches a pattern as a `bool`.

```rust
fn main() {
    println!(is_vowel('e'));  // True
}
fn is_vowel(c: char) -> bool { matches!(c, 'a' | 'e' | 'i' | 'o' | 'u') }
```

### Combining conditions

You can connect `let` with other conditions using `&&`. They are checked from left to right, and the rest of them are not checked if one of them is not true. The variables can be used in the conditions after them, and in `{ }`.

```rust
fn main() {
    let scores = Vec::from([80, 45]);
    if let Some(first) = scores.get(0) && let Some(second) = scores.get(1) && first > second {
        println!("the first score is higher by {}", first - second);  // the first score is higher by 35
    } else {
        println!("no");
    }

    let mut numbers = Vec::from([1, 2, 3, 4, 5]);
    let mut sum = 0;
    while sum < 8 && let Some(n) = numbers.pop() {
        sum += n;
    }
    println!("{sum} {numbers:?}");  // 9 [1, 2, 3]
}
```

The conditions after the first `&&` can also be patterns that match all values, to declare a variable that is used in the rest of the conditions. `||` cannot be used outside of parentheses together with `let`, because the variables might have no values.

## let with else

`let` with `else` takes the value out if it matches the pattern, and runs the block after `else` if it does not. Unlike `if let`, the variables can be used after the statement, so the rest of the function does not need to be nested.

```rust
fn main() {
    println!(area("3x4"));  // 12
    println!(area("3"));  // -1
}
fn area(size: string) -> i32 {
    let Some((width, height)) = size.split_once("x") else { return -1; };
    let (Ok(width), Ok(height)) = (width.parse::<i32>(), height.parse::<i32>()) else { return -1; };
    width * height
}
```

The block must not continue to the next statement, because the variables have no values. End it with `return`, `break`, `continue`, `panic!` and so on. The variables of the pattern cannot be used in the block.

```rust
fn main() {
    let Some(n) = Some(5) else { println!("none"); };  // compile error
    println!(n);
}
```

## let, parameters and for

Patterns can also be written in the following places. Unlike `if let`, only patterns that match all values can be used.

- After `let` without `else`
- In the parameters of functions and [closures](closure.md)
- Before `in` of [`for`](control.md#for)

```rust
struct Point { x: i32, y: i32 }

fn length(Point { x, y }: Point) -> i32 { x * x + y * y }

fn main() {
    let (a, mut b) = (1, 2);
    b += a;
    println!("{a} {b}");  // 1 3

    println!(length(Point { x: 3, y: 4 }));  // 25

    let add = |(a, b), c| a + b + c;
    println!(add((1, 2), 3));  // 6

    for (i, name) in ["Taro"].iter().enumerate() {
        println!("{i} {name}");  // 0 Taro
    }

    let Some(n) = Some(5);  // compile error
}
```

## Moving values

The values that are stored in variables with patterns are [moved](ownership.md). After a value has been taken out, the original variable cannot be used.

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

With `&mut`, you can also change the values of the fields through the references.

```rust
enum Command { Add(Vec<i32>), Move(i32), Quit }
fn main() {
    let mut command = Command::Move(1);
    match &mut command {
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

If you take an element that is not `Copy` out of an array or a `Vec`, the whole array or `Vec` is moved. To keep using it, match a reference.

```rust
struct User { name: string }
fn main() {
    let mut users = Vec::from([User { name: "Taro" }, User { name: "Hanako" }]);
    if let [first, .., last] = &mut users {
        first.name = "Jiro";
        println!(last.name);  // Hanako
    }
    if let [first, ..] = users {
        println!(first.name);  // Jiro
    }
    println!(users.len());  // compile error
}
```

You cannot take a value out of a reference or an element of a `Vec`. In this case, also add `&` to match a reference.

```rust
enum Command { Add(Vec<i32>), Quit }
fn run(commands: &[Command]) {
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
