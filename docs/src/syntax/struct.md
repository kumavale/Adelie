# Structs and methods

## Defining a struct

`struct` defines a type that combines several values.

```rust
struct Point {
    x: i32,
    y: i32,
}
fn main() {
    let p = Point { x: 1, y: 2 };
    println!(p.x);  // 1
    println!(p.y);  // 2
}
```

To create the value of a struct, write the names and the values of all fields. The fields can be written in any order, and the values are calculated in the order you write them.

If a variable has the same name as the field, you can write only the name.

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let x = 3;
    let p = Point { y: 4, x };  // The same as `Point { y: 4, x: x }`
    println!("{}, {}", p.x, p.y);  // 3, 4

    let p = Point { x: 1 };  // compile error
    let p = Point { 1, 2 };  // compile error
}
```

To create a value that is different only in some of the fields, write `..` and another value of the same struct at the end. The rest of the fields are taken from it.

```rust
#[derive(Default)]
struct Settings { width: i32, height: i32, title: string, is_dark: bool }

fn main() {
    let base = Settings { width: 800, height: 600, title: "Adelie", is_dark: false };
    let dark = Settings { is_dark: true, ..base };
    println!("{} {} {}", dark.width, dark.title, dark.is_dark);  // 800 Adelie true

    let empty = Settings { title: "Empty", ..Settings::default() };
    println!("{} {}", empty.width, empty.title);  // 0 Empty
}
```

Fields that are not [`Copy`](standard-trait.md#copy) are [moved](ownership.md) out of the value. Write `..base.clone()` to continue to use all of it.

To change the value of a field, the variable must be `mut`.

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let mut p = Point { x: 1, y: 2 };
    p.x += 10;
    println!(p.x);  // 11

    let q = Point { x: 1, y: 2 };
    q.x += 10;  // compile error
    println!(q.x);  // 1
}
```

## Structs with one field

A number may be a length in meters or in feet, and an ID may belong to a user or to an order. If you define a type for each of them, using the wrong one becomes a compile error. For a struct with exactly one field, the name of the field can be omitted. Write the type of the field in `( )`, and `;` at the end.

```rust
#[derive(Copy, Debug, Add, Mul)]
struct Meters(f64);

#[derive(Copy)]
struct Feet(f64);

impl Feet {
    fn to_meters(self) -> Meters { Meters(self.0 * 0.3048) }
}

fn main() {
    let distance = Meters(1.5) + Feet(10.0).to_meters();
    println!(distance.0);  // 4.548
    println!("{:?}", distance * 2.0);  // Meters(9.096)

    let Meters(value) = distance;
    println!(value);  // 4.548

    Meters(1.0) + Feet(1.0);  // compile error
}
```

- Create the value with `Meters(1.5)`, and use the field with `.0` or the [pattern](pattern.md) `Meters(value)`.
- `Meters` is also a function that receives the field, so you can write `numbers.iter().map(Meters)`.
- To use the field in other modules, write `pub` before the type: `struct Meters(pub f64);`. Without it, the other modules cannot create the value with `Meters(..)` either. See [Modules](module.md) for the details.
- The calculations of the field can be used by writing them in `#[derive(..)]`.

| Trait                                   | What it lets you do             |
| :-------------------------------------- | :------------------------------ |
| `Add`, `Sub`                            | `Meters + Meters`               |
| `Mul`, `Div`                            | `Meters * f64`                  |
| `Neg`                                   | `-Meters`                       |
| `BitAnd`, `BitOr`, `BitXor` and `Not` | `Flags \| Flags`, `!Flags`     |

Two or more fields must have names, so that their order is not mistaken.

```rust
struct Point(i32, i32);  // compile error
```

## Methods

Define the functions of a struct in `impl`. `Self` represents the type of the `impl`.

```rust
struct Counter {
    count: i32,
}
impl Counter {
    // A function that does not receive `self` is called as `Counter::new()`
    fn new() -> Self {
        Self { count: 0 }
    }
    // A method that reads the value
    fn get(&self) -> i32 {
        self.count
    }
    // A method that changes the value
    fn add(&mut self, n: i32) {
        self.count += n;
    }
}
fn main() {
    let mut counter = Counter::new();
    counter.add(3);
    counter.add(4);
    println!(counter.get());  // 7
}
```

| First parameter | Description                                                                                      |
| :-------------- | :----------------------------------------------------------------------------------------------- |
| None            | Called as `Type::function()`                                                                     |
| `&self`         | Called as `value.function()`. It cannot change the values of the fields                          |
| `&mut self`     | Called as `value.function()`. It can change the values of the fields. The variable must be `mut` |
| `self`          | Called as `value.function()`. It [moves](ownership.md) the value                                 |

```rust
struct Counter { count: i32 }
impl Counter {
    fn add(&mut self, n: i32) { self.count += n; }
}
fn main() {
    let counter = Counter { count: 0 };
    counter.add(1);  // compile error
    println!(counter.count);  // 0
}
```

Use a method that receives `self` without `&` to take a value out and return it, or to change the value and return it. If the type does not implement [`Copy`](standard-trait.md#copy), the original variable cannot be used after the call. With `mut self`, the method can change the value it received.

```rust
struct Message { words: Vec<string> }
impl Message {
    fn new() -> Self { Self { words: Vec::new() } }
    fn with(mut self, word: string) -> Self {
        self.words.push(word);
        self
    }
    fn into_words(self) -> Vec<string> { self.words }
}
fn main() {
    let message = Message::new().with("a").with("b");
    let words = message.into_words();
    println!(words.len());  // 2
    message.into_words();  // compile error
}
```

Constants related to the type can also be written in `impl`. See [Constants](variable.md#constants).

## Notes

- After assigning the value of a struct to another variable, the original variable cannot be used. See [Ownership and references](ownership.md) for the details.
- To compare structs with `==`, calculate with `+`, or show them with `println!`, implement the [standard traits](standard-trait.md).
- The type of a field cannot be the same as the struct itself, because a value could never be created. Use `Option<T>`, `Vec<T>` and so on to contain other values of the same type.
- To decide the types of the fields later, use [generics](generics.md).
- To define methods that several types have in common, use [traits](trait.md).

```rust
struct Node {
    value: i32,
    children: Vec<Node>,
}
impl Node {
    fn new(value: i32) -> Self { Self { value, children: Vec::new() } }
    fn sum(&self) -> i32 {
        let mut total = self.value;
        for child in &self.children {
            total += child.sum();
        }
        total
    }
}
fn main() {
    let mut root = Node::new(1);
    root.children.push(Node::new(2));
    root.children.push(Node::new(3));
    println!(root.sum());  // 6
}
```
