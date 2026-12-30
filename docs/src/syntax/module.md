# Modules

As the number of functions and structs grows, you can organize them into modules. They work almost the same as in Rust.

```rust
mod shape {
    pub struct Circle { radius: i32 }
    impl Circle {
        pub fn new(radius: i32) -> Self { Self { radius } }
        pub fn area(&self) -> i32 { square(self.radius) * 3 }
    }
    // Without `pub`, it cannot be used outside of the module
    fn square(n: i32) -> i32 { n * n }
}

fn main() {
    let circle = shape::Circle::new(2);
    println!(circle.area()); // 12
    println!(shape::square(2)); // compile error
}
```

## Visibility

By default, functions, structs, enums, traits, modules, fields and methods can only be used in the module that defines them and the modules inside it. `pub` makes them visible in more places.

| Notation          | Where it can be used          |
| :---------------- | :---------------------------- |
| None, `pub(self)` | In the module that defines it |
| `pub`             | Everywhere                    |
| `pub(crate)`      | In the whole program          |
| `pub(super)`      | In the parent module          |
| `pub(in path)`    | In the module `path`          |

The value of a struct with fields that are not `pub` cannot be created outside of the module. Provide a function that creates the value, as in the example above.

## `use`

With `use`, you can omit the path.

```rust
mod shape {
    pub fn square(n: i32) -> i32 { n * n }
    pub fn cube(n: i32) -> i32 { n * n * n }
    pub mod unit {
        pub fn name() -> string { "cm" }
    }
}

use shape::{cube, square as sq};
use shape::unit;

fn main() {
    println!(sq(3)); // 9
    println!(cube(3)); // 27
    println!(unit::name()); // cm
}
```

| Notation         | Description                                                  |
| :--------------- | :----------------------------------------------------------- |
| `use a::b;`      | Use it as `b`                                                |
| `use a::b as c;` | Use it as `c`                                                |
| `use a::{b, c};` | Use `b` and `c`                                              |
| `use a::*;`      | Use all names in `a`                                         |
| `pub use a::b;`  | Also make it visible to the outside as a name of this module |

You can also write `use` in a block. If a variable outside of the block has the same name as an imported function, using the name in the block is a compile error.

## Paths

Paths start from the current module. You can use the following keywords at the beginning.

| Keyword | Description                                                                 |
| :------ | :-------------------------------------------------------------------------- |
| `crate` | The first file (the one with the `main` function, or `lib.ad` of a library) |
| `self`  | The current module                                                          |
| `super` | The parent module                                                           |

```rust
fn scale() -> i32 { 10 }

mod outer {
    pub mod inner {
        pub fn value() -> i32 { super::base() * crate::scale() }
    }
    fn base() -> i32 { 4 }
}

fn main() {
    println!(outer::inner::value()); // 40
}
```

## Splitting files

If you write `mod name;`, another file is loaded as a module.

```rust
// main.ad
mod shape;

use shape::Circle;

fn main() {
    println!(Circle::new(2).area()); // 12
    println!(shape::rect::area(3, 4)); // 12
}
```

```rust
// shape.ad
pub mod rect;

pub struct Circle { radius: i32 }
impl Circle {
    pub fn new(radius: i32) -> Self { Self { radius } }
    pub fn area(&self) -> i32 { self.radius * self.radius * 3 }
}
```

```rust
// shape/rect.ad
pub fn area(width: i32, height: i32) -> i32 { width * height }
```

The files are searched for in the following order.

| Written in | Declaration  | File to load                           |
| :--------- | :----------- | :------------------------------------- |
| `main.ad`  | `mod shape;` | `shape.ad` or `shape/mod.ad`           |
| `shape.ad` | `mod rect;`  | `shape/rect.ad` or `shape/rect/mod.ad` |

To use the same modules in several programs, write them as a [library](../getting-started/libraries.md).

When compiling, specify only `main.ad`.

```
$ adelie build main.ad
```
