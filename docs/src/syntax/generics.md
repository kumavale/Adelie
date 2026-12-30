# Generics

You can define structs and functions whose types are decided later.

```rust
fn main() {
    println!(pick(true, 1, 2));  // 1
    println!(pick(false, "a", "b"));  // b
}
fn pick<T>(first: bool, a: T, b: T) -> T {
    if first { a } else { b }
}
```

`<T>` after the name is a **type parameter**. `T` is replaced with an actual type such as `i32` or `string` when the function is called. You can also write several of them, as in `<T, U>`.

## Structs

Write the type parameters after the name of the `struct`. For `impl`, also write them after `impl`.

```rust
struct Stack<T> {
    items: Vec<T>,
}
impl<T> Stack<T> {
    // `Self` is the same as `Stack<T>`
    fn new() -> Self { Self { items: Vec::new() } }
    fn push(&mut self, value: T) { self.items.push(value); }
    fn len(&self) -> i32 { self.items.len() }
    fn last(&self) -> &T { &self.items[self.items.len() - 1] }
}
fn main() {
    let mut stack = Stack::new();
    stack.push("a");
    stack.push("b");
    println!(stack.len());  // 2
    println!(*stack.last());  // b
}
```

Methods can also have their own type parameters, in addition to those of the struct.

```rust
struct Pair<A, B> { first: A, second: B }
impl<A, B> Pair<A, B> {
    fn with_second<C>(&self, first: A, second: C) -> Pair<A, C> { Pair { first, second } }
}
fn main() {
    let pair = Pair { first: 1, second: "a" };
    let other = pair.with_second(2, true);
    println!("{} {}", other.first, other.second);  // 2 True
}
```

### Methods for specific types

An `impl` can also be written only for some of the types. Its functions can use what is possible only with those types. If the types are different, the functions can have the same name.

```rust
struct Stack<T> { items: Vec<T> }

impl<T> Stack<T> {
    fn new() -> Self { Self { items: Vec::new() } }
    fn push(&mut self, value: T) { self.items.push(value); }
}

impl Stack<i32> {
    fn total(&self) -> i32 { self.items.iter().sum() }
}

impl Stack<string> {
    fn total(&self) -> string { self.items.join("") }
}

// `Stack<Vec<i32>>`, `Stack<Vec<string>>` and so on
impl<T> Stack<Vec<T>> {
    fn total_len(&self) -> i32 { self.items.iter().map(|items| items.len()).sum() }
}

fn main() {
    let mut numbers = Stack::new();
    numbers.push(1);
    numbers.push(2);
    println!(numbers.total());  // 3

    let mut lists = Stack::new();
    lists.push(["a", "b"].into_iter().collect());
    println!(lists.total_len());  // 2
    lists.total();  // compile error
}
```

If the method is needed for all types that satisfy a condition, write a [bound](trait.md#trait-bounds) instead, as in `impl<T: Display> Stack<T>`.

If two `impl`s can be used for the same type, their functions cannot have the same name. For example, `impl<T> Stack<T>` and `impl Stack<i32>` can both be used for `Stack<i32>`.

```rust
struct Stack<T> { items: Vec<T> }
impl<T> Stack<T> {
    fn len(&self) -> i32 { self.items.len() }
}
impl Stack<i32> {
    fn len(&self) -> i32 { 0 }  // compile error
}
```

## Enums

Enums can also have type parameters.

```rust
enum Maybe<T> { Nothing, Just(T) }
impl<T> Maybe<T> {
    fn unwrap_or(self, default: T) -> T {
        match self {
            Maybe::Just(value) => value,
            Maybe::Nothing => default,
        }
    }
}
fn main() {
    println!(find(2).unwrap_or("?"));  // two
    println!(find(3).unwrap_or("?"));  // ?
}
fn find(n: i32) -> Maybe<string> {
    match n {
        1 => Maybe::Just("one"),
        2 => Maybe::Just("two"),
        _ => Maybe::Nothing,
    }
}
```

A struct or an enum can contain itself, as in `struct List<T> { value: T, next: Option<List<T>> }`. It is a compile error if the type arguments grow without end, as in `next: Option<List<Vec<T>>>`.

## Specifying the type arguments

The type arguments are [inferred](type-inference.md) from the arguments and how the value is used. If they cannot be inferred, write them as `::<..>` after the name.

```rust
struct Stack<T> { items: Vec<T> }
impl<T> Stack<T> {
    fn new() -> Self { Self { items: Vec::new() } }
    fn len(&self) -> i32 { self.items.len() }
}
fn type_name<T>() -> string {
    let items: Vec<T> = Vec::new();
    items.GetType().ToString()
}
fn main() {
    let stack = Stack::<i32>::new();
    println!(stack.len());  // 0
    let other: Stack<string> = Stack::new();
    println!(other.len());  // 0
    println!(type_name::<i32>());  // System.Collections.Generic.List`1[System.Int32]
    println!(type_name());  // compile error
}
```

[References](ownership.md#storing-references) such as `&i32` can also be used as type arguments, except for `&mut T` references and the type arguments of .NET types.

## What you can do with values of type parameters

`T` can be any type, so you can only do things with a value of type `T` that are possible with the values of all types.

```rust
fn add<T>(a: T, b: T) {
    let sum = a + b;  // compile error
}
```

- Storing it in a variable or a field, passing it as an argument, and returning it
- Calling the methods of `System.Object`: `ToString`, `GetHashCode` and `GetType`

To do anything else, restrict the types that can be used with a [trait](trait.md#trait-bounds). For example, to calculate with `+`, restrict them to the types that implement `Add` of the standard library.

```rust
use std::ops::Add;

fn sum<T: Add>(a: T, b: T, c: T) -> T { a + b + c }
fn main() {
    println!(sum(1, 2, 3));  // 6
    println!(sum("a", "b", "c"));  // abc
}
```

In the same way, `T: Eq` lets you use `==`, and `T: Display` lets you use `println!`. See [Standard traits](standard-trait.md#using-them-as-bounds) for the details. You can also use the traits that you define.

If you want to do something different for each call, receive it as a [function](closure.md#function-types).

```rust
fn main() {
    let mut words = Vec::new();
    words.push("fig");
    words.push("banana");
    words.push("apple");
    println!(*max(&words, |a, b| (*a).len() < (*b).len()));  // banana
}
fn max<T>(items: &[T], less: fn(&T, &T) -> bool) -> &T {
    let mut result = 0;
    for i in 1..<items.len() {
        if less(&items[result], &items[i]) { result = i; }
    }
    &items[result]
}
```

A value of type `T` may be of a type that is moved, such as `Vec`, so using it [moves](ownership.md) it. To take a value out of an element of a `Vec` or a reference, add the bound `T: Copy`, or add the bound `T: Clone` and use `clone()`. Without a bound, return a reference, as in the example above.

```rust
fn first<T>(items: Vec<T>) {
    let item = items[0];  // compile error
}
fn second<T: Copy>(items: Vec<T>) -> T { items[1] }
fn third<T: Clone>(items: Vec<T>) -> T { items[2].clone() }
```

The bound `T: Copy` is also necessary to use a variable of type `T` in a [closure](closure.md#capturing-variables).

## Functions as values

When you use a generic function as a value, the type arguments are fixed.

```rust
fn main() {
    let f = id::<i32>;
    println!(f(1));  // 1
    let g: fn(string) -> string = id;
    println!(g("a"));  // a
}
fn id<T>(x: T) -> T { x }
```

## Relation to .NET

Generic structs and functions become generics of .NET. They can also be combined with the types of the [.NET libraries](dotnet-library.md#generic-types-and-methods).

To use `T` as a type argument of a .NET type or method, add the bound `T: Copy`. .NET may copy the values, and does not [drop](ownership.md#dropping-values) them, so the types that need `Drop` cannot be used. The bound is also necessary to pass a value of type `T` to .NET, to convert it from or to `System::Object` with `as`, and to call most of the .NET methods of `Vec<T>`, such as `Sort`.

```rust
use System::Collections::Generic::Dictionary;

struct Cache<K, V> { values: Dictionary<K, V>, load: fn(K) -> V }
impl<K: Copy, V: Copy> Cache<K, V> {
    fn new(load: fn(K) -> V) -> Self { Self { values: Dictionary(), load } }
    fn size(&self) -> i32 { self.values.get_Count() }
}
fn main() {
    let cache = Cache::new(|name: string| name.len());
    println!(cache.size());  // 0
    println!((cache.load)("adelie"));  // 6
}
```
