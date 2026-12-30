# Traits

A trait defines what several types have in common.

```rust
trait Shape {
    fn area(&self) -> f64;
}
struct Square { size: f64 }
impl Shape for Square {
    fn area(&self) -> f64 { self.size * self.size }
}
struct Rect { width: f64, height: f64 }
impl Shape for Rect {
    fn area(&self) -> f64 { self.width * self.height }
}
fn main() {
    println!(Square { size: 3.0 }.area());  // 9
    print_area(&Rect { width: 2.0, height: 4.0 });  // 8
}
// Accepts only the values of types that implement `Shape`
fn print_area<T: Shape>(shape: &T) {
    println!(shape.area());
}
```

Write the names and the types of the functions in `trait`, and what they do for a type in `impl Trait for Type`. It is a compile error if you do not implement all functions of the `trait`.

```rust
trait Shape {
    fn area(&self) -> f64;
}
struct Square { size: f64 }
impl Shape for Square {}  // compile error
```

The functions of a trait have the same visibility as the trait, so do not add `pub`. Besides `&self`, they can also receive [`&mut self` and `self`](struct.md#methods). In `impl`, write them in the same way as in `trait`.

See [Standard traits](standard-trait.md) for the traits that the standard library provides for comparing with `==`, calculating with `+`, showing with `println!` and so on.

## Functions with a body

If you write the body of a function in `trait`, it can be omitted in `impl`. If it is also written in `impl`, that one is used.

```rust
trait Greet {
    fn name(&self) -> string;
    fn greet(&self) -> string { "Hello, " + self.name() }
}
struct Dog {}
impl Greet for Dog {
    fn name(&self) -> string { "dog" }
}
struct Cat {}
impl Greet for Cat {
    fn name(&self) -> string { "cat" }
    fn greet(&self) -> string { "Meow" }
}
fn main() {
    println!(Dog {}.greet());  // Hello, dog
    println!(Cat {}.greet());  // Meow
}
```

## Functions without a value

You can also write functions that do not receive `self`. `Self` represents the type that implements the trait.

```rust
trait Zero {
    fn zero() -> Self;
}
impl Zero for i32 {
    fn zero() -> Self { 0 }
}
impl Zero for string {
    fn zero() -> Self { "zero" }
}
fn make<T: Zero>() -> T { T::zero() }
fn main() {
    println!(i32::zero());  // 0
    println!(make::<string>());  // zero
    // The type is also determined by how the value is used
    let n: i32 = Zero::zero();
    println!(n);  // 0
}
```

## Types that can implement traits

You can implement a trait not only for the structs and enums that you define, but also for built-in types such as `i32` and `string`, `Vec<T>`, and the types of the [.NET libraries](dotnet-library.md).

```rust
use System::DateTime;

trait Describe {
    fn describe(&self) -> string;
}
impl Describe for bool {
    fn describe(&self) -> string { if *self { "yes" } else { "no" } }
}
impl Describe for DateTime {
    fn describe(&self) -> string { "year " + self.get_Year().to_string() }
}
fn main() {
    println!(true.describe());  // yes
    println!(DateTime(2020, 1, 1).describe());  // year 2020
}
```

You cannot implement a trait for references such as `&T`. If `T` implements `Display`, `Debug`, `Eq`, `Ord` or `Hash`, then `&T` also implements it. You also cannot implement the same trait twice for one type.

```rust
trait Describe {}
impl<T> Describe for Vec<T> {}
impl Describe for Vec<i32> {}  // compile error
```

## Trait bounds

If you write a trait after a [type parameter](generics.md), as in `T: Shape`, `T` is restricted to the types that implement `Shape`. You can then call the functions of the trait with values of type `T`.

```rust
trait Show { fn show(&self) -> string; }
impl Show for i32 { fn show(&self) -> string { self.to_string() } }

fn twice<T: Show>(value: T) -> string { value.show() + value.show() }
fn main() {
    println!(twice(1));  // 11
    println!(twice("a"));  // compile error
}
```

Connect several traits with `+`. If it gets long, you can write the bounds in `where` before the body. In `where`, you can also write bounds for types other than type parameters, as in `Vec<T>: Show`.

```rust
trait Show { fn show(&self) -> string; }
trait Double { fn double(&self) -> Self; }
impl Show for i32 { fn show(&self) -> string { self.to_string() } }
impl Double for i32 { fn double(&self) -> Self { *self * 2 } }

fn f<T: Show + Double>(value: T) -> string { value.double().show() }
fn g<T, U>(a: T, b: U) -> string
where
    T: Show + Double,
    U: Show,
{
    a.double().show() + b.show()
}
fn main() {
    println!(f(5));  // 10
    println!(g(5, 6));  // 106
}
```

You can also write bounds in `impl`. In the following example, `Vec<T>` implements `Show` only if the type of the elements implements `Show`.

```rust
trait Show { fn show(&self) -> string; }
impl Show for i32 { fn show(&self) -> string { self.to_string() } }
impl<T: Show> Show for Vec<T> {
    fn show(&self) -> string {
        let mut result = "[";
        for item in self {
            result += " " + item.show();
        }
        result + " ]"
    }
}
struct Pair<T> { first: T, second: T }
// A method that can be used only if the bounds are satisfied
impl<T: Show> Pair<T> {
    fn both(&self) -> string { self.first.show() + ", " + self.second.show() }
}
fn main() {
    let mut items = Vec::new();
    items.push(1);
    items.push(2);
    println!(items.show());  // [ 1 2 ]
    println!(Pair { first: 1, second: 2 }.both());  // 1, 2
    println!(Pair { first: "a", second: "b" }.both());  // compile error
}
```

You cannot write bounds in the declaration of a struct. Write them in `impl`.

## Supertraits

If you write `trait Part: Name`, the types that implement `Part` must also implement `Name`. In `Part`, and wherever there is the bound `T: Part`, you can also use the functions of `Name`.

```rust
trait Name { fn name(&self) -> string; }
trait Part: Name {
    fn price(&self) -> i32;
    fn label(&self) -> string { self.name() + ": " + self.price().to_string() }
}
struct Bolt {}
impl Name for Bolt { fn name(&self) -> string { "bolt" } }
impl Part for Bolt { fn price(&self) -> i32 { 10 } }

fn describe<T: Part>(part: &T) -> string { part.name() + " / " + part.label() }
fn main() {
    println!(describe(&Bolt {}));  // bolt / bolt: 10
}
```

## Associated types

If you write `type Name;` in a trait, each `impl` can use a different type. Write `type Name = Type;` in `impl`. Such a type is called an associated type.

```rust
trait Parse {
    type Output;
    // In the trait and `impl`, write `Self::Name`
    fn parse(&self) -> Self::Output;
}
struct Number { text: string }
impl Parse for Number {
    type Output = i32;
    fn parse(&self) -> i32 { self.text.len() }
}
struct Flag { text: string }
impl Parse for Flag {
    type Output = bool;
    fn parse(&self) -> bool { self.text == "on" }
}
fn main() {
    println!(Number { text: "abc" }.parse());  // 3
    println!(Flag { text: "on" }.parse());  // True
}
```

For a type parameter `P` with the bound `P: Parse`, the associated type is written as `P::Output`. In `where`, you can also write bounds for `P::Output`. To restrict the associated type to a specific type, write `P: Parse<Output = i32>`. A function of the trait `Parse` with `where Self: Parse<Output = i32>` can be used only for the types whose `Output` is `i32`.

```rust
trait Parse {
    type Output;
    fn parse(&self) -> Self::Output;
}
struct Flag { text: string }
impl Parse for Flag {
    type Output = bool;
    fn parse(&self) -> bool { self.text == "on" }
}

fn first<P: Parse>(items: &[P]) -> P::Output { items[0].parse() }
fn show<P: Parse>(item: P) where P::Output: Display {
    println!("[{item.parse()}]");
}
fn double<P: Parse<Output = i32>>(item: P) -> i32 { item.parse() * 2 }

fn main() {
    let mut flags = Vec::new();
    flags.push(Flag { text: "on" });
    println!(first(&flags));  // True
    show(Flag { text: "off" });  // [False]
    double(Flag { text: "on" });  // compile error
}
```

A trait also has the associated types of its [supertraits](#supertraits). They are specified only in the `impl` of the supertrait.

```rust
trait Playlist: Iterator {
    fn title(&self) -> string;
    fn play_next(&mut self) -> Option<Self::Item> {
        println!("playing {self.title()}");
        self.next()
    }
}
struct Countdown { n: i32 }
impl Iterator for Countdown {
    type Item = i32;
    fn next(&mut self) -> Option<i32> {
        if self.n == 0 { return None; }
        self.n -= 1;
        Some(self.n + 1)
    }
}
impl Playlist for Countdown {
    fn title(&self) -> string { "countdown" }
}

fn total<P: Playlist<Item = i32>>(list: P) -> i32 { list.sum() }
fn main() {
    println!(Countdown { n: 3 }.play_next().unwrap());
    println!(total(Countdown { n: 3 }));
}
```

```text
playing countdown
3
6
```

`&mut T` references cannot be used as associated types.

[Iterators](iterator.md) are a trait that uses an associated type.

## Type parameters

Traits can also have type parameters. One type can implement such a trait many times, with different type arguments. The types of the arguments and the result decide which one is called.

```rust
trait Convert<T> { fn convert(value: T) -> Self; }

struct Celsius { degree: f64 }
impl Convert<f64> for Celsius {
    fn convert(value: f64) -> Celsius { Celsius { degree: value } }
}
impl Convert<i32> for Celsius {
    fn convert(value: i32) -> Celsius { Celsius { degree: value as f64 } }
}

// The type arguments are also written in bounds
fn double<T: Convert<i32>>(value: i32) -> T { T::convert(value * 2) }

fn main() {
    println!(Celsius::convert(36.5).degree);  // 36.5
    let temperature: Celsius = double(10);
    println!(temperature.degree);  // 20
    Celsius::convert("36.5");  // compile error
}
```

If the arguments and the result do not decide it, write the type arguments after the name of the trait, as in `Convert::<i32>::convert(1)`.

To omit a type argument, write its default type in the declaration, as in `trait Merge<T = Self>`. The [traits of the operators](standard-trait.md#calculating-with-different-types) use this.

Use an [associated type](#associated-types) if there is only one possible type for each type that implements the trait, and a type parameter if there can be several.

## `dyn` types

A value of the type `dyn Shape` can be a value of any type that implements `Shape`. Its original type is decided when the program runs, so you can put values of different types in one `Vec`, or return one of several types from a function.

```rust
trait Shape {
    fn area(&self) -> f64;
}
struct Square { size: f64 }
impl Shape for Square {
    fn area(&self) -> f64 { self.size * self.size }
}
struct Rect { width: f64, height: f64 }
impl Shape for Rect {
    fn area(&self) -> f64 { self.width * self.height }
}

fn create(width: f64, height: f64) -> dyn Shape {
    if width == height { Square { size: width } } else { Rect { width, height } }
}
fn total(shapes: &[dyn Shape]) -> f64 {
    let mut total = 0.0;
    for shape in shapes { total += shape.area(); }
    total
}
fn main() {
    let mut shapes: Vec<dyn Shape> = Vec::new();
    shapes.push(Square { size: 3.0 });
    shapes.push(create(2.0, 4.0));
    println!(total(&shapes));  // 17
}
```

A value is converted automatically where a `dyn Shape` is expected, such as arguments, results, fields, and variables with a type. In other places, write `as`, as in `square as dyn Shape`. A reference is also converted, from `&Square` to `&dyn Shape`. The values that are already in another value are not converted, so a `Vec<Square>` cannot be used as a `Vec<dyn Shape>`.

`dyn Shape` [owns](ownership.md) the value, in the same way as `Square`. The value is moved with it, and dropped with it. It is stored on the heap, so `Box` is not needed.

You can use the functions of the trait and its [supertraits](#supertraits). `dyn Shape` implements these traits, so it can also be passed to functions with the bound `T: Shape`, and converted to the `dyn` type of a supertrait. It cannot be converted back to the original type. To do something different for each type, add a function to the trait, or use an [enum](data-types.md#enum-types).

If the trait has type parameters or associated types, write all of them, as in `dyn Iterator<Item = i32>`.

```rust
fn numbers(only_even: bool) -> dyn Iterator<Item = i32> {
    if only_even { (1..<=6).filter(|n| *n % 2 == 0) } else { 1..<=6 }
}
fn main() {
    println!(numbers(true).sum());  // 12
    println!(numbers(false).sum());  // 21
}
```

If the type is known where the function is called, use a [type parameter](#trait-bounds) instead, as in `fn print_area<T: Shape>(shape: &T)`. It is faster, and can be used with every trait.

`dyn` types have the following restrictions.

- Every function of the trait and its supertraits must receive `self`. It cannot have type parameters, and cannot use `Self` in the types of the other parameters and the result. For example, `dyn Clone` and `dyn Eq` cannot be used
- A `dyn` value that contains a [reference](ownership.md#storing-references) cannot be used after the function that created it ends, in the same way as a [closure](closure.md#capturing-variables). It can be returned if the type shows that there is a reference, as in `dyn Iterator<Item = &User>`
- To use the value on another [thread](../std/thread.html), or to put it in a `Mutex` or a channel, write the type as `dyn Shape + Send`. Only the values that can be used on other threads can be converted to it
- You cannot use a variable of a `dyn` type in a closure, because the value may call [`drop`](ownership.md#dropping-values). Use a reference to it
- A `&mut Square` cannot be converted to `&mut dyn Shape`, because another type of value could be assigned to it. Put the value in a variable of type `dyn Shape` first

```rust
trait Name { fn name(&self) -> string; }
struct User { name: string }
impl Name for User { fn name(&self) -> string { self.name } }
struct Label { user: &User }
impl Name for Label { fn name(&self) -> string { "user " + self.user.name } }

fn label(user: &User) -> dyn Name { Label { user } }  // compile error

fn main() {
    let user = User { name: "Taro" };
    let label: dyn Name = Label { user: &user };
    println!(label.name());
}
```

## Where traits can be used

The functions of a trait can be used where the trait is defined, or where it is imported with [`use`](module.md). If it is written as a bound, you do not have to import it.

```rust
mod shape {
    pub trait Corners { fn corners(&self) -> i32; }
    pub struct Square {}
    impl Corners for Square { fn corners(&self) -> i32 { 4 } }
}
mod other {
    pub fn f() -> i32 { crate::shape::Square {}.corners() }  // compile error
}
use shape::Corners;

fn main() {
    println!(shape::Square {}.corners());  // 4
}
```

## Functions with the same name

The methods written in the `impl` of a struct and so on, and the methods that types such as `string` already have, take precedence over the functions of traits. However, methods that cannot be used because they are not `pub` are skipped. To call the function of a trait, write `Trait::function`. This also applies if several traits have functions with the same name.

```rust
trait Length { fn len(&self) -> i32; }
impl Length for string { fn len(&self) -> i32 { 100 } }

trait A { fn f(&self) -> string { "A" } }
trait B { fn f(&self) -> string { "B" } }
impl A for i32 {}
impl B for i32 {}

fn main() {
    println!("abc".len());  // 3
    println!(Length::len(&"abc"));  // 100
    println!(B::f(&1));  // B
    println!(1.f());  // compile error
}
```

For a function that does not receive `self`, call it in a function whose type parameter has the bound of the trait.

```rust
trait A { fn name() -> string; }
trait B { fn name() -> string; }
impl A for i32 { fn name() -> string { "A" } }
impl B for i32 { fn name() -> string { "B" } }

fn name_of<T: A>() -> string { T::name() }

fn main() {
    println!(name_of::<i32>());  // A
    println!(i32::name());  // compile error
}
```

## Not supported yet

- Bounds of the type parameters of a trait, such as `trait Convert<T: Display>`. Write them on the functions that need them, as in `where T: Display`
- Bounds and defaults of associated types, such as `type Item: Display;`
- Supertraits that have associated types with the same name, and functions with type parameters in a trait that has the associated types of its supertraits
- The notation `<T as Trait>::Item`

## Relation to .NET

A trait becomes a .NET interface with `static` functions. An `impl` becomes a struct without values that implements the interface. When a function with the bound `T: Shape` is called, the compiler passes the struct of the `impl` it chose as a type argument. The function to call is determined before the program runs.

A type such as `dyn Shape` becomes an abstract class with the functions of the trait. When a value is converted to it, the value is put in an object of a class that inherits from it, and calls the functions of the `impl`.
