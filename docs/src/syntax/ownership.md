# Ownership and references

## Moving values

When you assign the value of a struct or a `Vec` to another variable, or pass it to a function, the value is **moved**. The variable cannot be used after the move.

```rust
fn main() {
    let mut a = Vec::new();
    a.push(1);
    let b = a;
    println!(b.len());  // 1
    println!(a.len());  // compile error
}
```

```rust
fn main() {
    let numbers: Vec<i32> = Vec::new();
    consume(numbers);
    consume(numbers);  // compile error
}
fn consume(numbers: Vec<i32>) {}
```

A value is also moved in the following cases.

- Calling a method that receives [`self`](struct.md#methods) without `&`
- Calculating with an [operator](standard-trait.md#operators) such as `+`
- Taking a value out into a variable with [`match` or `if let`](pattern.md#moving-values)
- Taking a value out with [`?`](option-result.md#the--operator)
- [Converting](dotnet-library.md#converting-types) a value to `Object` and so on with `as`

Comparing values with `==` and so on, or passing them to built-in functions such as `println!`, does not move them. `let _ = a;` does not move `a` either, because `_` does not receive the value.

To keep the original value, pass a copy created with [`clone()`](standard-trait.md#clone).

```rust
fn main() {
    let mut a = Vec::new();
    a.push(1);
    let mut b = a.clone();
    b.push(2);
    println!(a.len());  // 1
    println!(b.len());  // 2
}
```

A `mut` variable can be used again after assigning a new value to it.

```rust
fn main() {
    let mut a = Vec::new();
    a.push(1);
    let b = a;
    a = Vec::new();
    println!(a.len());  // 0
    println!(b.len());  // 1
}
```

## Types that are copied

The values of the following types are copied instead of moved. The original variable can still be used.

- Integer types, floating-point types, the boolean type, the character type and the unit type
- `string`
- [Tuples](data-types.md#tuple-types) whose values are all copied
- Function types
- `&T`
- The types of .NET libraries, except for the classes that must be [disposed of](dotnet-library.md#disposing-of-objects), such as files. For classes, both variables refer to the same object

The values of the following types are moved.

- Arrays, `Vec<T>` and `Box<T>`
- Structs and enums that you define
- The type parameter `T` of [generics](generics.md), because it is not known which type it will be

The types that you define are copied if they implement [`Copy`](standard-trait.md#copy). Type parameters are copied if they have the bound `T: Copy`.

```rust
#[derive(Copy)]
struct Point { x: i32, y: i32 }
fn main() {
    let a = Point { x: 1, y: 2 };
    let mut b = a;
    b.x = 5;
    println!("{} {}", a.x, b.x);  // 1 5
}
```

## References

To pass a value to a function without moving it, use a reference. `&T` is the type of a reference, and `&a` is a reference to `a`.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(3);
    numbers.push(4);
    println!(sum(&numbers));  // 7
    println!(numbers.len());  // 2
}
fn sum(numbers: &Vec<i32>) -> i32 {
    let mut total = 0;
    for n in numbers {
        total += *n;
    }
    total
}
```

Add `*` to use the value that a reference refers to. You can omit `*` when you call a method, or use a field or an element.

If the type is not [copied](#types-that-are-copied), the value cannot be moved out of a reference, an array or a `Vec`. Use it through a reference, or take a copy created with `clone()`.

```rust
struct Counter { count: i32 }
fn main() {
    let counters = [Counter { count: 1 }, Counter { count: 2 }];
    let first = &counters[0];
    let second = counters[1];  // compile error
    println!(first.count);
}
```

To change the value, use a `&mut T` reference, which is created with `&mut a`. The variable `a` must be `mut`.

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let mut n = 1;
    let mut p = Point { x: 1, y: 2 };
    increment(&mut n);
    move_right(&mut p);
    println!(n);    // 2
    println!(p.x);  // 11
}
fn increment(n: &mut i32) { *n += 1; }
fn move_right(p: &mut Point) { p.x += 10; }
```

You cannot change a value through a `&T` reference. A `&mut T` reference can also be passed to a function that receives `&T`.

```rust
fn main() {
    let mut numbers = Vec::new();
    add(&numbers);
}
fn add(numbers: &Vec<i32>) {
    numbers.push(1);  // compile error
    println!(numbers.len());  // 0
}
```

## Rules for borrowing

Creating a reference is called **borrowing**. While a reference is in use, you cannot change the value it refers to in other ways. A reference is in use until the last place where it is used.

- While a `&T` reference is in use, you can read the value, but you cannot change or move it. You can create several `&T` references to the same value.
- While a `&mut T` reference is in use, you can only use the value through that reference.
- You cannot use a reference after the variable it refers to is gone.

```rust
fn main() {
    let mut numbers = Vec::new();
    numbers.push(1);
    let first = &numbers[0];
    numbers.push(2);  // compile error
    println!(*first);  // 1
    numbers.push(3);  // `first` is not used anymore
    println!(numbers.len());  // 2
}
```

```rust
fn main() {
    let mut a = 1;
    let mut b = 2;
    swap(&mut a, &mut b);
    swap(&mut a, &mut a);  // compile error
    println!("{} {}", a, b);  // 2 1
}
fn swap(a: &mut i32, b: &mut i32) {
    let old = *a;
    *a = *b;
    *b = old;
}
```

You can use references to different fields at the same time, such as `&mut p.x` and `&mut p.y`. The elements of an array or a `Vec` are not distinguished, so you cannot use `&mut v[0]` and `&mut v[1]` at the same time.

You cannot return a reference to a local variable. You can return a reference to a field and so on of a reference that was received as an argument.

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let mut p = Point { x: 1, y: 2 };
    *larger(&mut p) = 0;
    println!(p.y);  // 0
}
fn larger(p: &mut Point) -> &mut i32 {
    if p.x > p.y { &mut p.x } else { &mut p.y }
}
```

```rust
fn local() -> &i32 {
    let n = 1;
    &n  // compile error
}
```

## Storing references

`&T` references, including [slices](data-types.md#slices), can be stored in the fields of structs and enums, the elements of an array or a `Vec`, and so on. They can also be used as type arguments, as in `Option<&T>`, and in [closures](closure.md#capturing-variables). A value that contains references is treated in the same way as a reference: while it is in use, you cannot change or move the values that it refers to.

```rust
struct User { name: string, age: i32 }
struct Report { title: string, users: Vec<&User> }
impl Report {
    fn new(title: string, users: &[User], min: i32) -> Report {
        let mut found = Vec::new();
        for user in users {
            if user.age >= min { found.push(user); }
        }
        Report { title, users: found }
    }
    fn print(&self) {
        println!(self.title);
        for user in &self.users { println!("- {user.name}"); }
    }
}
fn main() {
    let mut users = Vec::from([User { name: "Taro", age: 17 }, User { name: "Hanako", age: 25 }]);
    let report = Report::new("Adults", &users, 18);
    users.clear();  // compile error
    report.print();
}
```

```text
Adults
- Hanako
```

There is no syntax for lifetimes such as `'a`. Which arguments the result of a function refers to is decided from the types of the parameters and the result. The result of the following function refers to `users`, but not to `name`, because a `&User` cannot be obtained from a `string`. If there are several arguments that it can be obtained from, the result is treated as if it refers to all of them.

```rust
struct User { name: string, age: i32 }
fn find(users: &[User], name: &string) -> Option<&User> {
    for user in users {
        if user.name == *name { return Some(user); }
    }
    None
}
fn main() {
    let users = Vec::from([User { name: "Taro", age: 20 }]);
    let found = {
        let name = "Taro";
        find(&users, &name)
    };
    println!(found.is_some());  // True
}
```

There are the following restrictions, so that a reference never refers to a value that no longer exists.

- `&mut T` references can only be used as variables, parameters and results. They cannot be stored in other values, or used as type arguments
- The values that contain references cannot be used on other [threads](../std/thread.html), and cannot be stored in `Mutex` and channels
- A closure that uses references cannot be used after the function that created it ends
- The result of a closure passed as `fn(&T) -> U` cannot refer to its parameter, because the declaration does not tell that `U` refers to it. The result of `fn(&T) -> &U` can
- When you implement a [trait](trait.md), the result can only refer to what the declaration in the trait tells. For example, `next` of [`Iterator`](iterator.md) cannot return references to the iterator itself
- References cannot be used as the type arguments of .NET types

## Dropping values

A value is **dropped** when it is not used anymore. If its type implements the [`Drop`](standard-trait.md#drop) trait, the `drop` method is called at that time, so that something that was opened is always closed. The objects of .NET libraries, such as files, are also [closed](dotnet-library.md#disposing-of-objects) at that time.

```rust
struct Door { name: string }
impl Drop for Door {
    fn drop(&mut self) { println!("close {self.name}"); }
}
fn main() {
    let front = Door { name: "front" };
    let back = Door { name: "back" };
    println!("open {} and {}", front.name, back.name);
}
```

```text
open front and back
close back
close front
```

Values are dropped at the following times.

- The value of a variable is dropped when its scope ends, starting from the last declared variable. This also happens when the scope is left with `return`, `break`, `continue` or [`?`](option-result.md#the--operator), or by an [exception](dotnet-library.md#exceptions)
- When you assign a new value to a variable, the old value is dropped
- A value that is not stored in a variable is dropped at the end of the statement
- A value that is removed from a `Vec` with `clear()` and so on is dropped immediately

If an exception is thrown while a value is dropped, the remaining values are still dropped. The first exception is the one that you receive.

When a value is moved, it is dropped where it was moved to, and not at the end of the scope of the original variable. The values in structs, enums, tuples, arrays, `Vec` and `Box` are dropped together with them.

To drop a value earlier, move it with the `drop` function. You cannot call the `drop` method directly.

```rust
struct Door { name: string }
impl Drop for Door {
    fn drop(&mut self) { println!("close {self.name}"); }
}
fn main() {
    let front = Door { name: "front" };
    let back = Door { name: "back" };
    drop(front);
    lock(back);
    println!("done");
}
fn lock(door: Door) { println!("lock {door.name}"); }
```

```text
close front
lock back
close back
done
```

There are restrictions on the values that call `drop`.

- You cannot move the fields out of a value whose type implements `Drop`. Use references, or [`std::mem::replace`](../std/mem.html#replace) to put another value there
- You cannot use the variables that contain them in [closures](closure.md#capturing-variables), or pass the values to [.NET libraries](dotnet-library.md), because it is not known when they are not used anymore

These restrictions do not apply to the values that are [closed automatically](dotnet-library.md#disposing-of-objects) without implementing `Drop`, such as files.

```rust
struct Log { lines: Vec<string> }
impl Drop for Log {
    fn drop(&mut self) { println!("{self.lines.len()} lines"); }
}
fn main() {
    let log = Log { lines: Vec::new() };
    let lines = log.lines;  // compile error
    println!("end of {log.lines.len()}");
}
```

The values are not dropped when the program ends with [`panic!`](../std/builtin.html#panic), `std::process::exit` or an exception that is not handled.
