# Control flow

## if expressions

`if` is an **expression** in Adelie, so it returns a value.  
The types of `if` and `else` must be the same, and the result can be bound to a variable.  
The condition must be of type `bool`.

```rust
fn main() {
    let num: i32 = 42;

    if num % 15 == 0 {
        println!("FizzBuzz");
    } else if num % 3 == 0 {
        println!("Fizz");
    } else if num % 5 == 0 {
        println!("Buzz");
    } else {
        println!(num);
    }
}
```

```rust
fn main() {
    let winner: bool = true;
    let score: i32 = if winner { 33 } else { 4 };

    assert_eq!(score, 33);
}
```

## match expressions

`match` chooses what to do depending on a value. It returns a value, like `if`.

```rust
fn main() {
    let day = 6;
    let name = match day {
        0 => "Sunday",
        6 => "Saturday",
        1..<=5 => "weekday",
        _ => panic!("invalid day"),
    };
    println!(name); // Saturday
}
```

It can also take out the values inside enums and structs. See [Pattern matching](pattern.md) for the details.

If you check only one pattern, you can also use `if let` and `while let`. See [if let and while let](pattern.md#if-let-and-while-let) for the details.

```rust
fn main() {
    let score = Some(80);
    if let Some(n) = score {
        println!(n); // 80
    }
}
```

## Loops

There are three kinds of loops: `for`, `while` and `loop`.

### for

`for` takes the values out of a range, a `Vec` and so on one by one, and repeats the body for each of them.

```rust
fn main() {
    for i in 0..<3 {
        println!(i); // 0 1 2
    }
    for c in 'a'..<='c' {
        println!(c); // a b c
    }

    let mut names = Vec::new();
    names.push("Taro");
    names.push("Hanako");
    for name in &names {
        println!(name.len()); // 4 6
    }
}
```

You can write the following values after `in`.

| Notation                 | Value of the variable                                                                                  |
| :----------------------- | :----------------------------------------------------------------------------------------------------- |
| `a..<b`                  | From `a` up to, but not including, `b`. If `a` is greater than or equal to `b`, the body never runs    |
| `a..<=b`                 | From `a` to `b`, including `b`                                                                         |
| [Iterators](iterator.md) | The values taken out of a type that implements `Iterator`                                              |
| `&v`, `&mut v`           | References to the elements of the array or the `Vec`                                                   |
| `v`                      | The elements of the array or the `Vec`. `v` is [moved](ownership.md), so it cannot be used afterwards  |
| `&map`, `map`            | The values of [`HashMap` and so on](data-types.md#other-collections), in the same way as `Vec`          |
| `&deck`, `deck`          | The values of the iterator that [`deck.iter()` or `deck.into_iter()`](iterator.md#using-your-own-types-in-for) returns |
| .NET collections         | The elements of a type that implements [`IEnumerable<T>`](dotnet-library.md#for), such as `Dictionary` |

- Both ends of a range are integers or characters. They are calculated only once, before the loop starts. A range can also be [stored in a variable](iterator.md#ranges).
- With `&mut v`, you can change the elements through the references.
- While looping with `for x in &v`, you cannot change `v`, for example with `v.push(..)`.
- To take the characters out of a string, write `for c in text.chars()`.

```rust
fn main() {
    let mut scores = Vec::new();
    for i in 1..<=3 {
        scores.push(i * 10);
    }
    for score in &mut scores {
        *score += 1;
    }
    for _ in &scores {
        scores.push(0); // compile error
    }
    println!(scores[0]); // 11

    let mut sum = 0;
    for score in scores {
        sum += score;
    }
    println!(sum); // 63
    println!(scores.len()); // compile error
}
```

You can also write a [pattern](pattern.md) between `for` and `in`. Only patterns that match all values can be used. If you do not use the value, write `_`.

```rust
struct Point { x: i32, y: i32 }
fn main() {
    let mut points = Vec::new();
    points.push(Point { x: 1, y: 2 });
    points.push(Point { x: 3, y: 4 });
    for Point { x, y } in &points {
        println!("{}, {}", x, y);
    }
    for _ in 0..<3 {
        print!("!");
    }
    println!(); // !!!
}
```

### while and loop

`while` repeats the body while the condition is `true`. `loop` repeats it until it is exited with `break`.

See [Pattern matching](pattern.md#if-let-and-while-let) for `while let`.

```rust
fn main() {
    let mut i = 3;
    while i > 0 {
        i -= 1;
    }
    println!(i); // 0

    let mut count = 0;
    loop {
        count += 1;
        if count == 10 {
            break;
        }
    }
    println!(count); // 10
}
```

### break and continue

`break` exits the loop. `continue` skips the rest of the body, and goes on to the next iteration. Both can be used in all loops.

```rust
fn main() {
    for i in 0..<10 {
        if i % 2 == 0 { continue; }
        if i > 5 { break; }
        println!(i); // 1 3 5
    }
}
```

In nested loops, they apply to the innermost one. To apply them to an outer loop, write a label such as `'name:` before the loop, and write `break 'name;` or `continue 'name;`.

```rust
fn main() {
    // The prime numbers less than 20
    'next: for n in 2..<20 {
        for i in 2..<n {
            if n % i == 0 { continue 'next; }
        }
        println!(n); // 2 3 5 7 11 13 17 19
    }
}
```

In `loop`, you can write a value after `break`. It becomes the value of the whole `loop`.

```rust
fn main() {
    let mut n = 27;
    let mut count = 0;
    let steps = loop {
        if n == 1 { break count; }
        n = if n % 2 == 0 { n / 2 } else { n * 3 + 1 };
        count += 1;
    };
    println!(steps); // 111
}
```

All of the `break`s of the same `loop` must return values of the same type. To return a value from an outer `loop`, write the label before the value: `break 'name value;`. `while` and `for` cannot return a value, because they may also end without `break`.

## Block expressions

A block enclosed in `{` and `}` is also an **expression**. If you omit the `;` of the last expression, its value becomes the value of the block.

```rust
fn main() {
    let area: i32 = {
        let width: i32 = 30;
        let height: i32 = 50;
        width * height
    };
    assert_eq!(area, 1500);
}
```

