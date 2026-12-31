# Iterators

Something that values can be taken out of one by one is called an iterator. An iterator is a value of a type that implements the [trait](trait.md) `Iterator`. You can loop over it with [`for`](control.md#for), or convert it with methods such as `map` and `collect`.

```rust
fn main() {
    // Square the even numbers from 0 to 9, and put them in a `Vec`
    let squares = (0..<10).filter(|x| *x % 2 == 0).map(|x| x * x).collect();
    println!(squares.len()); // 5
    println!(squares[4]); // 64
    println!(squares.iter().sum()); // 120
}
```

## Ranges

`a..<b` and `a..<=b` are iterators. You can not only write them directly in `for`, but also store them in variables and pass them to functions. They work with integers and characters.

```rust
use std::ops::Range;

fn sum(range: Range<i32>) -> i32 {
    let mut total = 0;
    for x in range { total += x; }
    total
}
fn main() {
    let range = 1..<4;
    println!("{} {}", range.start, range.end); // 1 4
    println!(sum(range.clone())); // 6
    println!(sum(range)); // 6
    println!(sum(range)); // compile error
}
```

- `a..<b` is of type `Range<T>`, and `a..<=b` is of type `RangeInclusive<T>`. Both are in [`std::ops`](../std/ops.html).
- Ranges are not `Copy`, so passing them [moves](ownership.md) them. To use the same range twice, copy it with `clone()`.
- `a..`, `..<b` and `..<=b` can only be used in [patterns](pattern.md) and [slices](data-types.md#slices).

## Arrays and Vec

Use the following methods to create an iterator from an array or a `Vec`. [Slices](data-types.md#slices) also have them, except for `into_iter`.

| Notation        | Values                                             | `v`                    |
| :-------------- | :------------------------------------------------- | :--------------------- |
| `v.iter()`      | Copies of the elements, or references to them      | Can be used afterwards |
| `v.chunks(n)`   | Slices of `n` elements each. The last may be fewer | Can be used afterwards |
| `v.windows(n)`  | Slices of every `n` elements in a row              | Can be used afterwards |
| `v.into_iter()` | The elements                                       | Moved                  |

`v.iter()` copies the elements if their type is [`Copy`](standard-trait.md#copy), such as numbers and `string`, so there is no need to write `*`. For the other types, it returns [references](ownership.md#references) to them. You cannot change `v` while the iterator is [in use](ownership.md#rules-for-borrowing).

```rust
struct Name { text: string }

fn main() {
    let mut scores = Vec::new();
    scores.push(70);
    scores.push(95);
    scores.push(80);
    println!(scores.iter().max().unwrap()); // 95
    println!(scores.iter().map(|x| x + 1).sum()); // 248
    println!(scores.len()); // 3

    let mut names = Vec::new();
    names.push(Name { text: "Taro" });
    names.push(Name { text: "Hanako" });
    println!(names.iter().find(|name| name.text.len() > 4).unwrap().text); // Hanako
    println!(names.into_iter().map(|name| name.text.len()).sum()); // 10
}
```

In a generic function, `v.iter()` returns references unless the type of the elements has the bound `T: Copy`. The other methods that find elements, such as `v.get(0)` and `v.first()`, also return copies or references by the same rule.

## Methods

The following methods return another iterator. They do not calculate anything until the values are taken out, so a statement that does not use the iterator, such as `v.iter().map(f);`, is a compile error.

| Method             | Values                                                                                                   |
| :----------------- | :------------------------------------------------------------------------------------------------------- |
| `it.map(f)`        | Each value converted with `f`                                                                            |
| `it.filter(f)`     | The values for which `f` returns `true`. A reference to the value is passed to `f`                       |
| `it.filter_map(f)` | The values in the `Some` that `f` returns. The values for which it returns `None` are removed            |
| `it.flat_map(f)`   | The values of all iterators that `f` returns, one after another                                          |
| `it.take(n)`       | The first `n` values                                                                                     |
| `it.take_while(f)` | The values before the first one for which `f` returns `false`. A reference to the value is passed to `f` |
| `it.skip(n)`       | The values after the first `n` ones                                                                      |
| `it.skip_while(f)` | The values from the first one for which `f` returns `false`. A reference to the value is passed to `f`   |
| `it.step_by(n)`    | Every `n`-th value, starting from the first one. It `panic!`s if `n` is `0` or less                      |
| `it.chain(other)`  | The values of `it`, followed by the values of `other`                                                    |
| `it.zip(other)`    | Tuples of the values of `it` and `other`, such as `(1, 'a')`. It ends when either of them ends           |
| `it.enumerate()`   | Tuples of the number of the value, starting from `0`, and the value                                      |
| `it.rev()`         | The values in the reverse order. It can only be used with ranges, `v.iter()` and `v.into_iter()`         |

The following methods take the values out, and calculate the result.

| Method                                 | Returns                                                                                                                                      |
| :------------------------------------- | :------------------------------------------------------------------------------------------------------------------------------------------- |
| `it.collect()`                         | A `Vec` that contains all values                                                                                                             |
| `it.count()`                           | The number of values                                                                                                                         |
| `it.sum()`                             | The sum of all values. The type of the values must implement [`Add`](standard-trait.md#operators) and [`Default`](standard-trait.md#default) |
| `it.min()`, `it.max()`                 | The smallest and the largest value, as an [`Option`](option-result.md)                                                                       |
| `it.min_by_key(f)`, `it.max_by_key(f)` | The value for which `f` returns the smallest or the largest result, as an `Option`. A reference to the value is passed to `f`                |
| `it.partition(f)`                      | A tuple of two `Vec`s: the values for which `f` returns `true`, and the others. A reference to the value is passed to `f`                    |
| `it.fold(init, f)`                     | The result of starting from `init`, and repeating `result = f(result, value)`                                                                |
| `it.any(f)`, `it.all(f)`               | Whether `f` returns `true` for any value, or for all values                                                                                  |
| `it.find(f)`                           | The first value for which `f` returns `true`, as an `Option`. A reference to the value is passed to `f`                                      |
| `it.position(f)`                       | The number of the first value for which `f` returns `true`, starting from `0`, as an `Option`                                                |

```rust
fn show<I: Iterator<Item = i32>>(items: I) {
    println!(items.fold("", |text, x| text + x.to_string() + " "));
}
fn main() {
    show((0..<10).skip(7)); // 7 8 9
    show((0..<10).step_by(4)); // 0 4 8
    show((0..<3).chain(7..<9)); // 0 1 2 7 8
    show((0..<3).rev()); // 2 1 0
    show((1..<100).map(|x| x * x).take_while(|x| *x < 20)); // 1 4 9 16

    for (i, c) in ('a'..<='c').enumerate() { println!("{i} {c}"); } // 0 a 1 b 2 c
    println!((1..<=3).zip(4..<=6).map(|(a, b)| a * b).sum()); // 32

    println!((1..<=5).any(|x| x == 3)); // True
    println!((1..<=5).find(|x| *x * *x > 10).unwrap()); // 4
    println!((1..<1).max().is_none()); // True

    let words = Vec::from(["3", "apple", "14"]);
    println!(words.iter().max_by_key(|word| word.len()).unwrap()); // apple
    println!(words.iter().filter_map(|word| word.parse::<i32>().ok()).sum()); // 17
}
```

## Creating iterators with unfold

[`std::iter::unfold`](../std/iter.html#unfold) creates an iterator from the first state and a function. The function receives the current state, and returns a tuple of the next value and the next state as `Some`, or `None` to end.

```rust
use std::iter::unfold;

fn countdown(from: i32) -> dyn Iterator<Item = i32> {
    unfold(from, |n| if n > 0 { Some((n, n - 1)) } else { None })
}

fn main() {
    for n in countdown(3) { println!(n); } // 3 2 1

    let powers = unfold(1, |n| Some((n, n * 2))); // never ends
    println!(powers.take_while(|n| *n < 1000).count()); // 10
}
```

The function is called only when a value is taken out, so you can also use it for values that take time to get, such as the pages of a website. Use a tuple if there are two or more states.

## Defining your own iterator

You can also implement `Iterator` for your own type, for example to add other methods to it.

To implement `Iterator`, write the function `next`. It returns the next value as `Some`, and `None` when there are no more values. Write the type of the values as `type Item = Type;`. The methods above can then be used without writing them.

```rust
struct Fibonacci { a: i32, b: i32 }

impl Iterator for Fibonacci {
    type Item = i32;

    fn next(&mut self) -> Option<i32> {
        let value = self.a;
        self.a = self.b;
        self.b += value;
        Some(value)
    }
}

fn main() {
    for x in (Fibonacci { a: 0, b: 1 }) {
        if x > 10 { break; }
        println!(x); // 0 1 1 2 3 5 8
    }
    println!((Fibonacci { a: 0, b: 1 }).take(10).sum()); // 88
}
```

- To write the value of a struct directly after `in` of `for`, enclose it in `( )`.
- An iterator can return the [references](ownership.md#storing-references) stored in it, as in `type Item = &T;`, but not references to the iterator itself.
- You cannot override the methods other than `next` in `impl`.

`for` moves the iterator. To take some values out and use the rest later, call `next` with `while let`.

```rust
fn main() {
    let mut range = 0..<5;
    while let Some(x) = range.next() {
        if x == 2 { break; }
    }
    println!(range.count()); // 2
}
```

## Using your own types in for

If a type has the method `iter`, you can write a reference to its value after `in` of [`for`](control.md#for). `for card in &deck` is the same as `for card in deck.iter()`.

```rust
use std::slice::Iter;

struct Card { name: string }
struct Deck { cards: Vec<Card> }

impl Deck {
    fn iter(&self) -> Iter<Card> { self.cards.iter() }
}

fn main() {
    let deck = Deck { cards: Vec::from([Card { name: "A" }, Card { name: "K" }]) };
    for card in &deck {
        println!(card.name); // A K
    }
}
```

- `iter` receives only `&self`, and returns an iterator. You do not need to implement a trait.
- Without `&`, `for card in deck` is the same as `for card in deck.into_iter()`. The method `into_iter(self)` can move the elements out of the value.
- `iter()` of a `Vec` returns `Iter<T>` in [`std::slice`](../std/slice.html), or `IntoIter<T>` in [`std::vec`](../std/vec.html) if the elements are `Copy`.

## Receiving iterators in functions

To write a function that receives any iterator, add the [bound](trait.md#trait-bounds) `I: Iterator`. The type of the values is `I::Item`.

```rust
// An iterator whose values can be shown
fn print_all<I: Iterator>(items: I) where I::Item: Display {
    for item in items { println!(item); }
}
// An iterator of `i32` values
fn average<I: Iterator<Item = i32>>(items: I) -> f64 {
    let mut total = 0;
    let mut count = 0;
    for item in items {
        total += item;
        count += 1;
    }
    total as f64 / count as f64
}
fn main() {
    print_all('a'..<='c'); // a b c
    println!(average(1..<=4)); // 2.5
    average("a".chars().into_iter()); // compile error
}
```

> `Iterator` and `IEnumerable<T>` of .NET are different things. You cannot pass a value that implements `Iterator` to a .NET method that receives an `IEnumerable<T>`. Convert it to a `Vec` with `collect()` first.
