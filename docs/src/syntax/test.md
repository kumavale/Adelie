# Tests

The functions with `#[test]` check that the program works as expected. `adelie test` runs all of them.

```rust
fn absolute(n: i32) -> i32 { if n < 0 { -n } else { n } }

fn main() { println!(absolute(-3)); } // 3

#[test]
fn negative() { assert_eq!(absolute(-3), 3); }

#[test]
fn zero() { assert_eq!(absolute(0), 0); }
```

```
$ adelie test main.ad
 Compiling 'main.ad'
test negative ... ok
test zero ... ok

2 passed; 0 failed
```

A test fails if it `panic!`s, for example in [`assert_eq!`](../std/builtin.html#assert_eq), throws an exception, or returns `Err`. What it printed is shown only if it fails. If any of the tests fails, the exit code of `adelie test` is not 0.

To run only some of the tests, write a part of their names after the file.

```
$ adelie test main.ad zero
```

The tests are not a part of the program: `adelie build`, `adelie run` and `adelie check` ignore them.

## Items used only in tests

`#[test]` can also be written for a module. Everything in it exists only in `adelie test`, so you can write the functions, the types and the `use`s that only the tests need.

```rust
fn absolute(n: i32) -> i32 { if n < 0 { -n } else { n } }

fn main() { println!(absolute(-3)); } // 3

#[test]
mod tests {
    use super::absolute;

    fn check(numbers: &[i32]) {
        for n in numbers.iter() { assert!(absolute(n) >= 0); }
    }

    #[test]
    fn small() { check(&[-1, 0, 1]); }

    #[test]
    fn large() { check(&[-1000000, 1000000]); }
}
```

The names of these tests are `tests::small` and `tests::large`. Tests can also be written in the [other files](module.md#splitting-files) of the program, or in a file of their own with `#[test] mod tests;`.

## Tests that panic

To check that something panics, write a part of the message. The test fails if it does not panic, or panics with another message.

```rust
fn half(n: i32) -> i32 {
    assert!(n % 2 == 0);
    n / 2
}

fn main() { println!(half(4)); } // 2

#[test(panics = "n % 2 == 0")]
fn odd() { half(3); }
```

## How the tests run

- Each test runs in its own process. Even if a test panics or exits, the others are not affected.
- Several tests run at the same time, so they must not write to the same file.
- They run in the directory where you ran `adelie test`, and nothing can be read from the standard input.
- `main` is not called, and can be omitted. You can test a file that contains only functions.
