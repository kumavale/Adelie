# Syntax

The syntax of Adelie is based on Rust. The main differences from Rust are as follows.

- A `&T` reference can also be used to change the value it refers to. There is no `&mut T` type.
- Integer calculations do not `panic!` when they overflow.
- The only traits for comparison are [`Eq` and `Ord`](standard-trait.md#eq-and-ord). There are no `PartialEq` and `PartialOrd`.
- [Operators](standard-trait.md#operators) such as `+` can only calculate with two values of the same type. There are no traits for `+=`, which uses the same `Add` as `+`.
- In [patterns](pattern.md), names that start with an uppercase letter are variants of enums, and names that start with a lowercase letter are variables. A pattern that is never used is an error.
- [`?`](option-result.md#the--operator) does not convert the type of the error. Use `map_err` to convert it if the types are different.
- References cannot be used as type arguments, as in `Option<&T>`.
- After `in` of [`for`](control.md#for), you can write ranges, `Vec`, types that implement [`Iterator`](iterator.md), and .NET collections. There is no `IntoIterator`.
- An [`Iterator`](iterator.md) cannot return references. `v.iter()` copies the elements.
- The memory is managed by the garbage collector of .NET.
- Expressions, blocks, types and so on can be nested up to 500 levels deep. This includes the number of chained operators, as in `a + b + c`.

The following syntax is not supported yet.

- Patterns in `let` and parameters, such as `let Point { x, y } = p;`
- Copying the remaining fields from another value, as in `Point { x: 1, ..p }`
- Combining `if let` with other conditions using `&&`
- Tuples such as `(i32, string)`. Only [`()`](data-types.md#unit-type) can be used
- Returning a `Result` from `main`
- `break` with a value
- Some features of [traits](trait.md#not-supported-yet), such as `dyn` and traits with type parameters
- `const` and `static`

