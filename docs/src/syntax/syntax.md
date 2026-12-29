# Syntax

The syntax of Adelie is based on Rust. The main differences from Rust are as follows.

- [References](ownership.md#rules-for-borrowing) are checked in the same way as Rust, but there is no syntax for lifetimes such as `'a`. A reference that a function returns is treated as if it refers to all of its arguments.
- Integer calculations do not `panic!` when they overflow.
- The only traits for comparison are [`Eq` and `Ord`](standard-trait.md#eq-and-ord). There are no `PartialEq` and `PartialOrd`.
- [Operators](standard-trait.md#operators) such as `+` can only calculate with two values of the same type. There are no traits for `+=`, which uses the same `Add` as `+`.
- In [patterns](pattern.md), names that start with an uppercase letter are variants of enums or constants, and names that start with a lowercase letter are variables. A pattern that is never used is an error.
- [`?`](option-result.md#the--operator) does not convert the type of the error. Use `map_err` to convert it if the types are different.
- References cannot be used as type arguments, as in `Option<&T>`.
- After `in` of [`for`](control.md#for), you can write ranges, arrays, `Vec`, the [other collections](data-types.md#other-collections), types that implement [`Iterator`](iterator.md), and .NET collections. There is no `IntoIterator`.
- An [`Iterator`](iterator.md) cannot return references. `v.iter()` copies the elements.
- [`HashMap`](../std/collections.html#hashmap) keeps the order in which the keys were added. Use `get_or_insert` instead of `entry`.
- [Constants](variable.md#constants) must have names in uppercase, and cannot call functions. A constant that contains an array and so on cannot be changed even through `&mut`. There is no `static`.
- [Type aliases](data-types.md#type-aliases) cannot be declared in functions, and `impl` cannot be written for them.
- There are no labeled blocks. Use `loop` with [`break 'name value;`](control.md#while-and-loop) instead.
- There are no byte strings such as `b"abc"`. `b'a'` can be used.
- [Arrays](data-types.md#array-type) are moved even if their elements are `Copy`.
- The memory is managed by the garbage collector of .NET.
- Expressions, blocks, types and so on can be nested up to 500 levels deep. This includes the number of chained operators, as in `a + b + c`.
- A function can have up to 1000 parameters, and a variant of an enum can have up to 1000 fields.
- The [bounds](trait.md#trait-bounds) of `impl`s can be nested up to 128 levels deep. For example, if `Vec<T>: Show` requires `T: Show`, `Vec<Vec<i32>>: Show` has two levels.
- A name can have up to 255 characters.

The following syntax is not supported yet.

- Tuple structs such as `struct Point(i32, i32);`
- Slices such as `&[T]`, patterns for arrays, and type parameters for the length of an array
- Returning a `Result` from `main`
- Some features of [traits](trait.md#not-supported-yet), such as `dyn` and traits with type parameters
- `const` in traits, and in the `impl` of a type with type parameters

