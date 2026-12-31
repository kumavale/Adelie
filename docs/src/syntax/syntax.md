# Syntax

The syntax of Adelie is based on Rust. The whole syntax is written in [Grammar](grammar.md). The main differences from Rust are as follows.

- [References](ownership.md#rules-for-borrowing) are checked in the same way as Rust, but there is no syntax for lifetimes such as `'a`. What the result of a function refers to is [decided from the types](ownership.md#storing-references) of the parameters and the result.
- `&T` references can be stored in structs and so on, but `&mut T` references can only be used as variables, parameters and results.
- Arguments can have [names](function.md#named-arguments), as in `area(width: 3, height: 5)`, and parameters can have [default values](function.md#default-values).
- Not only variables but also [expressions](../std/builtin.html#formatting) can be written in `{}` of `println!` and so on, as in `println!("{user.name}: {user.age + 1}")`.
- Structs and enums can [contain themselves](data-types.md#enum-types) without `Box`, as in `enum List { Node(i32, List), End }`.
- The names of the fields can be omitted only if the struct [has exactly one field](struct.md#structs-with-one-field), as in `struct Meters(f64);`. Operators such as `+` can be derived for it. A struct without fields is written as `struct Marker {}`.
- [`dyn Shape`](trait.md#dyn-types) owns the value, like the other types, so `Box` is not needed. Values are converted to it automatically.
- [Ranges](control.md#for) always show whether they include the end: `0..<5` does not include `5`, and `0..<=5` does. `0..5` and `0..=5` are errors.
- Integer calculations do not `panic!` when they overflow. Use [`checked_add`](data-types.md#integer-types) and so on where it can happen.
- An index that is out of range and a division by `0` throw an [exception](dotnet-library.md#exceptions) instead of `panic!`. `std::exception::catch` receives it as a `Result`, so the program can continue.
- The only traits for comparison are [`Eq` and `Ord`](standard-trait.md#eq-and-ord). There are no `PartialEq` and `PartialOrd`.
- The result of an [operator](standard-trait.md#operators) such as `+` always has the same type as the left operand. The traits do not have `Output`, and there are no traits for `+=`, which uses the same `Add` as `+`. `&`, `|` and `^` cannot be used with `bool`.
- Several values can be written in `[ ]`, as in `grid[x, y]`. They are passed to [`Index`](standard-trait.md#indexing) as a tuple.
- In [patterns](pattern.md), names that start with an uppercase letter are variants of enums or constants, and names that start with a lowercase letter are variables. A pattern that is never used is an error.
- [`[a, .., b]`](pattern.md#arrays-and-vec) matches not only an array but also a `Vec`. `[a, rest @ ..]` can only be used when you match a reference, and the type of `rest` is a [slice](data-types.md#slices).
- [Slices](data-types.md#slices) are written with the same ranges, as in `&v[1..<3]` and `&v[1..]`. They cannot be changed, so there is no `&mut [T]`. If the branches of `if` and so on are `&Vec<T>` and `&[T; N]`, the result is `&[T]`.
- There is no `str`. `s[1..<3]` creates a new `string` that is a part of the string `s`, so it is written without `&`.
- [`?`](option-result.md#converting-errors) converts the error with `From`, which can be derived for enums. Every error can also be converted to `string`, which is used instead of `Box<dyn Error>`. There is no `Into`.
- A `Result` that is not used is an error, not a warning. To ignore a failure, call [`ignore`](option-result.md#results-that-are-not-used). There is no `#[must_use]`.
- After `in` of [`for`](control.md#for), you can write ranges, arrays, `Vec`, the [other collections](data-types.md#other-collections), types that implement [`Iterator`](iterator.md), and .NET collections. There is no `IntoIterator`: for the other types, `for x in &value` [calls the method `iter`](iterator.md#using-your-own-types-in-for), and `for x in value` calls `into_iter`.
- [`v.iter()`](iterator.md#arrays-and-vec), `v.get(0)` and so on copy the elements if their type is `Copy`. For the other types, they return references, as in Rust.
- [`HashMap`](../std/collections.html#hashmap) keeps the order in which the keys were added. Use `get_or_insert` instead of `entry`.
- [`Command`](../std/process.html#command) returns `Err` if the exit code of the program is not 0, so `?` also handles the failure of the program.
- Paths are `string`s, which are handled with [`std::path`](../std/path.html). There is no `Path` or `PathBuf`.
- A program can implement the traits of a library for the types of another library. In a [library](../getting-started/libraries.md#implementing-traits), one of them must be defined in the library itself.
- [Constants](variable.md#constants) must have names in uppercase, and cannot call functions. A constant that contains an array and so on cannot be changed even through `&mut`. There is no `static`.
- There is no `<S as A>::name()`. If several traits have functions with the same name, write `A::show(&value)`, or [a function with a type parameter](trait.md#functions-with-the-same-name).
- `impl` cannot be written for [type aliases](data-types.md#type-aliases).
- [`#[test]`](test.md) can also be written for a module, instead of `#[cfg(test)]`. `#[test(panics = "..")]` is used instead of `#[should_panic]`.
- There are no labeled blocks. Use `loop` with [`break 'name value;`](control.md#while-and-loop) instead.
- There are no byte strings such as `b"abc"`. `b'a'` can be used.
- [Arrays](data-types.md#array-type) are moved even if their elements are `Copy`.
- [`as`](dotnet-library.md#converting-types) is only for the conversions that always succeed. `std::any::downcast` converts a .NET object to its actual type. There is no `dyn Any`.
- [.NET objects](dotnet-library.md#creating-objects) are created with `Type(..)` or `Type { .. }`, where the type is called like a function. They have no function `new`.
- The memory is managed by the garbage collector of .NET.
- Expressions, blocks, types and so on can be nested up to 500 levels deep. This includes the number of chained operators, as in `a + b + c`.
- A function can have up to 1000 parameters, and a variant of an enum can have up to 1000 fields.
- The [bounds](trait.md#trait-bounds) of `impl`s can be nested up to 128 levels deep. For example, if `Vec<T>: Show` requires `T: Show`, `Vec<Vec<i32>>: Show` has two levels.
- A name can have up to 255 characters.

The following syntax is not supported yet.

- Type parameters for the length of an array
- Some features of [traits](trait.md#not-supported-yet), such as the bounds of associated types
- `const` in traits, and in an `impl` with type parameters, such as `impl<T> Stack<T>`

