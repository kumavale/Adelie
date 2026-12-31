# Introduction

## What is Adelie?

Adelie is a statically typed language that is compatible with [.NET](https://dotnet.microsoft.com). It aims to combine the advantages of Rust and C#.
Rust is excellent in speed and safety, but developing GUI applications with it is difficult. C# has the rich libraries of .NET, but its programs tend to suffer from bugs such as runtime errors. Adelie combines the two: it checks more at compile time, and can use the existing C# libraries.  

The basic syntax is similar to Rust, so it is easy to write for Rustaceans[^1].

## Features

- Strong data types
- Variables that are immutable by default
- [Type inference](syntax/type-inference.md)
- [Closures](syntax/closure.md)
- [Modules](syntax/module.md)
- [Using .NET libraries](syntax/dotnet-library.md)
- [Generics](syntax/generics.md)
- [Traits](syntax/trait.md)
- [Ownership and references](syntax/ownership.md) that are checked at compile time
- [Cleaning up](syntax/standard-trait.md#drop) the values that are not used anymore, such as files
- [Pattern matching](syntax/pattern.md)
- [Handling missing values and errors](syntax/option-result.md)

## Comparison with the languages that influenced it

|                              | Adelie         | Rust           | C#             |
| :--------------------------- | :------------- | :------------- | :------------- |
| **Architecture**             | .NET           | Native         | .NET           |
| **Paradigm**                 | Multi-paradigm | Multi-paradigm | Multi-paradigm |
| **Typing**                   | Strong, static | Strong, static | Strong, static |
| **Type inference**           | ✅              | ✅              | ✅              |
| **Garbage collection**       | ✅              |                | ✅              |
| **Shadowing**                | ✅              | ✅              |                |
| **Function overloading**[^2] | ✅              |                | ✅              |
| **Properties**               |                |                | ✅              |
| **Class inheritance**        |                |                | ✅              |
| **Variadic functions**       | ✅              |                | ✅              |
| **Named arguments**          | ✅              |                | ✅              |
| **Memory safety**            | ✅              | ✅              | ✅              |
| **Thread safety**            | ✅              | ✅              |                |
| **Ownership**                | ✅              | ✅              |                |
| **Borrow checking**          | ✅              | ✅              |                |
| **Pattern matching**         | ✅              | ✅              | ✅              |

[^1]: Rustacean: a person who writes Rust

[^2]: For now, you can only call the overloaded methods of .NET.
