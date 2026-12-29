# Introduction

## What is Adelie?

Adelie is a statically typed language that is compatible with [.NET](https://dotnet.microsoft.com). It aims to combine the advantages of Rust and C#.
Rust is excellent in speed and safety, but developing GUI applications with it is difficult. C# has the rich libraries of .NET, but its programs tend to suffer from bugs such as runtime errors. Adelie combines the two: it checks more at compile time, and can use the existing C# libraries.  

The basic syntax is similar to Rust, so it is easy to write for Rustaceans[^1].

## Features

- [x] Strong data types
- [x] Variables that are immutable by default
- [x] [Type inference](syntax/type-inference.md)
- [x] [Closures](syntax/closure.md)
- [x] [Modules](syntax/module.md)
- [x] [Using .NET libraries](syntax/dotnet-library.md)
- [x] [Generics](syntax/generics.md)
- [x] [Traits](syntax/trait.md)
- [ ] Lifetimes
- [ ] Ownership (the use of moved values is [checked](syntax/ownership.md))
- [x] [Pattern matching](syntax/pattern.md)
- [x] [Handling missing values and errors](syntax/option-result.md)

## Comparison with the languages that influenced it

The features marked with 🚧 are still being developed.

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
| **Memory safety**            | ✅              | ✅              |                |
| **Ownership**                | 🚧              | ✅              |                |
| **Lifetimes**                | 🚧              | ✅              |                |
| **Pattern matching**         | ✅              | ✅              | ✅              |

[^1]: Rustacean: a person who writes Rust

[^2]: For now, you can only call the overloaded methods of .NET.
