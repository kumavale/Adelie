# Sample programs

- [Hello, world!](hello-world.md): the simplest program, which shows "Hello, world!"
- [Calculator](calculator.md): a program that calculates the expressions you enter
- [Windows Forms Application](windows-forms-application.md): a counter application that uses Windows Forms
- [WebView Application](webview-application.md): a to-do list whose window is written in HTML

The [`examples`](https://github.com/kumavale/Adelie/tree/main/examples) directory of the repository contains the following programs.

| Program      | Description                                                                                                          |
| :----------- | :------------------------------------------------------------------------------------------------------------------- |
| `fizzbuzz`   | FizzBuzz with `for` and `if`                                                                                         |
| `modules`    | [Splitting files](../syntax/module.md#splitting-files), and a [trait](../syntax/trait.md) implemented by two structs |
| `calculator` | [Calculator](calculator.md)                                                                                          |
| `search`     | Searching the files of a directory with a [regular expression](../std/regex.html)                                    |
| `benchmark`  | Comparison of the speed of `for`, the [iterators](../syntax/iterator.md) of Adelie, and LINQ of .NET                 |
| `brainfuck`  | A JIT compiler for Brainfuck, which creates a method with `System::Reflection::Emit` while the program is running    |
| `counter`    | [A counter with Windows Forms](windows-forms-application.md)                                                         |
| `todo`       | [A to-do list whose window is written in HTML](webview-application.md)                                               |

Run them in the repository as follows.

```
$ adelie run examples/benchmark/main.ad
```

