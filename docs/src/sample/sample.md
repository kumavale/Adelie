# Sample programs

- [Hello, world!](hello-world.md): the simplest program, which shows "Hello, world!"
- [Calculator](calculator.md): a program that calculates the expressions you enter
- [Windows Forms Application](windows-forms-application.md): a counter application that uses Windows Forms
- [WebView Application](webview-application.md): a to-do list whose window is written in HTML

The [`examples`](https://github.com/kumavale/Adelie/tree/main/examples) directory of the repository contains the following programs.

| Program           | Description                                                                                                          |
| :---------------- | :------------------------------------------------------------------------------------------------------------------- |
| `fizzbuzz.ad`     | FizzBuzz with `for` and `if`                                                                                         |
| `modules/main.ad` | [Splitting files](../syntax/module.md#splitting-files), and a [trait](../syntax/trait.md) implemented by two structs |
| `calculator.ad`   | [Calculator](calculator.md)                                                                                          |
| `search.ad`       | Searching the files of a directory with a [regular expression](../std/regex.html)                                      |
| `benchmark.ad`    | Comparison of the speed of `for`, the [iterators](../syntax/iterator.md) of Adelie, and LINQ of .NET                 |
| `counter.ad`      | [A counter with Windows Forms](windows-forms-application.md)                                                         |
| `todo/main.ad`    | [A to-do list whose window is written in HTML](webview-application.md)                                               |

Run them in the repository as follows.

```
$ adelie run examples/benchmark.ad
```

