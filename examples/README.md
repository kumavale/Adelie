# Examples

Run the following command in this directory.

```sh
adelie run fizzbuzz.ad
```

| Program                            | Description                                                                                                      |
| :--------------------------------- | :--------------------------------------------------------------------------------------------------------------- |
| [fizzbuzz.ad](fizzbuzz.ad)         | FizzBuzz with `for` and `if`                                                                                     |
| [modules/main.ad](modules/main.ad) | Areas and perimeters of shapes. The program consists of multiple files, and two structs implement the same trait |
| [calculator.ad](calculator.ad)     | Calculates the entered expressions, such as `1 + 2 * (3 - 4)`. `adelie test calculator.ad` runs its tests        |
| [search.ad](search.ad)             | Shows the lines that match a regular expression in the files of a directory                                      |
| [benchmark.ad](benchmark.ad)       | Compares the speed of a `for` loop, the iterators of Adelie and LINQ of .NET                                     |
| [counter.ad](counter.ad)           | A window with buttons that change a number. It uses Windows Forms, and runs only on Windows                      |
| [todo/main.ad](todo/main.ad)       | A to-do list whose window is written in HTML with `std::webview`. It runs only on Windows                        |

## LICENSE

The examples are licensed under [MIT-0](LICENSE). You can use the code in your own programs without including the copyright notice or the license.
