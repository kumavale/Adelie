# Examples

Run the following commands in this directory.

```sh
cd fizzbuzz
adelie run
```

Write the arguments of a program after `--`, such as `adelie run -- hello.bf` in `brainfuck`. The comment at the top of `src/main.ad` shows what to write.

| Program                                | Description                                                                                                      |
| :------------------------------------- | :--------------------------------------------------------------------------------------------------------------- |
| [fizzbuzz](fizzbuzz/src/main.ad)       | FizzBuzz with `for` and `if`                                                                                     |
| [guess](guess/src/main.ad)             | A game of guessing a number                                                                                      |
| [modules](modules/src/main.ad)         | Areas and perimeters of shapes. The program consists of multiple files, and two structs implement the same trait |
| [calculator](calculator/src/main.ad)   | Calculates the entered expressions, such as `1 + 2 * (3 - 4)`. `adelie test` runs its tests                      |
| [word_count](word_count/src/main.ad)   | Shows the words that are used most often in a file                                                               |
| [search](search/src/main.ad)           | Shows the lines that match a regular expression in the files of a directory                                      |
| [notes](notes/src/main.ad)             | Saves notes in a JSON file. It has commands such as `add` and `list`                                             |
| [life](life/src/main.ad)               | Conway's Game of Life in the terminal                                                                            |
| [maze](maze/src/main.ad)               | Creates a random maze, and shows the shortest path                                                               |
| [mandelbrot](mandelbrot/src/main.ad)   | Draws the Mandelbrot set, and compares the time with one thread and with many threads                            |
| [benchmark](benchmark/src/main.ad)     | Compares the speed of a `for` loop, the iterators of Adelie and LINQ of .NET                                     |
| [brainfuck](brainfuck/src/main.ad)     | Runs programs written in Brainfuck, by converting them into instructions of .NET while it is running             |
| [http_server](http_server/src/main.ad) | Shows the files of a directory in a browser                                                                      |
| [counter](counter/src/main.ad)         | A window with buttons that change a number. It uses Windows Forms, and runs only on Windows                      |
| [todo](todo/src/main.ad)               | A to-do list whose window is written in HTML with `std::webview`. It runs only on Windows                        |

## LICENSE

The examples are licensed under [MIT-0](LICENSE). You can use the code in your own programs without including the copyright notice or the license.
