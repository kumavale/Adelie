# Examples

Run the following command in this directory.

```sh
adelie run fizzbuzz/main.ad
```

| Program                            | Description                                                                                                      |
| :--------------------------------- | :--------------------------------------------------------------------------------------------------------------- |
| [fizzbuzz](fizzbuzz/main.ad)       | FizzBuzz with `for` and `if`                                                                                     |
| [guess](guess/main.ad)             | A game of guessing a number                                                                                      |
| [modules](modules/main.ad)         | Areas and perimeters of shapes. The program consists of multiple files, and two structs implement the same trait |
| [calculator](calculator/main.ad)   | Calculates the entered expressions, such as `1 + 2 * (3 - 4)`. `adelie test calculator/main.ad` runs its tests   |
| [word_count](word_count/main.ad)   | Shows the words that are used most often in a file                                                               |
| [search](search/main.ad)           | Shows the lines that match a regular expression in the files of a directory                                      |
| [notes](notes/main.ad)             | Saves notes in a JSON file. It has commands such as `add` and `list`                                             |
| [life](life/main.ad)               | Conway's Game of Life in the terminal                                                                            |
| [maze](maze/main.ad)               | Creates a random maze, and shows the shortest path                                                               |
| [mandelbrot](mandelbrot/main.ad)   | Draws the Mandelbrot set, and compares the time with one thread and with many threads                            |
| [benchmark](benchmark/main.ad)     | Compares the speed of a `for` loop, the iterators of Adelie and LINQ of .NET                                     |
| [brainfuck](brainfuck/main.ad)     | Runs programs written in Brainfuck, by converting them into instructions of .NET while it is running             |
| [http_server](http_server/main.ad) | Shows the files of a directory in a browser                                                                      |
| [counter](counter/main.ad)         | A window with buttons that change a number. It uses Windows Forms, and runs only on Windows                      |
| [todo](todo/main.ad)               | A to-do list whose window is written in HTML with `std::webview`. It runs only on Windows                        |

## LICENSE

The examples are licensed under [MIT-0](LICENSE). You can use the code in your own programs without including the copyright notice or the license.
