# Benchmarks

Measure the speed of the compiler, and of the programs that it compiled. Use them to check that a change, such as refactoring, does not make them slower.

```sh
# Compare the current source, including the changes that are not committed, with the commit `main`
cargo bench -- --base main

# Measure only the benchmarks whose names contain `check` or `loops`
cargo bench -- --base main check loops

# Measure each benchmark for 30 seconds instead of 3, to find a smaller difference
cargo bench -- --base main --seconds 30

# Only show the time of the current source
cargo bench
```

`--base` also accepts a tag or the hash of a commit. Its compiler is built the first time, and kept in `target`.

## Results

The following is the result of a compiler that was made slower on purpose.

```
                              base   current   change               range
check modules               1.03 s    1.11 s    +7.8%     +5.5% to +10.7%  slower
fmt                        94.0 ms   94.4 ms    +4.3%      -6.3% to +7.8%
run iterators             388.6 ms  670.6 ms   +73.2%    +68.0% to +81.1%  slower
run loops                            the same program
```

- `range`: the actual difference is in this range with a probability of 99%.
- `slower` and `faster`: the difference is at least 2%, and is not a coincidence. Smaller ones also occur when the same source is built twice.
- `the same program`: both compilers create the same executable file, so its speed is not measured. After refactoring `src/codegen`, all of the programs should show it.
- `error`: the compiler of the commit cannot compile the program, for example because it uses new syntax.

Both compilers run at the same time, so that the other programs on the computer affect both of them equally.

## What is measured

| Benchmark                        | What is measured                                                                              |
| :------------------------------- | :-------------------------------------------------------------------------------------------- |
| `check hello`                    | `adelie check` for a program that prints a line. Most of the time is for the standard library |
| `check modules`                  | `adelie check` for a large program, which consists of copies of [module.ad](module.ad)        |
| `check long function`            | `adelie check` for a function with 1,200 lines                                                |
| `check derive`                   | `adelie check` for 100 structs that derive seven traits                                       |
| `check .NET libraries`           | `adelie check` for [dotnet.ad](dotnet.ad), which uses many .NET libraries                     |
| `build IL`                       | `adelie build --emit il` for the same program as `check modules`                              |
| `build exe`                      | `adelie build` for the same program. This includes the time of ilasm                          |
| `fmt`                            | `adelie fmt --check` for the same program                                                     |
| `run hello`                      | The time to start a program, which the following ones also include                            |
| `run loops`, `run vec` and so on | The programs in [programs](programs)                                                          |

## Development

- To measure another program, add a file to [programs](programs). Check its results with `assert_eq!`, and make it finish within about half a second
- To measure another command of the compiler, add it to `benchmarks` in [main.rs](bench/main.rs)
- Do not use new syntax without a reason, because older commits cannot be compared then
- `cargo test` and the workflows run each benchmark only once, to check that it succeeds. They do not check the speed, because it depends on the computer
