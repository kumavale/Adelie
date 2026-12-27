# Standard library

The standard library of Adelie, which is embedded in the compiler. See the [docs](https://kumavale.github.io/Adelie/standard-library/standard-library.html) for how to use it.

| Source                   | Description                                                                                                                        |
| :----------------------- | :--------------------------------------------------------------------------------------------------------------------------------- |
| [std](std)               | The library written in Adelie. Only the items that are used are included in the compiled program                                   |
| [std.il](std.il)         | The parts that cannot be written in Adelie yet. It is assembled into `adelie_std.dll`, which is included in every compiled program |
| [webview.il](webview.il) | The calls to WebView2 for `std::webview`. It is a part of `adelie_std.dll`                                                         |

## Development

- To add a file, load it with `mod` in [mod.ad](std/mod.ad), and add it to `FILES` in [standard.rs](../src/standard.rs)
- To make a name available without `use`, add it to [prelude.ad](std/prelude.ad) with `pub use`
- `cargo test` checks the whole library, including the items that are not used by any program

## LICENSE

The standard library is licensed under [MIT-0](LICENSE). You can distribute the programs that contain it without including the copyright notice or the license.
