# Standard library

The standard library of Adelie, which is embedded in the compiler. See the [docs](https://kumavale.github.io/Adelie/std/) for how to use it.

| Source                   | Description                                                                                                                        |
| :----------------------- | :--------------------------------------------------------------------------------------------------------------------------------- |
| [std](std)               | The library written in Adelie. Only the items that are used are included in the compiled program                                   |
| [std.il](std.il)         | The parts that cannot be written in Adelie yet. It is assembled into `adelie_std.dll`, which is included in every compiled program |
| [webview.il](webview.il) | The calls to WebView2 for `std::webview`. It is a part of `adelie_std.dll`                                                         |

## Development

- To add a file, load it with `mod` in [mod.ad](std/mod.ad), and add it to `FILES` in [standard.rs](../src/standard.rs)
- To make a name available without `use`, add it to [prelude.ad](std/prelude.ad) with `pub use`
- Describe every public item with `///`, and every public module with `//!`, in English. See [docs/README.md](../docs/README.md#standard-library) for how they are published
- Declare the items that are built into the compiler with `#[builtin]`, and add `#[hidden]` to the public items that are not for the users, such as the ones used by `#[derive(..)]`. Both attributes are only for the docs
- `cargo test` checks the whole library, including the items that are not used by any program, and the code in the descriptions

## LICENSE

The standard library is licensed under [MIT-0](LICENSE). You can distribute the programs that contain it without including the copyright notice or the license.
