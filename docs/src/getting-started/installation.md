# Installation

Adelie is tested on Windows and Linux.

## Requirements

- [Rust](https://www.rust-lang.org/tools/install)
- [.NET SDK](https://dotnet.microsoft.com/download) 10.0 or later

## Steps

```
$ cargo install --git https://github.com/kumavale/Adelie
```

Now you can use the `adelie` command.

```
$ adelie --version
```

Run the same command to update to a new version. To remove it, run `cargo uninstall adelie`.

## Getting ilasm

The compiler uses `ilasm`, the IL assembler of .NET. If it is not installed, the compiler shows the commands to install it from NuGet when you compile a program.

```
$ adelie run main.ad
 Compiling 'main.ad'
error[E0903]: ilasm, the IL assembler of .NET, is not installed
run the following commands once to install it from NuGet, or set `ADELIE_ILASM` to its path
the directory `ilasm` is not needed after that

    dotnet new classlib -o ilasm
    dotnet add ilasm package runtime.win-x64.Microsoft.NETCore.ILAsm
```

The name of the package depends on the OS and the CPU, so run the commands that are shown. They create a temporary project named `ilasm`, and use it to download the package from NuGet. After that, you can delete the `ilasm` directory.

To use an `ilasm` in another place, set the environment variable `ADELIE_ILASM` to its path.

## Editors

[`editors/vim`](https://github.com/kumavale/Adelie/tree/main/editors/vim) adds syntax highlighting, indentation and the command `:AdelieFmt`, which formats the file, to Vim and Neovim. With [vim-plug](https://github.com/junegunn/vim-plug), add this line to your `vimrc`.

```vim
Plug 'kumavale/Adelie', { 'rtp': 'editors/vim' }
```

## Running in the repository

You can also run the compiler in the repository without installing it.

```
$ git clone https://github.com/kumavale/Adelie
$ cd Adelie
$ cargo run -- run examples/fizzbuzz/src/main.ad
```
