# Adelie for Vim

The support for `.ad` files in Vim (8.2 or later) and Neovim.

- Syntax highlighting, including the expressions in format strings, such as `println!("{a + b}")`
- Indentation that is the same as the one of `adelie fmt`
- `:AdelieFmt`, which formats the buffer with `adelie fmt`

## Installation

With [vim-plug](https://github.com/junegunn/vim-plug), add this line to your `vimrc`.

```vim
Plug 'kumavale/Adelie', { 'rtp': 'editors/vim' }
```

Without a plugin manager, clone the repository, and add its path before the other settings.

```vim
set runtimepath^=~/Adelie/editors/vim
filetype plugin indent on
syntax on
```

## Settings

`:AdelieFmt` looks for `adelie` in `PATH`. To use another one, set its path.

```vim
let g:adelie_command = '~/Adelie/target/release/adelie'
```

To format files whenever they are saved:

```vim
autocmd BufWritePre *.ad AdelieFmt
```

If a file cannot be formatted, for example because a bracket is not closed, the errors are shown, and it is saved as it is.

## Tests

The tests require Vim, so they are not run by default. Set `ADELIE_VIM` to test another program, such as `nvim`.

```sh
cargo test --test vim -- --ignored
```
