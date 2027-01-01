# Adelie for Vim

The support for `.ad` files in Vim (8.2 or later) and Neovim.

- Syntax highlighting, including the expressions in format strings, such as `println!("{a + b}")`
- Indentation that is the same as the one of `adelie fmt`
- `:AdelieFmt`, which formats the buffer with `adelie fmt`
- The settings of the language server, which shows the errors, what you can write next, the types and the descriptions while you write a program, moves to the definitions, renames the names, and fixes the errors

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

`:AdelieFmt` and the language server look for `adelie` in `PATH`. To use another one, set its path.

```vim
let g:adelie_command = '~/Adelie/target/release/adelie'
```

To format files whenever they are saved:

```vim
autocmd BufWritePre *.ad AdelieFmt
```

If a file cannot be formatted, for example because a bracket is not closed, the errors are shown, and it is saved as it is.

## Language server

In Vim, install [vim-lsp](https://github.com/prabirshrestha/vim-lsp) or [lsp](https://github.com/yegappan/lsp). The language server is registered to them automatically. To disable it:

```vim
let g:adelie_language_server = 0
```

vim-lsp waits for `updatetime` after you stop typing, which is 4 seconds by default. To shorten it to 1 second, which is the minimum:

```vim
set updatetime=1000
```

To show the description of the name at the cursor with `K`, and move to its definition with `gd`, add these lines. With lsp, write `LspGotoDefinition` instead of `LspDefinition`. `:LspReferences` (`:LspShowReferences` with lsp), `:LspRename` and `:LspCodeAction` can also be used. After renaming, save all of the changed files with `:wall`.

```vim
autocmd FileType adelie nnoremap <buffer> K :LspHover<CR>
autocmd FileType adelie nnoremap <buffer> gd :LspDefinition<CR>
```

lsp shows what you can write next as you type. To show it with `CTRL-X` `CTRL-O` in vim-lsp:

```vim
autocmd FileType adelie setlocal omnifunc=lsp#complete
```

In Neovim 0.11 or later, no plugin is necessary. Add this line to your `init.lua`. `K`, `CTRL-]`, `grr`, `grn`, `gra`, `CTRL-X` `CTRL-O` and `CTRL-S` can be used without other settings.

```lua
vim.lsp.enable('adelie')
```

## Tests

The tests require Vim, so they are not run by default. Set `ADELIE_VIM` to test another program, such as `nvim`.

```sh
cargo test --test vim -- --ignored
```
