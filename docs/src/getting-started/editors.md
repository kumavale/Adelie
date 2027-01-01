# Editors

The compiler contains a language server. While you write a program, your editor can use it to show the errors and fix them, show what you can write next, show the types and the descriptions of the names, move to their definitions, and rename them.

## Vim and Neovim

[`editors/vim`](https://github.com/kumavale/Adelie/tree/main/editors/vim) adds syntax highlighting, indentation and the command `:AdelieFmt`, which formats the file. With [vim-plug](https://github.com/junegunn/vim-plug), add this line to your `vimrc`.

```vim
Plug 'kumavale/Adelie', { 'rtp': 'editors/vim' }
```

To use the language server in Vim, also install a plugin that supports language servers, [vim-lsp](https://github.com/prabirshrestha/vim-lsp) or [lsp](https://github.com/yegappan/lsp). No other setting is necessary, because `editors/vim` registers the language server to them.

```vim
Plug 'prabirshrestha/vim-lsp'
```

vim-lsp waits for `updatetime` after you stop typing, which is 4 seconds by default. To shorten it to 1 second, which is the minimum, add this line.

```vim
set updatetime=1000
```

These plugins add only commands for the name or the error at the cursor.

|                               | vim-lsp          | lsp                  |
| :---------------------------- | :--------------- | :------------------- |
| Show the description          | `:LspHover`      | `:LspHover`          |
| Move to the definition        | `:LspDefinition` | `:LspGotoDefinition` |
| List where the name is used   | `:LspReferences` | `:LspShowReferences` |
| Rename                        | `:LspRename`     | `:LspRename`         |
| Choose how to fix the error   | `:LspCodeAction` | `:LspCodeAction`     |

Renaming can also change files that are not open in a window, and does not save them. Save all of the files with `:wall`. Until then, vim-lsp may show errors, because it does not send these changes to the language server.

To use the commands with keys such as `K` and `gd`, add lines like these.

```vim
autocmd FileType adelie nnoremap <buffer> K :LspHover<CR>
autocmd FileType adelie nnoremap <buffer> gd :LspDefinition<CR>
```

While you write the arguments of a function, both plugins show its parameters. lsp also shows what you can write next as you type. With vim-lsp, add this line, and press `CTRL-X` `CTRL-O` while you write. To show it as you type, see [the README of vim-lsp](https://github.com/prabirshrestha/vim-lsp#auto-complete).

```vim
autocmd FileType adelie setlocal omnifunc=lsp#complete
```

Neovim 0.11 or later supports language servers without a plugin. Add this line to your `init.lua`.

```lua
vim.lsp.enable('adelie')
```

`K` shows the description of the name at the cursor, `CTRL-]` moves to its definition, `grr` lists where it is used, and `grn` renames it. `gra` shows how to fix the error at the cursor. While you write, `CTRL-X` `CTRL-O` shows what you can write next, and `CTRL-S` shows the parameters of the function.

## Other editors

Any editor that supports the [Language Server Protocol](https://microsoft.github.io/language-server-protocol/) can use the language server. Set `adelie lsp` as the command for the files that end with `.ad`. It communicates through the standard input and output.

## Language server

The language server shows the errors of `adelie check` with how to fix them, and also the ones in the functions with [`#[test]`](../syntax/test.md). They are updated when you stop typing, even if the file is not saved. The language server can also format the file in the same way as `adelie fmt`.

If it is clear how to fix an error, the language server can change the program. For example, it corrects a misspelled name, adds `use`, `mut` or `#[derive(..)]`, converts a value to the type that is needed, and adds the missing arms of `match`. If there are several ways, you can choose one of them.

While you write, the language server shows the names that you can write next with their declarations and descriptions, such as the methods after `.`. The ones that are declared near the cursor come first, and the ones of the .NET libraries come last. The names that cannot be used there, such as private ones, are not shown. In the arguments of a function, it shows the parameters. For a .NET function that has overloads, it chooses the one that takes the arguments you have written.

At a name, the language server shows its type or declaration, and the [description](../syntax/comment.md) in `///`. It can also move to the definition, including the ones in other files, in [libraries](packages.md) and in the [standard library](../std/index.html). If the program has errors, this still works for the other parts of the program. The .NET libraries contain no source files, so only their declarations are shown.

The language server can also list where a name is used, and rename it in all of these places, including the format strings and the other files of the program. If this would cause an error or change what another name refers to, nothing is renamed, and the reason is shown. Only the programs of the open files are searched, so before you rename something in a library, open a file of the program that uses it.

If the file is a [module](../syntax/module.md) of a program, the whole program is checked, including the files that are not open. The first file of the program is the one of [`adelie.toml`](packages.md#omitting-the-file), or `main.ad` or `lib.ad` in the same directory or in one of its parents. The other files are checked by themselves.

After you change `adelie.toml` or run `adelie fetch`, save one of the files of the program to check it again.

The language server does not run the program, write to its files, or use the network, so opening a program written by others does not execute it. When you rename a name or fix an error, the editor changes the files. The standard library is embedded in the compiler. To move to a definition in it, the language server writes a copy of the file to a directory for temporary files, which [`adelie clean --cache`](compile-and-run.md) deletes.
