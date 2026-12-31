# Docs

The source of the docs of Adelie, published in multiple languages. There are two books: the one of the language, and the one of the [standard library](#standard-library).

| Book             | Language | Source                       | Published at                                |
| :--------------- | :------- | :--------------------------- | :------------------------------------------ |
| Language         | English  | [src](src)                   | <https://kumavale.github.io/Adelie/>        |
| Language         | Japanese | [po/ja.po](po/ja.po)         | <https://kumavale.github.io/Adelie/ja/>     |
| Standard library | English  | [library/std](../library/std) | <https://kumavale.github.io/Adelie/std/>    |
| Standard library | Japanese | [std/po/ja.po](std/po/ja.po) | <https://kumavale.github.io/Adelie/ja/std/> |

The pages are written in English, and the files in `po` contain the translation of each paragraph, heading, and comment and string in the code.

## Build

Install [mdBook](https://rust-lang.github.io/mdBook/) 0.5 and [mdbook-i18n-helpers](https://github.com/google/mdbook-i18n-helpers) 0.4, and run one of the following commands in this directory. Both build all of the languages, which requires `sh`.

```sh
# Write the HTML files of both books to `book/html`, and the translated ones to `book/html/<language>`.
# This also requires Rust, to run `adelie doc`
sh build.sh

# Open the docs of the language in the browser, and update them when a file is changed.
# The links to the standard library do not work here
mdbook serve --open
```

The docs are published by [the workflow](../.github/workflows/docs.yaml) when this directory, `library/std`, `logo/adelie-icon.svg` or `src/doc` is changed on the `main` branch.

## Code

`cargo test --test guide` checks the code of the language docs, which starts with one of the following. Code without `main` can also be written.

| Start          | What is checked                                                                                                                                     |
| :------------- | :-------------------------------------------------------------------------------------------------------------------------------------------------- |
| `rust`         | It runs, and each `println!` prints what is written after it in `// ..`. Each line with `// compile error` causes an error, and the rest does not |
| `rust,error`   | Only the lines with `// compile error` cause errors. Use this if the rest does not compile without those lines                                      |
| `rust,no_run`  | The same as `rust`, but it does not run. Use this for the code that opens a window, waits for input, or fails on purpose                            |
| `rust,ignore`  | Nothing except the format. Use this for the code that requires packages or `.dll` files                                                             |

If the first line is the name of a file, such as `// shape.ad`, the other code can use it as a module.

The code that starts with `ebnf` in [grammar.md](src/syntax/grammar.md) is compared with the compiler by the tests in [src/syntax/grammar](../src/syntax/grammar). Write `<!-- i18n:skip -->` before it, so that it is not translated.

## Standard library

The pages are created from the comments in [library/std](../library/std) with `adelie doc`, so edit the comments instead of the pages.

- Describe the item in the first paragraph, which is also shown in the table of the module
- Add an example of how to use it, except when it is obvious. `cargo test --test doc` checks that it compiles, and that it prints what is written in `// ..`. Write `rust,no_run` for the ones that cannot be run, such as those that access the network
- Write the links as they are seen from the created page, such as `result.md`, `io.md#error` and `../syntax/closure.html`. The heading of `Vec::push` is `#vecpush`

## Translation

After changing the English pages, add the new text to the file of each language with `msgmerge` of [GNU gettext](https://www.gnu.org/software/gettext/). For the standard library, do the same in `std`.

```sh
sh build.sh
msgmerge --update --backup=none --no-wrap po/ja.po book/xgettext/messages.pot
```

Then translate the entries whose `msgstr` is empty, and correct the ones marked as `fuzzy` and remove the mark. Both are shown in English until then. The following command shows the ones that are left.

```sh
msgcmp po/ja.po book/xgettext/messages.pot
```

To add a language:

1. Run `sh build.sh`, and copy `book/xgettext/messages.pot` to `po/<language>.po`, such as `po/fr.po`. Do the same in `std`.
2. Change `Language` at the top of the file, and translate every entry.
3. Add the language to the menu in [theme/head.hbs](theme/head.hbs), and to the table above.

## LICENSE

The docs, including the descriptions in the standard library, are licensed under [MIT-0](LICENSE). You can use the code in your own programs without including the copyright notice or the license.

The icon of the site ([adelie-icon.svg](../logo/adelie-icon.svg)) is licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
