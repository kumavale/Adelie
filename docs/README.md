# Docs

The source of the docs of Adelie, published in multiple languages.

| Language | Source               | Published at                            |
| :------- | :------------------- | :-------------------------------------- |
| English  | [src](src)           | <https://kumavale.github.io/Adelie/>    |
| Japanese | [po/ja.po](po/ja.po) | <https://kumavale.github.io/Adelie/ja/> |

The pages are written in English, and the files in `po` contain the translation of each paragraph, heading, and comment and string in the code.

## Build

Install [mdBook](https://rust-lang.github.io/mdBook/) 0.5 and [mdbook-i18n-helpers](https://github.com/google/mdbook-i18n-helpers) 0.4, and run one of the following commands in this directory. Both build all of the languages, which requires `sh`.

```sh
# Write the HTML files to `book/html`, and the translated ones to `book/html/<language>`
mdbook build

# Open the docs in the browser, and update them when a file is changed
mdbook serve --open
```

The docs are published by [the workflow](../.github/workflows/docs.yaml) when this directory is changed on the `main` branch.

## Translation

After changing the English pages, add the new text to the file of each language with `msgmerge` of [GNU gettext](https://www.gnu.org/software/gettext/).

```sh
mdbook build
msgmerge --update --backup=none --no-wrap po/ja.po book/xgettext/messages.pot
```

Then translate the entries whose `msgstr` is empty, and correct the ones marked as `fuzzy` and remove the mark. Both are shown in English until then. The following command shows the ones that are left.

```sh
msgcmp po/ja.po book/xgettext/messages.pot
```

To add a language:

1. Run `mdbook build`, and copy `book/xgettext/messages.pot` to `po/<language>.po`, such as `po/fr.po`.
2. Change `Language` at the top of the file, and translate every entry.
3. Add the language to the menu in [theme/head.hbs](theme/head.hbs), and to the table above.

## LICENSE

The docs are licensed under [MIT-0](LICENSE). You can use the code in your own programs without including the copyright notice or the license.
