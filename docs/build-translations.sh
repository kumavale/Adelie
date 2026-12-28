# Build a book in the language of each `po/<language>.po`. `[output.translations]` of `book.toml` runs this
# in the directory `book/translations` of the book.
#
# sh build-translations.sh [the path of the book in the site, such as `std/`]

set -eu

path=${1:-}

cd ../..

for po in po/*.po; do
    language=$(basename "$po" .po)

    # `:` does nothing, so that this script does not run itself again
    MDBOOK_BOOK__LANGUAGE="$language" \
        MDBOOK_OUTPUT__HTML__SITE_URL="/Adelie/$language/$path" \
        MDBOOK_OUTPUT__TRANSLATIONS__COMMAND="sh -c :" \
        mdbook build --dest-dir "book/translations/$language"

    mv "book/translations/$language/html" "book/html/$language"
done
