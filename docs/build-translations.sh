# Build the docs in the language of each `po/<language>.po`. `book.toml` runs this

set -eu

cd "$(dirname "$0")"

for po in po/*.po; do
    language=$(basename "$po" .po)

    # `:` does nothing, so that this script does not run itself again
    MDBOOK_BOOK__LANGUAGE="$language" \
        MDBOOK_OUTPUT__HTML__SITE_URL="/Adelie/$language/" \
        MDBOOK_OUTPUT__TRANSLATIONS__COMMAND="sh -c :" \
        mdbook build --dest-dir "book/translations/$language"

    mv "book/translations/$language/html" "book/html/$language"
done
