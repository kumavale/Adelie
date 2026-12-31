# Build the whole site in `book/html`: the docs of the language, and the ones of the standard library in `std`

set -eu

cd "$(dirname "$0")"

# The pages of the items that do not exist anymore must not remain
rm -rf std/src
cargo run --quiet --locked -- doc --quiet ../library/std/mod.ad --output std/src

# mdBook uses this file of the theme as the icon of the site
cp ../logo/adelie-icon.svg theme/favicon.svg

mdbook build
mdbook build std

# `mdbook build` puts the translations of each book in `html/<language>`
for po in std/po/*.po; do
    language=$(basename "$po" .po)
    mv "std/book/html/$language" "book/html/$language/std"
done
mv std/book/html book/html/std
