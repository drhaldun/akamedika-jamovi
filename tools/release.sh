#!/bin/sh
# Builds the four .jmo files given to course participants and zips them with
# KURULUM.txt into the workspace release folder:
#     jamovi 28 / jamovi 2.7  x  macOS Apple Silicon / Windows, Intel Mac, Linux
#   tools/release.sh                  -> ../../plugin-releases/akamedika-jamovi-v<version>.zip
#   OUT=/path tools/release.sh
#   JAMOVI28=/path/jamovi.app JAMOVI27=/path/jamovi.app tools/release.sh
# The module is plain R (no compiled code), so the x64 files are the arm64
# builds with rVersion set to x64, which is what jamovi checks on sideload.
# As in package-plugins.sh, only the latest zip stays in OUT; older ones move
# to OUT/_archive_/.
set -e
cd "$(dirname "$0")/.."
VER=$(sed -n 's/^version: //p' jamovi/0000.yaml)
J28="${JAMOVI28:-/Applications/jamovi 28.app}"
J27="${JAMOVI27:-/Applications/jamovi.app}"
OUT="${OUT:-../../plugin-releases}"
mkdir -p "$OUT/_archive_"
OUT="$(cd "$OUT" && pwd)"
NAME="Akamedika_jamovi_modulu_$VER"
STAGE="$(pwd)/dist/$NAME"
ZIP="$OUT/akamedika-jamovi-v$VER.zip"

python3 tools/fill_po.py
rm -rf "$STAGE"
mkdir -p "$STAGE"

# $1 = jamovi app, $2 = file tag (jamovi28 | jamovi2.7)
build() {
    arm="$STAGE/akamedika_${VER}_$2_macOS-AppleSilicon.jmo"
    x64="$STAGE/akamedika_${VER}_$2_Windows-IntelMac-Linux.jmo"
    ./tools/jmc.sh --build . --home "$1" --jmo "$arm"
    tmp=$(mktemp -d)
    unzip -q "$arm" -d "$tmp"
    sed -i '' 's/^rVersion: \(.*\)-arm64$/rVersion: \1-x64/' "$tmp/akamedika/jamovi.yaml" "$tmp/akamedika/jamovi-full.yaml"
    grep -q '^rVersion: .*-x64$' "$tmp/akamedika/jamovi.yaml"
    grep -q '^rVersion: .*-x64$' "$tmp/akamedika/jamovi-full.yaml"
    (cd "$tmp" && zip -qrX module.jmo akamedika)
    mv "$tmp/module.jmo" "$x64"
    rm -rf "$tmp"
}
build "$J28" jamovi28
build "$J27" jamovi2.7
sed "s/@VERSION@/$VER/g" tools/KURULUM.txt > "$STAGE/KURULUM.txt"

for f in "$OUT"/akamedika-jamovi-v*.zip; do
    if [ -e "$f" ] && [ "$f" != "$ZIP" ]; then
        mv -f "$f" "$OUT/_archive_/"
        echo "  -> archive: $(basename "$f")"
    fi
done
rm -f "$ZIP"
(cd dist && zip -qrX "$ZIP" "$NAME")
echo "release: $ZIP"
unzip -l "$ZIP"
