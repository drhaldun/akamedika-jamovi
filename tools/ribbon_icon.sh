#!/bin/zsh
# Adds the Akamedika "pin" icon to the Akamedika ribbon button of a local jamovi install.
#
# jamovi has no module-supplied ribbon icons: icons of modules such as walrus, jpower or
# esci are CSS rules (.jmv-ribbon-button[data-name=<menuGroup>]) built into jamovi's own
# client stylesheet. This script appends such a rule for data-name=akamedika to the
# installed stylesheet. It only affects this computer and is lost when jamovi is updated.
#
#   tools/ribbon_icon.sh            apply (a backup is kept next to the stylesheet)
#   tools/ribbon_icon.sh --restore  restore the original stylesheet
#
# Restart jamovi afterwards.
set -e
HOME_APP="${JAMOVI_HOME:-/Applications/jamovi 28.app}"
DIR="$HOME_APP/Contents/Resources/jamovi/client/dist/assets"
CSS=$(ls "$DIR"/main-*.css | head -1)
BAK="$CSS.akamedika-backup"
SVG="${0:A:h}/icon/akamedika-pin.svg"
MARK="/* akamedika-ribbon-icon */"

if [[ "$1" == "--restore" ]]; then
    [[ -f "$BAK" ]] || { echo "No backup found: $BAK"; exit 1; }
    cp "$BAK" "$CSS" && rm "$BAK"
    echo "Restored $CSS"
    exit 0
fi

if grep -qF "$MARK" "$CSS"; then
    echo "Icon rule already present in $CSS"
    exit 0
fi
[[ -f "$BAK" ]] || cp "$CSS" "$BAK"
URI=$(python3 -c 'import sys,urllib.parse; s=" ".join(open(sys.argv[1]).read().split()); print(urllib.parse.quote(s, safe=" =/:,.-()\x27\""))' "$SVG" | sed "s/\"/'/g")
printf '\n%s\n.jmv-ribbon-button[data-name=akamedika] .jmv-ribbon-button-icon{background-image:url("data:image/svg+xml,%s")}\n' "$MARK" "$URI" >> "$CSS"
echo "Icon rule added to $CSS (backup: $BAK). Restart jamovi."
