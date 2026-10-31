#!/bin/sh
# A second jamovi 28 server for GUI tests of the akamedika module, isolated from the
# user's own jamovi: its own HOME holding only a copy of the installed module (and
# any datasets copied into $TH/data), no access key, bound to 127.0.0.1.
#   tests/gui_server.sh [port] [home]        then open http://127.0.0.1:<port>/
# A server deletes the *.port files of other servers in its app-data dir, which is
# why it must not share the user's HOME.
APP="${JAMOVI_HOME:-/Applications/jamovi 28.app}/Contents"
PORT="${1:-41500}"
TH="${2:-${TMPDIR:-/tmp}/akm-jamovi-gui}"
MODS="$TH/Library/Application Support/jamovi/modules"
mkdir -p "$MODS" "$TH/data"
# AKM_NOCOPY=1: leave the module folder as it is (empty, or a .jmo unpacked there) to
# test installing a package instead of the copy of the installed module
if [ -z "$AKM_NOCOPY" ]; then
    rm -rf "$MODS/akamedika"
    cp -R "$HOME/Library/Application Support/jamovi/modules/akamedika" "$MODS/" || exit 1
fi
cd "$APP/MacOS" || exit 1
C="$APP"
export HOME="$TH" JAMOVI_ACCESS_KEY="" \
    R_HOME="$C/Frameworks/R.framework/Versions/Current/Resources" \
    R_LIBS="$C/Resources/modules/base/R" \
    PYTHONHOME="$C/Resources" PYTHONPATH="$C/Resources/jamovi/server" PYTHONIOENCODING=utf-8 \
    PANDOCHOME="$C/MacOS/pandoc" FONTCONFIG_PATH="$C/Frameworks/R.framework/Resources/fontconfig/fonts" \
    DYLD_LIBRARY_PATH="$C/Frameworks" \
    JAMOVI_MODULES_PATH="$C/Resources/modules" JAMOVI_SITE_MODULES_PATH="" JAMOVI_USER_MODULES_PATH="" \
    JAMOVI_CLIENT_PATH="$C/Resources/jamovi/client/dist" JAMOVI_SERVER_PATH="$C/Resources/jamovi/server/jamovi/server" \
    JAMOVI_VERSION_PATH="$C/Resources/jamovi/version" JAMOVI_I18N_PATH="$C/Resources/jamovi/i18n/json" \
    JAMOVI_R_VERSION=4.6.0-arm64
exec ./python -u -m jamovi.server "$PORT"
