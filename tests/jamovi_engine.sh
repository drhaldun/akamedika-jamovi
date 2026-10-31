#!/bin/sh
# Runs tests/jamovi_engine.R with the R that ships with jamovi 28 and the module as
# installed in jamovi (run tools/install.sh first). Works from any folder:
#     path/to/akamedika/tests/jamovi_engine.sh data1.omv data2.csv ...
# Options (environment): AKM_ALLON=1 every checkbox option on as well, AKM_SRC=1 use
# the source files in R/ instead of a reinstall, AKM_OUT=dir write the outputs there.
# JAMOVI_HOME=/Applications/jamovi.app tests another jamovi; AKM_LIB=<module>/R tests an
# unpacked .jmo instead of the installed module.
APP="${JAMOVI_HOME:-/Applications/jamovi 28.app}"
RH="$(ls -d "$APP"/Contents/Frameworks/R.framework/Versions/*/Resources | grep -v /Current/ | head -1)"
AKM_LIB="${AKM_LIB:-$HOME/Library/Application Support/jamovi/modules/akamedika/R}"
LIBS="$AKM_LIB:$APP/Contents/Resources/modules/base/R:$APP/Contents/Resources/modules/jmv/R"
if [ $# -eq 0 ]; then
    echo "usage: $0 dataset.omv [dataset2.omv | data.csv ...]" >&2
    exit 1
fi
# dataset paths relative to the caller's folder -> absolute, before moving to the module root
n=$#
for f in "$@"; do
    case "$f" in
        /*) abs="$f" ;;
        *) abs="$(pwd)/$f" ;;
    esac
    [ -f "$abs" ] || echo "not found: $f" >&2
    set -- "$@" "$abs"
done
shift "$n"
case "$AKM_OUT" in
    ""|/*) ;;
    *) AKM_OUT="$(pwd)/$AKM_OUT"; export AKM_OUT ;;
esac
cd "$(dirname "$0")/.." || exit 1
DYLD_LIBRARY_PATH="$RH/lib" R_HOME="$RH" R_LIBS="$LIBS" LC_ALL=en_US.UTF-8 \
    "$RH/bin/exec/R" --vanilla --slave -f tests/jamovi_engine.R --args "$@"
