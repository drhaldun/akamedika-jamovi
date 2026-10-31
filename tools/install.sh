#!/bin/sh
# Builds the module and installs it into jamovi.
#   tools/install.sh                 -> jamovi 28 in /Applications
#   JAMOVI_HOME=/path/to/jamovi.app tools/install.sh
set -e
cd "$(dirname "$0")/.."
HOME_APP="${JAMOVI_HOME:-/Applications/jamovi 28.app}"
python3 tools/fill_po.py
./tools/jmc.sh --install . --home "$HOME_APP"
