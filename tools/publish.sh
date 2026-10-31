#!/bin/sh
# Publishes the committed module source to the public GitHub repository that the
# jamovi library builds from. The source of truth is jamovi/akamedika/ in the
# Akamedika workspace repository (private); the public repository gets one commit
# per published version, authored by the maintainer, and a v<version> tag, so
# neither the workspace history nor its commit e-mail addresses are published.
#   tools/publish.sh                  (commit the module changes first)
#   BODY="extra commit message lines" tools/publish.sh
set -e
cd "$(dirname "$0")/.."
REPO="${REPO:-https://github.com/drhaldun/akamedika-jamovi.git}"
NAME="Haldun Akoğlu"
EMAIL="haldunakoglu@akamedika.com"
VER=$(sed -n 's/^version: //p' jamovi/0000.yaml)
PREFIX=$(git rev-parse --show-prefix)

if [ -n "$(git status --porcelain -- .)" ]; then
    echo "uncommitted changes in $PREFIX: commit them first" >&2
    exit 1
fi
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
git clone -q "$REPO" "$tmp/repo"
find "$tmp/repo" -mindepth 1 -maxdepth 1 ! -name .git -exec rm -rf {} +
# from the top level: in a subdirectory git archive would filter the tree by it
git -C "$(git rev-parse --show-toplevel)" archive --format=tar "HEAD:$PREFIX" | tar -x -C "$tmp/repo"
test -f "$tmp/repo/jamovi/0000.yaml"

cd "$tmp/repo"
git add -A
if git diff --cached --quiet; then
    echo "nothing new to publish (v$VER)"
    exit 0
fi
if git rev-parse -q --verify "refs/tags/v$VER" >/dev/null; then
    echo "v$VER is already published with different content: bump the version" >&2
    exit 1
fi
git -c user.name="$NAME" -c user.email="$EMAIL" commit -q -m "akamedika $VER" ${BODY:+-m "$BODY"}
git tag "v$VER"
git push -q origin HEAD:main
git push -q origin "v$VER"
echo "published v$VER to $REPO"
git log --format='%h %an <%ae> %s' -1
