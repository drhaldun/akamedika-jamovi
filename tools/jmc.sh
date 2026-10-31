#!/bin/sh
# jmvtools ships an x86_64 node binary that cannot run on Apple Silicon
# without Rosetta; call the jamovi compiler with the system node instead.
JMC=$(Rscript -e 'cat(system.file("node_modules","jamovi-compiler","index.js",package="jmvtools"))')
exec node "$JMC" "$@"
