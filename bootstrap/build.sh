#!/bin/sh
# Run from the project root. Every stage takes the previous stage's ION
# as its program, the next source as input, and writes a fresh program.
set -eu

sources=${1:-bootstrap/lynn}
out=${2:-build}
mkdir -p "$out/stages"

. ./bootstrap/compile.sh

compiler=bootstrap/lynn/parenthetically
for name in exponentially practically singularity.seed; do
    compile "$compiler" "bootstrap/lynn/$name" "$out/stages/$name.ion"
    compiler=$out/stages/$name.ion
done

for name in singularity semantically stringy binary algebraically \
            parity.hs fixity.hs typically.hs classy.hs; do
    compile "$compiler" "$sources/$name" "$out/stages/$name.ion"
    compiler=$out/stages/$name.ion
done

awk -f bootstrap/bridge.awk classy.hs > "$out/bridge.hs"
compile "$compiler" "$out/bridge.hs" "$out/bridge.ion"
compile "$out/bridge.ion" classy.hs "$out/classy"
compile "$out/classy" classy.hs "$out/classy.self"
cmp "$out/classy" "$out/classy.self"
echo "$out/classy reproduces itself"
