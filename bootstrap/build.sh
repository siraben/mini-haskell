#!/bin/sh
# Run from the project root. Every stage takes the previous stage's ION
# as its program, the next source as input, and writes a fresh program.
set -eu

sources=${1:-bootstrap/lynn}
out=${2:-build}
mkdir -p "$out/stages"

compile() {
    echo "$1 + $2 -> $3"
    # EOF declines the VM's interactive prompt.
    build/blynn "$1" "$2" "$3" </dev/null >/dev/null
    # Classy can report a compiler error on its output channel and exit 0.
    if [ "$(tail -c 1 "$3")" != ';' ]; then
        echo "Invalid compiler output in $3" >&2
        head -c 200 "$3" >&2
        echo >&2
        exit 1
    fi
}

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
