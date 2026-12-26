#!/bin/sh
# Reconstruct the compiler updates from Git, using the blobs only as oracles.
set -eu
. ./bootstrap/compile.sh
out=build/history
mkdir -p "$out"
git show 12af8d3:classy.hs > "$out/12af8d3.hs"
git show ae85bed:classy.hs > "$out/ae85bed.hs"

# The initial compiler already uses four classes that Lynn's lacks.
# Take their declarations from the next revision's GHC prelude.
{
    sed -n '/^infix/p' "$out/12af8d3.hs"
    sed -n '/^class Show /,/^class Monad /p' "$out/ae85bed.hs"
    sed -n '/^undefined = undefined;/,$p' "$out/12af8d3.hs"
} > "$out/initial-bridge.hs"
compile build/stages/classy.hs.ion "$out/initial-bridge.hs" "$out/initial-bridge"
compile "$out/initial-bridge" "$out/12af8d3.hs" "$out/12af8d3"
compile "$out/12af8d3" "$out/12af8d3.hs" "$out/initial.self"
cmp "$out/12af8d3" "$out/initial.self"
git show 12af8d3:classy > "$out/initial.committed"
if ! cmp -s "$out/12af8d3" "$out/initial.committed"; then
    echo "12af8d3 reproduces itself but differs from the first committed binary"
fi

# ae85bed renames the primitives. Teach that change to the old compiler
# before asking it to process the aliases that use the new names.
sed '/^(.) = (\..\.);$/d' "$out/ae85bed.hs" > "$out/arithmetic.hs"
compile "$out/12af8d3" "$out/arithmetic.hs" "$out/arithmetic"
compiler=$out/arithmetic
for rev in ae85bed 0449ba7 de41087 5e2089c 6872a08 1789209 d2f30da; do
    git show "$rev:classy.hs" > "$out/$rev.hs"
    compile "$compiler" "$out/$rev.hs" "$out/$rev"
    git show "$rev:classy" > "$out/expected"
    cmp "$out/expected" "$out/$rev"
    echo "$rev matches"
    compiler=$out/$rev
done
cmp "$compiler" build/classy
