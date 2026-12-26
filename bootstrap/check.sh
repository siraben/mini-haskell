#!/bin/sh
set -ex
if command -v sha256sum >/dev/null 2>&1; then
    sha256sum -c bootstrap/classy.sha256
else
    shasum -a 256 -c bootstrap/classy.sha256
fi
build/blynn build/classy examples/bignum.hs build/bignum </dev/null >/dev/null
build/blynn build/bignum /dev/null build/bignum.out </dev/null >/dev/null
cmp examples/bignum.expected build/bignum.out
