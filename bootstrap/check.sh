#!/bin/sh
set -ex
cmp build/classy classy
build/blynn build/classy examples/bignum.hs build/bignum </dev/null >/dev/null
build/blynn build/bignum /dev/null build/bignum.out </dev/null >/dev/null
cmp examples/bignum.expected build/bignum.out
