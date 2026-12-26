# Rebuilding Classy

Run `make bootstrap` from the repository root. It needs a C compiler, Make,
a POSIX shell, awk and standard Unix utilities. It works offline, even in
a source tarball without Git history or the top-level `classy`. The result
is [ION assembly](https://crypto.stanford.edu/~blynn/compiler/asm.html)
for the VM.

## The path through Classy

Each arrow means “run the preceding program on this source to produce
the next program”. The VM loads the first program with the identity
combinator `I;`. The four small [seed inputs](lynn/README.md) and
the host C toolchain remain part of the bootstrap.

```text
parenthetically → exponentially → practically → singularity.seed
  → singularity → semantically → stringy → binary → algebraically
  → parity.hs → fixity.hs → typically.hs → Lynn's classy.hs
                                            ├─ upstream → barely.hs → raw heap
                                            └─ mini-haskell → bridge.hs
                                                 → classy.hs → classy.hs
```

[stages](stages) lists the inputs after `parenthetically` in execution
order. [build.sh](build.sh) keeps their compiled programs in `build/stages/`.
The last one, `classy.hs.ion`, can compile type classes. Three differences
prevent it from reading this project's [classy.hs](../classy.hs) directly.

* Its lexer skips line comments. The GHC prelude sits in a block comment.
* It supplies `Eq`. Our compiler also assumes `Show`, `Functor`,
  `Applicative` and `Monad`.
* Its arithmetic primitives have ordinary names such as `+`. Our prelude
  defines `(+)` in terms of the primitive `(.+.)`.

[bridge.awk](bridge.awk) takes the four missing declarations from the GHC
prelude, discards the rest of that block and replaces the five arithmetic
aliases with the declarations after the fixities. This changes only the
temporary `build/bridge.hs`. The compiler it defines still implements
mini-haskell's block comments, classes and dotted primitives.

Running `build/bridge.ion` on the untouched source produces `build/classy`.
Running that compiler on the same source produces `build/classy.self`.
The bootstrap fails if these differ. `make check` additionally compares
against the tracked `classy`, compiles [bignum.hs](../examples/bignum.hs)
and checks the complete output for Fibonacci(3000), 70000² and 300!.

## Where the projects diverged

Mini-haskell starts with a separate Git root at `31938da` (2019-11-21).
The evidence points to two different upstream snapshots.

* The compiler retains the primitive `<=`, the `\\C` encoding for right
  sections and the Eq prelude of [Lynn's July 2019 Classy](lynn/classy.hs).
  Upstream [renamed the primitive to intLE](https://github.com/blynn/compiler/commit/4b94ad8)
  on October 26 and [added Ord](https://github.com/blynn/compiler/commit/54d3276)
  two days later. The recovered build uses the last snapshot before that
  rename, [5b0474c](https://github.com/blynn/compiler/tree/5b0474c).
* The VM's static `arena[2][TOP]`, two heaps and copying collector match
  [0dcc534](https://github.com/blynn/compiler/commit/0dcc534) from October 31.
  [6ca5c38](https://github.com/blynn/compiler/commit/6ca5c38) changed how
  upstream allocated those heaps. Mini-haskell kept the static arrays and
  replaced the embedded build sequence with a file-based interface.

The **choice of next compiler** happens at Classy. In the
[OriansJ Makefile](https://github.com/oriansj/blynn-compiler/blob/9e46a8d/Makefile#L79-L92)
`raw_w` runs Typically, `raw_x` runs Classy and `raw_y` starts Barely.
Mini-haskell stays with ION and develops Classy itself. Its first commit
already supports block comments and the expanded class prelude. Later
commits moved the parser to type classes (`5e2089c`) and introduced
Parsec-style handling of input consumption (`6872a08`).

## Replaying the repository history

With a full clone, `make replay` also reconstructs each compiler update
in `build/history/`. [replay.sh](replay.sh) uses Git to read sources and
compare results. No historical binary is used to compile a later stage.

The first committed binary (`12af8d3`, 24,774 bytes) differs from the
24,550-byte fixed point of its accompanying source. Running that binary
on its own source also produced the 24,550-byte program. The exact source
of the larger artifact is unknown. The replay starts with the initial
source, borrowing the four class declarations from `ae85bed`. At that
revision it compiles once without the aliases to introduce the dotted
primitives, then compiles the full source.

The replay matches all seven subsequent binaries byte for byte at
`ae85bed`, `0449ba7`, `de41087`, `5e2089c`, `6872a08`, `1789209` and
`d2f30da`. The final comparison checks the short path against this replay.

## Comparing the upstream trees

`make compare` takes one or both local Git clones. It reads pinned objects
without changing either checkout. Python 3.7+ is needed for this optional
comparison. The Ben Lynn route also runs the pinned `bootsingularity.sh`
with Bash and needs GNU sed as `sed` on PATH.

```sh
make compare ORIANSJ=/path/to/oriansj/blynn-compiler BLYNN=/path/to/blynn/compiler
```

[compare.py](compare.py) uses mini-haskell's VM for every route to isolate
differences in the compiler sources. It compares seed bytes and emitted ION,
including cases where different programs have equal lengths. It leaves the
alternate inputs and programs under `build/compare/`.

| Input or output (bytes) | 2019 | [OriansJ 9e46a8d](https://github.com/oriansj/blynn-compiler/tree/9e46a8d) | [Lynn a1f1c47](https://github.com/blynn/compiler/tree/a1f1c47) |
| --- | ---: | ---: | ---: |
| parenthetically | 335 | 335 | 283 |
| compiled singularity.seed | 4,534 | 4,534 | 3,545 |
| compiled singularity | 4,516 | 4,573 | 3,545 |
| compiled upstream Classy | 19,961 | 20,350 | 20,328 |
| compiled bridge | 28,581 | 28,626 | 28,626 |
| mini-haskell Classy | 28,742 | 28,742 | 28,742 |

**First byte difference.** OriansJ shares all four seed inputs with 2019.
Its first differing generated program is the readable `singularity` stage,
which [reordered definitions](https://github.com/oriansj/blynn-compiler/commit/4334adf)
in 2020. Lynn's newer tree already differs at `parenthetically` and derives
its fourth seed from source. All three paths converge on the first pass
over unmodified mini-haskell. The SHA-256 of the compiler at `d2f30da` is
`ecb1824ff154bc1004d57e593ecdd505e63cf59465ef47f0833e88c0b8fe5179`.
