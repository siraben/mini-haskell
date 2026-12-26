# A compiler for a subset of Haskell to Combinatory Logic
[![Build Status](https://travis-ci.org/siraben/mini-haskell.svg?branch=master)](https://travis-ci.org/siraben/mini-haskell)
## Adapted from the original version by Ben Lynn
This is an elaboration and annotation of [Ben Lynn's Haskell
compiler](https://crypto.stanford.edu/~blynn/compiler/type.html) and
[C VM](https://crypto.stanford.edu/~blynn/compiler/c.html).  The main
aim is to improve upon the compiler, in various layers (see [Future plans](#future-plans)).

## Features
- Valid subset of Haskell!  Code works on GHC as long as you have
  curly braces and delimiters as needed (see `classy.hs`)
- Type inference, type classes, algebraic data types
- Pure! The last function defined should be a function of type `String
  -> String`, which will receive input from stdin and whose output
  will be printed to the console
- VM (~350 SLOC) is written in ANSI C and works on 32 and 64-bit
  systems
- Compiles to combinatory logic (CL), evaluation proceeds via graph
  reduction

## Usage
```
./blynn <binary> <input> <output>
```
Where `binary` is the CL program to run, `input` is the
file whose contents are passed to the program, and `output` is the file
to write the output to.

## Building
Run `make` to build just the VM at `./blynn`. The following command
starts from a 335-byte ION program and builds each compiler in turn.

```sh
make bootstrap
```

This produces `build/blynn` and `build/classy` and checks that the
rebuilt compiler reproduces itself byte for byte. It needs a C compiler,
Make, a POSIX shell, awk and standard Unix tools. It works offline
without GHC or a prebuilt `classy`.

Run `make check` to verify the historical compiler's SHA-256 with
`sha256sum` or `shasum` and run the bignum example. `nix-build` performs the same
checks and installs `bin/blynn` and `share/mini-haskell/classy`.

With a full Git clone, `make replay` rebuilds historical compiler versions.
To compare against a local clone of OriansJ’s blynn-compiler, run
`make compare ORIANSJ=/path/to/blynn-compiler` with Python 3.7 or newer.

### Testing compiler changes

The legacy scripts use `build/classy` and run `make bootstrap` if the
compiler or VM is missing. They require Bash and `timeout` and keep
intermediate programs under `build/`.

- `./check.sh classy.hs` compares two successive compilations.
- `./check_compile.sh classy.hs` compares the second and third compilations
  so that code generation changes can propagate.

## <a name="future-plans">Future plans</a>
### Bootstrapping
- [x] Bootstrap from Ben Lynn’s original Classy compiler

### C runtime
- [ ] Monadic I/O
    - [ ] `putc`, `getc`, filesystems
    - [ ] Combinators should take a continuation, doing I/O then
          passing the result to the continuation
- [ ] Alternate VM in Forth?

### Compiler
Initial phase; parsing and totality, then reduce heap usage.

- [x] Use more typeclasses in this compiler
- [ ] Remove undefined, only use total functions
- [ ] "Don't pay for what you don't use" (only emit code for functions
      referenced from main)
- [ ] Convert to CPS and perform partial evaluation

### Parser
- [x] Rewrite in applicative style with typeclasses
- [x] Add block comments
- [x] Use Parsec-style parsing
- [ ] Better parser error messages
  - [ ] Writer show instance for `Msg`
- [ ] `do` notation
  - [ ] Implement layout parsing, as in [this
paper](https://www.cs.cmu.edu/~ckaestne/pdf/sle12.pdf)

### Types
- [ ] Separation of `Char` and `Int` types
- [ ] Add more types to the standard prelude
- [ ] Allow class constraint in class declaration
      like (`class Functor f => Applicative f where ...`)
- [ ] Multi-parameter typeclasses
- [ ] Dependent/linear types?
