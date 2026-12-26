# Ben Lynn's bootstrap inputs

These files come from [blynn/compiler at 5b0474c](https://github.com/blynn/compiler/tree/5b0474c55f800a5534c394dd440c0993d0845102)
(2019-10-24). This is the last revision before upstream changed the
`<=` primitive. The inputs through `classy.hs` are unchanged from
[57c7c9e](https://github.com/blynn/compiler/commit/57c7c9eb88b18df6cfafe608052aaf7926713ce5),
which introduced the Eq-based version of Classy.

* `parenthetically`, `exponentially`, `practically` and `singularity.seed`
  contain the bytes of the four C strings in
  [vm.c](https://github.com/blynn/compiler/blob/5b0474c55f800a5534c394dd440c0993d0845102/vm.c#L267-L443),
  in order. Each file is the concatenated, unescaped string without the
  terminating NUL or an extra newline. The last string is named
  `singularity` in C. Its embedded line feeds are character literals.
* `singularity` through `classy.hs` are the nine source files used by
  `rpg()`, copied verbatim. The first is the readable self-hosting
  compiler compiled by the preceding seed.
* [LICENSE](LICENSE) is Ben Lynn's license from
  [3835d63](https://github.com/blynn/compiler/commit/3835d63ebfa6a52ec9d1aba60c3339065ffe0c96).
