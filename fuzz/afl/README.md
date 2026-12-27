# Fuzzing with AFL

The programs of the parent directory check random inputs each time the tests
run. Those of this directory are for [AFL](https://aflplus.plus), which looks
for inputs that reach new code. They compare decompress with zlib (through
`camlzip`) and minilzo:

- `afl_inflate`: `De.Inf` and `De.Inf.Ns` on any input. The input is given at
  once, in two pieces, one byte at a time, from a string and from a channel,
  with output buffers of several sizes. The output, the place where the data
  ends, and whether it is valid must be what zlib says.
- `afl_container`: the same for `Gz.Inf`, `Zl.Inf` and `Zl.Inf.Ns`.
- `afl_deflate`: `De.Higher`, `Zl.Higher`, `Gz.Higher` and `De.Def.Ns`, with
  several levels, windows, queues and buffers. zlib must decode what they give.
- `afl_lzo`: `Lzo`, on any input, and on what it and minilzo encode.

`dune runtest` runs them on the files of `corpus/`, without AFL.

## Running AFL

AFL needs an OCaml compiler that instruments the code, and `afl-persistent` to
check many inputs in one process:

    opam switch create afl ocaml-variants.5.4.0+options ocaml-option-afl
    opam install --deps-only -t ./decompress.opam
    opam install afl-persistent
    opam exec -- dune build ./fuzz/afl
    fuzz/afl/afl.sh inflate 600

This runs `afl_inflate` for 10 minutes, and fails if an input crashes it or makes
it hang. These inputs are in `out/default/crashes` and `out/default/hangs`. To
check one again:

    _build/default/fuzz/afl/afl_inflate.exe FILE

Once the bug is fixed, add the file to `corpus/inflate/`.

The workflow `fuzz.yml` does this every week for each program. It goes on from the
inputs that the runs before found.
