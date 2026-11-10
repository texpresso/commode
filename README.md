# commode

commode reads, types and prints C. Its core delimits a *compartment*: a
part of a program, rewritten by a tool, that the rest of the program enters
only through its entry points and that reaches the rest only through its
*primitives*. Its tools rewrite the compartment, as Valgrind's tools
instrument a program. The one tool so far is **retcon**: it makes a
compartment backtrackable (checkpoints and backtracking of its memory),
resumable at a control point, with restorable I/O, and it can tag values
with their place in the input.

TeXpresso's engines, XeTeX and LuaTeX, are made backtrackable with it: they,
their annotations and their checks are in
[texpresso-engines](../texpresso-engines).

## Building and installing

commode is written in OCaml (5.x) and built with dune and Menhir:

    opam install dune menhir pprint grenier
    make                    # dune build
    make test               # dune runtest
    make install PREFIX=... # the binaries in PREFIX/bin, the runtime in
                            # PREFIX/share/commode/runtime

Without `make install`, `_build/install/default` is such a prefix once
built (`dune build @install`).

## What is installed

- `commode`: preprocessed C in, C out (a check of the parser and printer).
- `boundary`: the analysis of a compartment and its rewriting by retcon
  (`-annotations FILE`, `-tags FILE`...).
- `parser`, `typer`, `preprocess`: the stages alone, for tests.
- `share/commode/runtime/retcon_*.{c,h}`: the runtime of retcon, compiled
  with the rewritten code (its trail, resumption, I/O and tags).
- `tools/commode-cc` (not installed): a compiler driver passing sources
  through commode before compiling them, to check that its output is
  equivalent to its input on a whole program (`make CC=commode-cc`).

## Documentation

- [doc/annotations.md](doc/annotations.md): the vocabulary, and the
  annotations that say what the analyses cannot find.
- [STATUS.md](STATUS.md), [TODO.md](TODO.md): where the work stands.

## Credits and license

commode's C parser (`lib/parser`) is derived from the C11 parser of
Jacques-Henri Jourdan and François Pottier,
[C11parser](https://github.com/jhjourdan/C11parser), described in
"A simple, possibly correct LR parser for C11" (ACM TOPLAS, 2017).
Its files keep their copyright notices (Inria, 2016-2017), under the
BSD 3-clause license. They are not involved in commode otherwise.

commode is distributed under the same BSD 3-clause license: see
[LICENSE](LICENSE).
