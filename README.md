# Commode

Commode rewrites a C program. It operates on a *compartment*: a part of a program that can be entered only through specific entry points and that can reach the rest of the program only through specified *primitives*. The tools rewrite the compartment, just as Valgrind tools instrument a program.

The only tool implemented so far is **retcon** (see [Retroactive continuity](https://en.wikipedia.org/wiki/Retroactive_continuity)), which makes a compartment backtrackable. Memory is checkpointed, side-effects are virtualized (notably via restorable I/O), and execution can be resumed at specific control points.

Retcon also supports tagging: values can be tagged, and those tags are propagated through computations and copies of values, implementing a simple form of dynamic taint analysis.

The TeXpresso engines XeTeX and LuaTeX are made backtrackable with retcon. The engines, their annotations, and their checks are in [texpresso-engines](https://github.com/texpresso/texpresso-engines).

## AI-assisted development

This repository was developed with AI assistance. We apologize to users who prefer to avoid AI-assisted tools. We ask contributors to use AI responsibly.

## Installation

Commode requires OCaml 5.x and can be installed with opam. If no opam switch exists yet, create one:

```sh
opam switch create 5.5.2
```

To install directly from the GitHub repository:

```sh
opam pin add https://github.com/texpresso/commode.git
```

To install from a local checkout instead, run this command from the checkout’s root directory:

```sh
opam pin add commode .
```

This installs the `commode` binary in the switch (`$(opam var bin)`) and retcon's runtime in `$(opam var commode:share)/runtime`, which the engines expect at that location.

For development:

```sh
make       # dune build
make test  # dune runtest
```

## Commands and components

All commands are sub-commands of the single `commode` binary:

- `commode preprocess`: preprocess C and inspect or incrementally edit macro expansions.
- `commode parse`: parse preprocessed C and print its syntax tree.
- `commode elaborate`: preprocess, parse and type-check C, then print the elaborated representation.
- `commode rewrite`: elaborate C and print self-contained C source to compile again.
- `commode redirect-io`: the same rewriting for a unit outside a compartment, with stdio and clock calls redirected to retcon's restorable I/O.
- `commode boundary`: analyze a compartment and its rewriting by retcon (`-annotations FILE`, `-tags FILE`, etc.).

Use `commode -help` for the command list and `commode COMMAND -help` for a command's options. The first four commands expose the front-end stages; `rewrite`, `redirect-io`, and `boundary` are the source and compartment rewriting operations.

- `share/commode/runtime/retcon_*.{c,h}`: retcon's runtime, compiled with the rewritten code; it provides the trail, resumption, I/O, and tags.
- `tools/commode-cc` (not installed): a compiler driver that passes sources through `commode rewrite` before compiling them, to check that its output is equivalent to its input for a whole program (`make CC=commode-cc`).

## Documentation

- [doc/annotations.md](doc/annotations.md): the vocabulary, and the annotations that specify what the analyses cannot determine.
- [STATUS.md](STATUS.md), [TODO.md](TODO.md): the current state and planned work.

## Credits and license

Copyright © 2026 Frédéric Bour.

Commode's C parser (`lib/parser`) is derived from the C11 parser by Jacques-Henri Jourdan and François Pottier, [C11parser](https://github.com/jhjourdan/C11parser), described in “A simple, possibly correct LR parser for C11” (ACM TOPLAS, 2017). These files retain their original copyright notices (Inria, 2016–2017) and remain under the BSD 3-clause license.

Commode is distributed under the same BSD 3-clause license; see [LICENSE](LICENSE).
