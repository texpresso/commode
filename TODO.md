# TODO

## Tags (branch instrument-input-clock)

### The stack of macro calls (done: option 2)

Interned contexts, in the clock patch (`INPUT_CLOCK_CALLS`, on by
default): see xetex-io.c. Left: carrying `ctx` with the nodes (with their
tags), and with the tokens stored in token lists: a token read from a
list has the context of the level reading it, not of where it was
stored (an argument passed through several macros gets the caller's
context of the innermost one).

### Next

- The parents of files are approximate after a lookahead: LaTeX's
  `\usepackage` peeks at the next token (`\@ifnextchar`) and makes the file
  name with `\detokenize`, so the parent of `amsmath.sty` is in the line
  after `\usepackage{amsmath}`. The context of the level of a file
  (the call of `\usepackage`) should place it; not checked yet.
- The tags of nodes and call sites, then the output (XDV op 250) and the
  renderer.
- Cost: the inference spreads through `info` (which also holds
  pointers) to 88 globals; limiting it would cut the +15-20%.
- The ICU and normalising input paths of the clock are not exercised by
  the corpus.
