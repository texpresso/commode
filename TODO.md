# TODO

## Tags (branch instrument-input-clock)

### The stack of macro calls

The tag of a token is where its characters were written; a token coming
out of a macro body keeps the tag of the definition, and nothing says
which call expanded it. For a backtrace (the macros being expanded, from
which place each was called), each level of the input stack that reads a
token list needs the call site that pushed it.

Options considered:

1. Snapshot the input stack wherever a tag is wanted (when a node is
   made): exact, but costly in time and space on every node.
2. Interned contexts (preferred): pushing a token list with a call site
   gives it `ctx = intern(parent ctx, call tag)`, in a table that grows
   with the input clock (cut back by a backtrack). A token read from a
   level takes that level's `ctx`; nodes carry `(tag, ctx)`: 4 more bytes
   for tagged items, and the whole stack is one lookup away.
3. Only the innermost call site (`text_tag` per input level): cheap, one
   level only.

This belongs with the propagation work: the tags of token lists live in
`mem`.

### Next

- The parents of files are approximate after a lookahead: LaTeX's
  `\usepackage` peeks at the next token (`\@ifnextchar`) and makes the file
  name with `\detokenize`, so the parent of `amsmath.sty` is in the line
  after `\usepackage{amsmath}`. The stack of macro calls would place it.
- The tags of nodes and call sites, then the output (XDV op 250) and the
  renderer.
- Cost: the inference spreads through `info` (which also holds
  pointers) to 88 globals; limiting it would cut the +15-20%.
- The ICU and normalising input paths of the clock are not exercised by
  the corpus.
