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
- The nodes (`INPUT_CLOCK_NODES`, on by default): native words carry a
  tag per UTF-16 unit and their context, written before their glyphs as
  operation 250 (`tools/xdv-strip-tags` removes them; the corpus compares
  stripped outputs). Left:
  - TFM character nodes (one word: only the tag of the plane of `mem`,
    with the tags), rules, pictures, math glyphs (`GLYPH_NODE`);
  - the renderer (texstation's `dvi-render/xdv`), and TeXpresso's own
    reader of XDV (`src/dvi/dvi_interp.c`), which takes 250 for
    TeX--XeT's `begin_reflect`, of one byte: it must learn the new form
    (or the strip happens before it);
  - glyphs, not text, are written (no clusters, without
    `\XeTeXgenerateactualtext`): a renderer maps the runs, over the text,
    to the glyphs by their order, approximately with ligatures;
  - the log and the contexts, to resolve the tags: in the kernel, to be
    served by TeXpresso to the renderer.
- Cost, on stress: 0.535 s without tags, 0.587 s with them (+10%; 1.09 s
  against 1.22 s, +12%, with a checkpoint live), +64 MB. The trail logs
  the tags of an element with its words, the stores into planes are not
  logged (they were +24%). The plane of eqtb is most of the memory (36 MB:
  it covers the tables of the characters, which need no place; only the
  control sequences do).
- The ICU and normalising input paths of the clock are not exercised by
  the corpus.
