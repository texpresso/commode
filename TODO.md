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
  operation 250 (`texpresso-engines/tools/xdv-strip-tags` removes them; the corpus compares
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
  - the log and the contexts, to resolve the tags: in the compartment, to be
    served by TeXpresso to the renderer.
- Cost, on stress: 0.535 s without tags, 0.587 s with them (+10%; 1.09 s
  against 1.22 s, +12%, with a checkpoint live), +64 MB. The trail logs
  the tags of an element with its words, the stores into planes are not
  logged (they were +24%). The plane of eqtb is most of the memory (36 MB:
  it covers the tables of the characters, which need no place; only the
  control sequences do).
- The ICU and normalising input paths of the clock are not exercised by
  the corpus.

## Memory of the runtime

- Native: the arena, its shadow and tables, the trail and the spill are
  reserved, then committed in steps of 2 MB as they grow (mmap PROT_NONE
  and mprotect; VirtualAlloc reserve and commit on Windows, untested),
  with a hint for huge pages on Linux; no overcommit assumed. The C stack's
  span is taken from a frame at the first allocation (Windows:
  GetCurrentThreadStackLimits). Left: the hash still reads
  /proc/self/maps for the span of the addresses (with a fallback);
  RLIMIT_AS limits make the reservation fail.
- wasm32 (Emscripten, run by node): texpresso-engines/tools/wasm/build-libs (graphite2 and
  HarfBuzz from LuaTeX's tree, Emscripten's ports), texpresso-engines/tools/wasm/build-texpresso
  (the stock engine: the same outputs as native on the corpus, 0.63 s
  against 0.46 s on stress), then `WASM=DIR texpresso-engines/xetex/build-retcon`
  or `WASM=DIR texpresso-engines/xetex/corpus/check` (commode -target wasm32-emscripten).
  The runtime is the allocator of the program (RETCON_TRAIL_HEAP): the
  arena from the break of the memory, its tables moved up when it doubles,
  the outside in slabs of its own (malloc), the trail and the spill in
  segments of 1 and 4 MB; the compartment's runs of slabs are logged in order,
  and those a backtrack undoes are cut again in the same order (the same
  addresses in a replay, whatever the outside did). The state bits are
  logged by index (BITS entries), not by address. Words of 32 bits are
  hashed in pairs when neither can be a pointer; in the range of the arena,
  a word that is not into a block of the compartment is foreign.
  Cost: math, walks without hashing, 0.69 s against 0.43 s native; with
  the hashes of the walks, 21 s against 9 s. Left:
  - memory: the arena grows by a quarter (it doubled: 1 GB on
    simple.tex); the large blocks the compartment frees while a checkpoint is
    live stay on their size class (given back otherwise); the files the
    compartment writes are in memory (the traces of the clock check, of
    hundreds of MB, go to the disk directly);
  - a browser: the files (no NODERAWFS), the format, the environment.
- LuaTeX on wasm32: texpresso-engines/luatex/build-wasm-libs (kpathsea, pplib,
  zziplib, zlib, libpng and web2c's lib from the members of the native
  archives, against the build's headers with SIZEOF_LONG and SIZEOF_VOID_P
  of 4), then `WASM=DIR texpresso-engines/luatex/build-retcon` and `WASM=1
  texpresso-engines/luatex/check`. The format is made by the compartment (the 64-bit one
  cannot be loaded: its Lua bytecode and sizes); the shim of zlib writes
  it through a temporary file copied to the virtual handle at gzclose.
  The functions returning twice (setjmp...) are not wrapped by boundary:
  a wrapper's frame is gone when they return again (natively, the wrapper
  was a tail call). musl's prototypes have no parameter names: the
  annotations name them by position (`@2`). The compartment is compiled with
  its automatic variables zeroed (-ftrivial-auto-var-init=zero): on
  wasm32 the unions passed by value are on the stack, and LuaTeX stores
  the half-set sa_tree_item of its locals (the other half differed in the
  replays, with what the outside left there). The variadic primitives
  are thunks calling the function with their va_list, through a pointer
  hidden from the compiler (a cast of the function itself passed the
  va_list as one more variable argument: open's mode was wrong).

## Freeing token lists (XeTeX)

On stress, plain TeX 0.410 s; with the free lists of texpresso-engines/xetex/patches/*-free.patch:
chains (texstation's) 0.366 s, cursor 0.364 s, tails 0.366 s; with the
trail and the tags 0.600 s against 0.748, 0.572, 0.568 (a store costs more
than a read in the transformed compartment: the chains add two per
allocation). The gap of mem (texpresso-engines/xetex/xetex.trail) logs 90% fewer
words; with the cursor, 1.142 s against 1.230 s with a checkpoint live.
Left: pick one into the default ENGINE_PATCH; what the live checkpoint
still costs (the checks of the stamps?).

## Idea: a CPS translation (as Kerneis's CPC)

Not planned; noted 2026-12-20. A tool translating a compartment into
continuation-passing style, as Kerneis and Chroboczek's CPC (Continuation
Passing C) does for threaded C.

**What exists.** `-resume FUNC:LABEL` (lib/trail/resume.ml) is a narrow case
of it: one chain of calls, each function with a single call site, no
recursion, one thread. The functions of the chain return when the
compartment yields and jump back to their resume point at the next call; the
locals that may be live there become statics, saved by the trail; the other
callers get `NAME__plain` copies.

**What CPC would add:**

| CPC step | commode today |
|---|---|
| The CPS functions: those that can reach a suspension point | the call graph, walked for one chain; CPC checks `cps` annotations, commode could infer them |
| Normalisation: calls out of expressions, loops as gotos | missing (commode keeps close to the source; CPC relied on CIL's lowering): the largest part |
| Splitting functions at each suspension point into tail calls | missing (`resume` re-enters through a jump) |
| Lambda-lifting: the live locals as parameters of the continuation | partly: locals to statics, chosen by where they are declared, not by a liveness analysis |
| Boxing of the address-taken locals (on the heap), which the correctness of lambda-lifting needs | missing |
| Continuation frames, in a buffer per thread | missing: they would replace the statics, for recursion and several threads |

Reused as they are: the C front end and its types, the call graph, the
rewriting and the printer.

**The new part: CPS with the trail.** retcon assumes checkpoints only between
compartment calls, so that the C stack never needs restoring. Code in CPS
has no C stack: its continuations are data. With their frames in memory the
trail tracks, backtracking restores the control state with the data:
checkpoints in the middle of a computation, and backtrackable green threads,
without the restrictions of `-resume`. (No known system combines the two.)

**Hard, as in CPC:** `setjmp`/`longjmp` across CPS functions; variadic CPS
functions; `alloca`; calls through function pointers (CPS in the type, as
CPC); non-CPS primitives calling back into CPS code (commode already assumes
no re-entry from primitives, so it can detect them).

**Cost:** a frame pushed at every CPS call, on all the code that can reach a
suspension point: cheap for event-driven code (CPC's target), expensive when
the suspension points are below hot loops (in TeX, reading input is below
the tokenizer, so most of the core would become CPS; and in LuaTeX,
suspending inside a Lua callback would need Lua itself translated).
TeXpresso does not need it: its engines stay synchronous (JSPI, or the
SharedArrayBuffer fallback).
