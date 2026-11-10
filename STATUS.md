# Status (2026-11-04)

The engines of TeXpresso, with their annotations, patches, builds and
checks, are in the repository texpresso-engines (paths
`texpresso-engines/...` below).

The specification of the annotations is in `doc/annotations.md`, which
starts with the vocabulary: commode's core delimits a *compartment*, and
*retcon* is the tool that makes it backtrackable (formerly "the kernel"
and `kernel_*`).

Platforms: this has only been run on **Linux x86-64**, natively, and on
wasm32. It is not shown to work on all major OSes:
- **Variadic primitives.** The thunks exist only for ELF on x86-64 and
  aarch64, plus wasm32. macOS (Mach-O) and Windows would stop with
  `#error` until the thunks are added; that's small.
- **Runtime.** It has Windows and macOS branches (VirtualAlloc, stack
  limits), but they have never been compiled. The aarch64 thunks have
  never run either.

## 1. Results so far

| | Status |
|---|---|
| **TeXpresso's XeTeX** | Backtrackable, resumable, interruptible, with restorable I/O, tagged tokens, macro-call contexts and node tags. Clean on the 6-document corpus with random walks, native and wasm: byte-identical outputs, 0 hash mismatches. |
| **Upstream XeTeX** (TeX Live's web2c `xetexdir`) | **Not attempted.** The LuaTeX work already covers the web2c and kpathsea parts, and the trail annotations mostly carry over (renamed arrays). Porting the input clock patch is the real work: it's written against Tectonic's C, not WEB change files. |
| **LuaTeX 1.27** | Backtrackable, resumable, restorable I/O, native and wasm. Walks clean on hello, long and big100; the wasm DVIs are identical to native. Input clock and tags, native and wasm (texpresso-engines/doc/luatex-clock.md): 99% of big100's glyphs at their character, every place resolved to a text (the lines of `\read`, `\scantokens`, Lua and the terminal included), walks clean with tags, +7–10%; with the macro-call contexts, and the driver's queries, histories of meanings and catcodes, and errors of XeTeX's patch. Not in texpresso.app yet. **No polls**, so a step can't be interrupted partway, which a long Lua callback would need. kpathsea and zlib stay outside behind shims. A new release goes through `texpresso-engines/luatex/import` (texpresso-engines/doc/luatex-import.md), with the clock and the tags: its DVIs are upstream's once their tags are stripped. |

| Feature | XeTeX (TeXpresso) | LuaTeX |
|---|---|---|
| Checkpoints, backtrack, thinning, packing | yes | yes |
| Resume at `big_switch` (stepping) | yes | yes |
| Stop flag (interrupt mid-step) | yes (`main_control`, `get_next`) | no |
| Restorable I/O, deferred commits | yes | yes |
| Tagged tokens (input clock) | yes | yes |
| Macro-call contexts | yes | yes |
| Driver queries (control sequences, catcodes), histories, errors | yes | yes |
| Tags into the output (XDV op 250) | native words and TFM characters (math characters included); not rules | glyphs (math characters included), in the DVI; not rules |
| wasm32 | yes | yes |

**Costs** (native XeTeX, hyperfine medians on stress, tikz, fonts and math):
- Backtracking without a checkpoint: +29–47%. Almost all of it is the
  stamp check on every store.
- A live checkpoint: +4–12% more. It is amortised: stress logs only 82,000
  entries over the whole run.
- Tagged tokens: +12–14%.
- Input clock, macro calls, node tags: about 0–2% each.
- Everything on, with a checkpoint live: **+58–77%** over the stock engine.
- Memory: about +175 MB of fixed overhead.

Use `RETCON_START=1 RETCON_WALKS=-1 RETCON_HASH=0` to time a run with a
checkpoint live. With a checkpoint and the default walks, the driver
typesets the document a second time.

## 2. How TeX-specific is commode?

**The mechanisms are generic C.** No part of commode knows about TeX:
- the C11/GNU front end and printer;
- the boundary analysis (the compartment, its primitives, the interface);
- the trail;
- resumption at a label;
- stop-flag polls;
- the restorable stdio and clock;
- the tag propagation pass;
- the runtime and its allocator.

LuaTeX already shows the reach: it contains Lua 5.3, LPeg, mplib,
FontForge parts and pplib.

**The assumptions shape what it fits**:
- a single-threaded compartment;
- checkpoints only between compartment calls, so the C stack never needs
  restoring;
- no re-entry from primitives;
- deterministic behaviour given the inputs;
- tags only on integers, as one 32-bit value per variable or field.

That fits interpreters and engines, not general applications.

**Where TeX lives:** only in the annotation files and the patches (the
input clock, and the Lua thread state).

## 3. How much annotation is needed?

| | XeTeX | LuaTeX |
|---|---|---|
| Trail directives | 27 lines. 13 matter for correctness; the rest (`array` ×10 listing about 70 arrays, `stack`, `gap`, `snapshot-up-to`) only for speed. | 29 lines. 19 are `alias` lines for the temporary kpathsea/zlib shims, plus 9 `writes` and 1 `untracked`. |
| Tag directives | 7 | — |
| Command line | `-poll ×2 -resume -io` | `-resume -io` |
| Source patches | The input clock (960 lines of diff), which is the feature itself, not instrumentation | Lua thread state (580 lines of diff, for speed), plus 48 lines (a label, an empty ffi, one zeroed array) |

What they enable:
- **`gives`, `writes`, `reads`, `deferred`, `alias`** make backtracking
  correct across the primitives.
- **`array`, `stack`, `gap`, `snapshot`, `transient`, `untracked`** make
  it cheap.
- **The tag annotations** turn the input clock into positions carried
  through the data flow.

## 4. Static versus dynamic checks

**At rewrite time:**
- **Errors:**
  - names that don't resolve: primitives, parameters, variables, struct
    members;
  - `tagged` on a variable that isn't an integer;
  - `field` or `place` on an array not assigned from an allocation;
  - a missing `ambient`.
- **Warnings in the report:**
  - primitives that may write compartment buffers of unknown extent and have
    no annotation. XeTeX has 0; LuaTeX still has 20, including `mkstemp`,
    `zzip_fread` and `png_read_row`.
  - compartment functions passed to primitives as callbacks, which could
    re-enter the compartment.
  - primitive variables.
- **Not checked statically:** the meaning of `gives`, `reads` and
  `deferred`; the liveness claims of `stack`, `gap` and `transient`; the
  sizes given to `writes`.

**With an instrumented build:**
- **Random walks** check the file hashes and the compartment-state hashes at
  every step, and compare the final outputs with the stock engine. They
  catch:
  - unlogged writes;
  - wrong `reads`, `stack` or `gap` claims;
  - missing `gives`;
  - non-determinism.
- **`-tag-check`** catches stores the tag pass missed.
- **The input clock check** verifies that the tags point at the right
  source characters.
- **`RETCON_DUMP`** locates the word that differs.

## 5. Limitations on wasm

- **Node only.** It relies on NODERAWFS; a browser needs a virtual
  filesystem and a way to deliver TeX Live files and fonts.
- **Memory:**
  - 4 GB of wasm memory, with at most 2 GB of arena;
  - about 1.5× native memory (619 MB against 411 MB on math);
  - LuaTeX's big100 with dense checkpoints needs about 3 GB natively,
    which won't fit.
- **Speed:** about 1.3–1.5× slower, and hashing about 2.3× (that only
  matters for checking).
- **One thread:** the stop flag can't be set from another thread unless
  built with pthreads or SharedArrayBuffer. A primitive that polls the
  host would work.
- **Libraries:** no fontconfig, so fonts can't be looked up by name; no
  dlopen, so no Lua C modules; no luaffi.
- **Formats:** the 64-bit formats can't be loaded, so the wasm engine
  makes its own.

## 6. TeXpresso with an in-process instrumented XeTeX, in Emacs

Today TeXpresso forks the engine process to keep snapshots and talks to
it over a pipe. Everything below is a rough estimate for one person, from
what exists now:

| Work | Effort | Notes |
|---|---|---|
| Link the compartment into the driver; checkpoints replace fork; retcon_io served from the editor's buffers | **done** | TeXpresso's `feat/commode-tags` branch, `src/frontend/engine_retcon.c` (`make COMPARTMENT=DIR`, the library from `LIB=DIR texpresso-engines/xetex/build-retcon`). An edit backtracks to the last checkpoint before the offset changed. Stream mode and promised files still use the fork engine. |
| A checkpoint budget, and interruption on keystrokes | ~1 week | Thinning and packing exist; the stop flag is set from the UI thread. |
| Character-accurate positions in the viewer | **done** | `dvi_interp` reads op 250 and reports tagged glyphs; click → character and cursor → glyph replace SyncTeX for the compartment engine (the Emacs protocol carries the column). Ligatures are approximate. |
| Tag coverage for rules and OpenType math | days | Native words and TFM characters (hyphenated words included) carry tags. |
| Completion and go-to-definition | 1–2 weeks | Query at a checkpoint: the hash table and eqtb meanings, with `place` tags giving each definition's source position. LaTeX-level extras (environments, labels) come on top. |
| Emacs: completion-at-point, xref, click in the viewer → character, cursor → glyph | ~1 week | Extends TeXpresso's existing Emacs protocol. |
| Remaining correctness: the context of tokens stored in lists, fonts by name, packaging | ongoing | Listed in TODO.md. |

That's about **6–10 weeks** to a usable first version. The main risks are
the renderer mapping and memory on long documents with many checkpoints.
