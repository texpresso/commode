# Status (2026-11-10)

The TeXpresso engines, together with their annotations, patches, builds, and checks, are in the `texpresso-engines` repository (`texpresso-engines/...` below).

The annotation specification is in [doc/annotations.md](doc/annotations.md), which begins with the vocabulary: commode's core delimits a *compartment*, and *retcon* is the tool that makes it backtrackable (formerly “the kernel” and `kernel_*`).

So far, it has been run natively on **Linux x86-64** and on **wasm32** in Node.js. A proof of concept for Windows exists, but it has not been extensively tested. Nothing equivalent has been done for macOS yet, but it should not pose any major problem.

Thunks for variadic primitives exist only for ELF on x86-64 and aarch64, plus wasm32. The aarch64 thunks have not been run yet.

## 1. Results so far

### XeTeX (builtin)

Backtrackable, resumable, interruptible, with restorable I/O, tagged tokens, macro-call contexts, and node tags. The six-document corpus passes random walks natively and on wasm: outputs are byte-identical, with zero hash mismatches.

### LuaTeX 1.27 (upstream)

Backtrackable and resumable, with restorable I/O, natively and on wasm. Random walks are clean on `hello`, `long`, and `big100`; the wasm DVIs are identical to the native ones.

Input clock and tags also work natively and on wasm ([texpresso-engines/doc/luatex-clock.md](texpresso-engines/doc/luatex-clock.md)). For `big100`, 99% of glyphs are associated with their source character, and every tagged place resolves to source text, including lines from `\read`, `\scantokens`, Lua, and the terminal. Walks are clean with tags, at a cost of +7–10%. Macro-call contexts, driver queries, histories of meanings and catcodes, and errors from XeTeX's patch are also supported. LuaTeX is not yet in `texpresso.app`.

**There are no polls**, so a step cannot be interrupted partway; a long Lua callback would need that capability. kpathsea and zlib remain outside the compartment behind shims.

New imports go through `texpresso-engines/luatex/import` ([texpresso-engines/doc/luatex-import.md](texpresso-engines/doc/luatex-import.md)). They include the clock and tags; their DVIs match upstream's once the tags are stripped.

| Feature                                                         | XeTeX (builtin)                                                       | LuaTeX 1.27                                              |
|-----------------------------------------------------------------|-----------------------------------------------------------------------|----------------------------------------------------------|
| Checkpoints, backtrack, thinning, packing                       | yes                                                                   | yes                                                      |
| Resume at `big_switch` (stepping)                               | yes                                                                   | yes                                                      |
| Stop flag (interrupt mid-step)                                  | yes (`main_control`, `get_next`)                                      | no                                                       |
| Restorable I/O, deferred commits                                | yes                                                                   | yes                                                      |
| Tagged tokens (input clock)                                     | yes                                                                   | yes                                                      |
| Macro-call contexts                                             | yes                                                                   | yes                                                      |
| Driver queries (control sequences, catcodes), histories, errors | yes                                                                   | yes                                                      |
| Tags into the output (XDV op 250)                               | native words and TFM characters (math characters included); not rules | glyphs (math characters included), in the DVI; not rules |
| wasm32                                                          | yes                                                                   | yes                                                      |

**Costs (2026-12: outdated measurements).** The engine has received many optimizations since these measurements were taken, so the figures below are representative rather than current. They are native XeTeX hyperfine medians on `stress`, `tikz`, fonts, and math:

- Backtracking without a checkpoint: +29–47%. Almost all of it is the stamp check on every store.
- A live checkpoint: +4–12% more. This cost is amortised: `stress` logs only 82,000 entries over the whole run.
- Tagged tokens: +12–14%.
- Input clock, macro calls, node tags: about 0–2% each.
- Everything on, with a checkpoint live: **+58–77%** over the stock engine.
- Memory: about +175 MB of fixed overhead.

Use `RETCON_START=1 RETCON_WALKS=-1 RETCON_HASH=0` to time a run with a checkpoint live. With a checkpoint and the default walks, the driver typesets the document a second time.

## 2. How TeX-specific is commode?

The mechanisms are generic C. No part of commode knows about TeX:

- the C11/GNU front end and printer;
- the boundary analysis (the compartment, its primitives, the interface);
- the trail;
- resumption at a label;
- stop-flag polls;
- the restorable stdio and clock;
- the tag propagation pass;
- the runtime and its allocator.

LuaTeX already demonstrates the reach: it contains Lua 5.3, Lua 5.4 with GenGC, LPeg, mplib, parts of FontForge, and pplib.

The assumptions limit what it fits:
- a single-threaded compartment;
- checkpoints only between compartment calls, so the C stack never needs restoring;
- no re-entry from primitives;
- deterministic behaviour given the inputs;
- tags only on integers, as one 32-bit value per variable or field.

That fits interpreters and engines, not general applications.
TeX-specific logic lives only in the annotation files and patches (the input clock and the Lua thread state).

## 3. How much annotation is needed?

*The counts below are slightly outdated, but remain representative.*

|                  | XeTeX                                                                                                                                      | LuaTeX                                                                                                     |
|------------------|--------------------------------------------------------------------------------------------------------------------------------------------|------------------------------------------------------------------------------------------------------------|
| Trail directives | 27 lines. 13 matter for correctness; the rest (`array` ×10, listing about 70 arrays; `stack`; `gap`; `snapshot-up-to`) are only for speed. | 29 lines: 19 `alias` lines for the temporary kpathsea/zlib shims, plus 9 `writes` and 1 `untracked`.       |
| Tag directives   | 7                                                                                                                                          | —                                                                                                          |
| Command line     | `-poll` ×2, `-resume`, `-io`                                                                                                               | `-resume`, `-io`                                                                                           |
| Source patches   | The input clock (960 lines of diff), which is the feature itself, not instrumentation                                                      | Lua thread state (580 lines of diff, for speed), plus 48 lines (a label, an empty `ffi`, one zeroed array) |

These annotations enable:

- **`gives`, `writes`, `reads`, `deferred`, and `alias`** make backtracking correct across the primitives.
- **Performance annotations**—`array`, `stack`, `gap`, the snapshot annotations, `transient`, and `untracked`—make backtracking cheaper.
- **The tag annotations** turn the input clock into positions carried through the data flow.

## 4. Static and dynamic checks

### At rewrite time

**Errors:**

- names that don't resolve: primitives, parameters, variables, struct members;
- `tagged` on a variable that isn't an integer;
- `field` or `place` on an array not assigned from an allocation;
- a missing `ambient`.

**Warnings:**

- primitives that may write compartment buffers of unknown extent and have no annotation. XeTeX has none; LuaTeX still has 20, including `mkstemp`, `zzip_fread`, and `png_read_row`;
- compartment functions passed to primitives as callbacks, which could re-enter the compartment;
- variables belonging to primitives.

**Not checked statically:** the meaning of `gives`, `reads`, and `deferred`; the liveness claims of `stack`, `gap`, and `transient`; the sizes given to `writes`.

### With an instrumented build

- **Random walks** check the file hashes and compartment-state hashes at every step, and compare the final outputs with the stock engine. They catch:
  - unlogged writes;
  - wrong `reads`, `stack`, or `gap` claims;
  - missing `gives`;
  - non-determinism.
- **`-tag-check`** catches stores the tag pass missed.
- **The input clock check** verifies that the tags point to the correct source characters.
- **`RETCON_DUMP`** locates the word that differs.

## 5. Limitations on wasm

- **Node only.** It relies on NODERAWFS; a browser needs a virtual filesystem and a way to deliver TeX Live files and fonts.
- **Memory:**
  - 4 GB of wasm memory, with at most 2 GB of arena;
  - about 1.5× native memory (619 MB against 411 MB on math);
  - LuaTeX's `big100` with dense checkpoints needs about 3 GB natively, which won't fit.
- **Speed:** about 1.3–1.5× slower, and hashing about 2.3× (that only matters for checking).
- **One thread:** the stop flag can't be set from another thread unless built with pthreads or SharedArrayBuffer. A primitive that polls the host would work.
- **Libraries:** no fontconfig, so fonts can't be looked up by name; no `dlopen`, so no Lua C modules; no luaffi.
- **Formats:** the 64-bit formats can't be loaded, so the wasm engine makes its own.
