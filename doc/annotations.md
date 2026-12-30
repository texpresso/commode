# The annotations of commode

**Vocabulary.** commode is a core and rewriting tools, as Valgrind is a core
and its tools. The core parses, types and prints C, and delimits a
*compartment*: a part of a program, rewritten by a tool, that the rest of
the program enters only through its entry points and that reaches the rest
only through its *primitives* (section 1). The core generates the
primitives' header and the compartment's interface (`compartment.h`, with
its `compartment_set_X` setters). *retcon* is the tool that makes a
compartment backtrackable: its trail, its resumption, its restorable I/O
and its tags; its runtime is `runtime/retcon_*.c`, its names start with
`retcon_`, and its settings with `RETCON_` (`RETCON_WALKS`...). Other tools
will have names of their own.

commode's `boundary` with retcon makes the compartment
backtrackable, resumable and, optionally, tag-carrying. What its analyses
find is the default; the annotations say what they cannot find. The
analyses never trust an annotation that names something absent: the names
are resolved against the program, and an unknown name is an error.

The annotations are given in three places:

1. the command line of `commode boundary`: what the compartment is, and its control
   points (section 1);
2. a file of trail annotations, `-annotations FILE` (section 2): what the
   primitives do with the memory of the compartment, and how to log its state;
3. a file of tag annotations, `-tags FILE` (section 3): which values carry
   tags, and where the tags come from.

Small source changes are sometimes needed too, through the runtime's
interface (section 4). The sections end with what is checked, and when.

## 0. Lexical structure of the files

- The files are line based. A `#` starts a comment, to the end of the line.
- A line is a directive followed by its arguments, separated by blanks.
  Blank lines are ignored.
- The names are C identifiers of the compartment: functions, variables, struct
  tags. They are not types, and not macros, since the files are read after
  preprocessing.
- A parameter `PARAM` is the name of the parameter in the prototype seen
  by the compartment. It can also be `@N`, the Nth parameter counting from 1,
  for the prototypes without names (musl's, for example).
- A `PATH` is a member path, with members separated by dots (`b32.s1`).
- A malformed line is an error, reported as `FILE:LINE: invalid annotation`.

Grammar:

```
file       ::= { line }
line       ::= [ directive ] [ "#" comment ] "\n"

(* trail annotations, -annotations *)
directive  ::= "gives"    PRIM PARAM { PARAM }
             | "writes"   PRIM PARAM SIZE
             | "reads"    PRIM PARAM { PARAM }
             | "deferred" PRIM { PRIM }
             | "undone"   PRIM PRIM
             | "alias"    PRIM FUNC
             | "array"    VAR { VAR }
             | "stack"    VAR TOP
             | "gap"      VAR LO HI
             | "snapshot" VAR { VAR }
             | "snapshot-up-to" BYTES
             | "transient" VAR { VAR }
             | "untracked" TAG { TAG }
SIZE       ::= INTEGER | PARAM | "string"
PARAM      ::= IDENT | "@" INTEGER

(* tag annotations, -tags *)
directive  ::= "ambient" VAR
             | "tagged"  VAR { VAR }
             | "field"   VAR [ PATH ]
             | "place"   VAR PATH
             | "sparse"  VAR { VAR }
             | "outside" FUNC { FUNC }
PATH       ::= IDENT { "." IDENT }
```

## 1. The compartment and its control points (command line)

`commode boundary [OPTIONS] UNITS... [-outside UNITS...]`

| Option | Meaning |
|---|---|
| `UNITS` before `-outside` | The compartment: its translation units, with their preprocessor flags (`-I`, `-D`, `-reset-flags` between groups). |
| `-outside UNITS` | Units outside the compartment that call it: the driver, rewritten to reach the compartment only through its interface. |
| `-entry NAME` | An entry point of the compartment. By default, the symbols that the outside uses. |
| `-poll FUNC` | FUNC may run for an unbounded time: it polls the stop flag. A call interrupted by the flag jumps back to the entry point, which returns. |
| `-resume FUNC:LABEL` | The compartment yields at LABEL in FUNC, and resumes there at its next call. The functions on the path from the entry point are made resumable. Copies are made for their other callers (`NAME__plain`). |
| `-io` | The stdio and clock calls of the compartment go to the restorable I/O of the runtime (`runtime/retcon_io.c`). It keeps in-memory files that backtrack with the compartment, and commits them to disk when no checkpoint is live. |
| `-trail FILE.c` | Log the mutations of the compartment, and write the registration of its state. |
| `-tags FILE`, `-tag-check` | Carry tags (section 3), and check them dynamically. |
| `-target T`, `-cc-system-dirs CC` | The ABI (`x86_64-linux`, `wasm32-emscripten`...) and the system headers of the compiler. |
| `-header`, `-defaults`, `-interface`, `-report` | Outputs: the primitives, their default C definitions, the interface for the outside (compartment variables as const, with `compartment_set_X` setters), and the report. |

A *primitive* is a function or variable used by the compartment but defined
outside it. Its calls are renamed `prim_X`, so that a driver can replace
them. The compartment must not be re-entered from a primitive. Compartment
functions passed to primitives as callbacks are listed in the report.

## 2. Trail annotations (`-annotations FILE`)

Without annotations, every store that may reach the compartment's memory (its
variables and the blocks it allocates) is logged before it happens, once
per checkpoint and word. A primitive's pointer arguments are logged on
the same terms: the pointee is logged when it is complete and is not a
buffer (`char *`, `void *`). Buffers whose extent is unknown are listed in
the report.

### 2.1 Primitives: correctness

These are needed whenever a primitive's behaviour differs from that
default. Without them, a backtrack can restore too little or free too
much.

- **`gives PRIM PARAM...`**: the blocks passed as these parameters leave
  the compartment, because PRIM frees or keeps them. Backtracking does not free
  them. Example: `gives createLayoutEngine language`.
- **`writes PRIM PARAM SIZE`**: PRIM writes at most SIZE bytes through
  PARAM, and those bytes are logged before the call. SIZE is one of:
  - a number;
  - another parameter, whose argument must have no side effects;
  - `string`, the length of the string with its terminating zero.

  Examples: `writes ttstub_input_read data len`, `writes read @2 @3`.
- **`reads PRIM PARAM...`**: PRIM does not write through these parameters,
  so nothing is logged for them. This saves time, and also covers pointers
  that are not to the compartment's memory.
- **`deferred PRIM...`**: the calls of PRIM cannot be undone, because they
  free or close objects of the outside. While a checkpoint is live, they
  are queued, made once no checkpoint is live any more, and dropped if a
  backtrack cancels them. They must be statement calls, with at most 4
  integer or pointer arguments.
- **`undone PRIM DESTRUCTOR`**: PRIM makes an object of the outside and
  returns a pointer to it. If a backtrack undoes the call, the
  compartment's references to the object are undone with it, so the
  runtime destroys it by calling DESTRUCTOR, a primitive of one pointer
  parameter, with it. Without this, every backtrack past the call leaks
  the object. Example: `undone createLayoutEngine deleteLayoutEngine`.
- **`alias PRIM FUNC`**: the compartment's calls of PRIM become calls of FUNC,
  of the same type. Use it for the allocators of an outside library
  (`alias xmalloc malloc`), so that the blocks are the compartment's and are
  allocated by the runtime. Use it also for shims, such as kpathsea's file
  functions over the restorable I/O.

### 2.2 State: performance and precision

These change how state is saved, not what is saved. A wrong one is a
correctness bug, which the dynamic checks find (section 5).

- **`array VAR...`**: VAR is a pointer of the compartment's state, to an array
  stored into as `VAR[i]` (or its members). A store logs the whole element
  once per checkpoint, and checks its stamp inline, through a cache of
  the block, without looking the address up.
- **`stack VAR TOP`**: like `array`, but the elements at index TOP and
  above are dead wherever a checkpoint can be taken (between the calls,
  and at the polls). Their first store after a checkpoint is not logged,
  and the hash skips them. This is only valid when every push stores, and
  then raises TOP, with no poll in between. TeX's own stacks do not
  qualify, because they write above their top before raising it.
- **`gap VAR LO HI`**: the elements strictly between LO and HI are dead,
  and the gap only shrinks. Their stores are not logged, and the hash
  skips them (TeX's `mem` between `lo_mem_max` and `hi_mem_min`).
- **`snapshot VAR...`**, **`snapshot-up-to BYTES`**: these variables, or
  all the variables of at most BYTES bytes, are copied at each checkpoint
  instead of having their stores logged.
- **`transient VAR...`**: the value of VAR is dead between the compartment
  calls, because it is always set before it is read. It is not logged,
  restored or hashed (static scratch buffers, for example).
- **`untracked TAG...`**: stores into structs with these tags are not
  logged. Their blocks must be *volatile* (section 4), copied whole at
  each checkpoint. This is for the thread state of an interpreter:
  `lua_State`, `CallInfo` and the Lua stack.

## 3. Tag annotations (`-tags FILE`)

A tag is 32 bits carried along the data flow of integer values. Tagged
variables have shadows (`v__tag`), tagged parameters get trailing tag
parameters, tagged results go through `retcon_tag_ret`, and tagged fields
of arrays have tag planes (`retcon_tags__VAR`). What is tagged is the
closure of the annotations over copies, arithmetic, direct calls and
returns, found by a fixpoint over the compartment. A store takes the tag of its
value: the first tagged operand, or the ambient tag.

- **`ambient VAR`**: the default tag, a variable of the compartment (TeX's
  `cur_tag`, the place of the last character read). Exactly one is
  required.
- **`tagged VAR...`**: integer variables that carry tags
  (`cur_tok cur_cs cur_chr cur_cmd`).
- **`field VAR PATH`**: the field PATH of the elements of the array VAR
  points to is tagged (`field mem b32.s0`: the tokens of token lists).
  Without PATH, the elements themselves, integers (`field hu`: the
  characters of a word being hyphenated).
  VAR must be assigned only from allocations, which also allocate the
  plane.
- **`place VAR PATH`**: like `field`, but the tag stored is that of the
  element's index (the place where a control sequence was defined), and
  reading the field gives no tag. `retcon_tag_at(lvalue)` reads it.
- **`sparse VAR...`**: the plane of VAR is allocated in chunks, for large
  arrays that are tagged at only a few places (eqtb).
- **`outside FUNC...`**: compartment functions called by code the pass does not
  see, such as C++ objects linked as they are. Their signatures are left
  untagged.

Only integers are tagged. Functions used through pointers, by the outside,
or variadic, keep their signatures. A tagged variable whose address is
passed to a call gets a fresh tag after the call.

## 4. Source-level hooks

These are calls made in the sources, or in a patch, when an annotation is
not enough:

- `retcon_trail_volatile(p)` registers a volatile block, copied at each
  checkpoint (used with `untracked`). The Lua patch wraps it as
  `luai_volatile`.
- `retcon_tag_of(x)` is the tag of `x`, and `retcon_tag_at(lv)` is the
  tag of a place. Without `-tags`, define them as the ambient tag.
- `retcon_tag_with(x, t)` is `x` with the tag `t`, for a store that
  should not take the tag of its value. Without `-tags`, define it as `x`.
- `retcon_trail_checkpoint`, `_backtrack`, `_release`, `_drop`, `_stop`,
  `_exited`, and `retcon_io_*` form the driver's interface
  (`runtime/retcon_trail.h`, `runtime/retcon_io.h`).

## 5. What is checked

### Statically, at rewrite time

| Check | Result |
|---|---|
| A name that is not a primitive, parameter, compartment variable, struct member, or integer variable (for `tagged`) | error |
| `field`/`place` on a variable not assigned from an allocation | error |
| Missing `ambient` | error |
| Primitives that may write buffers of unknown extent, with no annotation | warning in the report (LuaTeX: 20, such as `mkstemp`, `zzip_fread`, `png_read_row`; XeTeX: 0) |
| Compartment functions passed to primitives (callbacks: possible re-entry) | listed in the report |
| Primitive variables, reached through accessors | listed in the report |
| Variadic primitives without a prototype, on a target without thunks | `#error` in the generated primitives |
| Unannotated pointers into incomplete types | not logged; listed as buffers |

What is not checked statically:
- the semantics of `gives`, `reads` and `deferred`;
- the liveness claims of `stack`, `gap` and `transient`;
- the completeness of `writes` for primitives whose pointer parameters
  are typed (logged by default, possibly too little);
- the sizes given to `writes`.

### Dynamically, with an instrumented build

- **Random walks.** The driver (`texpresso-engines/xetex/build-retcon`,
  `texpresso-engines/luatex/walk.c`) runs the document in steps. After each step it
  records two hashes: one of the files, and one of the compartment's state,
  independent of addresses (pointers as allocation identity plus offset).
  It then backtracks to random checkpoints and replays, comparing the
  hashes at every step, and compares the final outputs with an
  uninstrumented engine. This catches:
  - unlogged writes, such as a missing `writes`, or a wrong `reads`, `stack`
    or `gap`;
  - undone frees, such as a missing `gives`;
  - non-determinism.

  `RETCON_DUMP` and `RETCON_DUMP_SERIALS` locate the region and the word
  that differ.
- **`-tag-check`.** Values are tagged with a hash of themselves, checked
  at each read of a tagged place. A store the pass did not see leaves a
  stale tag, and is counted.
- **The input clock check** (`texpresso-engines/xetex/input-clock-check`). The tags of a
  trace are mapped back to the source text, and must point at the
  characters that produced each token.
- **Statistics** (`RETCON_STATS`), allocation traces
  (`RETCON_ALLOC_TRACE`, with `-DRETCON_TRAIL_STATS`), and
  `RETCON_WALKS=-1` for timings of the first run.

## 6. The annotations in use

| | TeXpresso's XeTeX | LuaTeX 1.27 |
|---|---|---|
| Trail directives | 28 (1 gives, 7 writes, 3 reads, 2 deferred, 1 undone, 1 transient, 1 stack, 1 gap, 1 snapshot-up-to, 10 array listing ~70 arrays) | 29 (19 alias for the kpathsea/zlib shims, 9 writes, 1 untracked) |
| Of which needed for correctness | 14 (gives, writes, reads, deferred, undone, transient) | 28 (alias, writes) |
| Tag directives | 7 | 3 (texpresso-engines/luatex/luatex.tags: ambient, tagged, the tokens of `fixmem`) |
| Command line | `-poll main_control -poll get_next -resume main_control:big_switch -io` | `-resume main_control:big_switch -io` |
| Source patches | input clock: ~960 lines of diff, the feature itself, not instrumentation | lua53.patch (580 lines of diff: volatile thread state, TValues copied without padding), luatexdir.patch (48: label, empty ffi, a zeroed array); luatex-input-clock.patch (the input clock, with `CLOCK=1`/`TAGS=1`) |
