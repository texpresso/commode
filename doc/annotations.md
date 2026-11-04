# The annotations of commode

commode's `boundary` makes a delimited part of a C program, the *kernel*,
backtrackable, resumable and, optionally, tag-carrying. What its analyses
find is the default; the annotations say what they cannot find. The
analyses never trust an annotation that names something absent: the names
are resolved against the program, and an unknown name is an error.

The annotations are given in three places:

1. the command line of `boundary`: what the kernel is, and its control
   points (section 1);
2. a file of trail annotations, `-annotations FILE` (section 2): what the
   primitives do with the memory of the kernel, and how to log its state;
3. a file of tag annotations, `-tags FILE` (section 3): which values carry
   tags, and where the tags come from.

Small source changes are sometimes needed too, through the runtime's
interface (section 4). The sections end with what is checked, and when.

## 0. Lexical structure of the files

- The files are line based. A `#` starts a comment, to the end of the line.
- A line is a directive followed by its arguments, separated by blanks.
  Blank lines are ignored.
- The names are C identifiers of the kernel: functions, variables, struct
  tags. They are not types, and not macros, since the files are read after
  preprocessing.
- A parameter `PARAM` is the name of the parameter in the prototype seen
  by the kernel. It can also be `@N`, the Nth parameter counting from 1,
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

## 1. The kernel and its control points (command line)

`boundary [OPTIONS] UNITS... [-outside UNITS...]`

| Option | Meaning |
|---|---|
| `UNITS` before `-outside` | The kernel: its translation units, with their preprocessor flags (`-I`, `-D`, `-reset-flags` between groups). |
| `-outside UNITS` | Units outside the kernel that call it: the driver, rewritten to reach the kernel only through its interface. |
| `-entry NAME` | An entry point of the kernel. By default, the symbols that the outside uses. |
| `-poll FUNC` | FUNC may run for an unbounded time: it polls the stop flag. A call interrupted by the flag jumps back to the entry point, which returns. |
| `-resume FUNC:LABEL` | The kernel yields at LABEL in FUNC, and resumes there at its next call. The functions on the path from the entry point are made resumable. Copies are made for their other callers (`NAME__plain`). |
| `-io` | The stdio and clock calls of the kernel go to the restorable I/O of the runtime (`runtime/kernel_io.c`). It keeps in-memory files that backtrack with the kernel, and commits them to disk when no checkpoint is live. |
| `-trail FILE.c` | Log the mutations of the kernel, and write the registration of its state. |
| `-tags FILE`, `-tag-check` | Carry tags (section 3), and check them dynamically. |
| `-target T`, `-cc-system-dirs CC` | The ABI (`x86_64-linux`, `wasm32-emscripten`...) and the system headers of the compiler. |
| `-header`, `-defaults`, `-interface`, `-report` | Outputs: the primitives, their default C definitions, the interface for the outside (kernel variables as const, with `kernel_set_X` setters), and the report. |

A *primitive* is a function or variable used by the kernel but defined
outside it. Its calls are renamed `prim_X`, so that a driver can replace
them. The kernel must not be re-entered from a primitive. Kernel
functions passed to primitives as callbacks are listed in the report.

## 2. Trail annotations (`-annotations FILE`)

Without annotations, every store that may reach the kernel's memory (its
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
  the kernel, because PRIM frees or keeps them. Backtracking does not free
  them. Example: `gives createLayoutEngine language`.
- **`writes PRIM PARAM SIZE`**: PRIM writes at most SIZE bytes through
  PARAM, and those bytes are logged before the call. SIZE is one of:
  - a number;
  - another parameter, whose argument must have no side effects;
  - `string`, the length of the string with its terminating zero.

  Examples: `writes ttstub_input_read data len`, `writes read @2 @3`.
- **`reads PRIM PARAM...`**: PRIM does not write through these parameters,
  so nothing is logged for them. This saves time, and also covers pointers
  that are not to the kernel's memory.
- **`deferred PRIM...`**: the calls of PRIM cannot be undone, because they
  free or close objects of the outside. While a checkpoint is live, they
  are queued, made once no checkpoint is live any more, and dropped if a
  backtrack cancels them. They must be statement calls, with at most 4
  integer or pointer arguments.
- **`alias PRIM FUNC`**: the kernel's calls of PRIM become calls of FUNC,
  of the same type. Use it for the allocators of an outside library
  (`alias xmalloc malloc`), so that the blocks are the kernel's and are
  allocated by the runtime. Use it also for shims, such as kpathsea's file
  functions over the restorable I/O.

### 2.2 State: performance and precision

These change how state is saved, not what is saved. A wrong one is a
correctness bug, which the dynamic checks find (section 5).

- **`array VAR...`**: VAR is a pointer of the kernel's state, to an array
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
- **`transient VAR...`**: the value of VAR is dead between the kernel
  calls, because it is always set before it is read. It is not logged,
  restored or hashed (static scratch buffers, for example).
- **`untracked TAG...`**: stores into structs with these tags are not
  logged. Their blocks must be *volatile* (section 4), copied whole at
  each checkpoint. This is for the thread state of an interpreter:
  `lua_State`, `CallInfo` and the Lua stack.

## 3. Tag annotations (`-tags FILE`)

A tag is 32 bits carried along the data flow of integer values. Tagged
variables have shadows (`v__tag`), tagged parameters get trailing tag
parameters, tagged results go through `kernel_tag_ret`, and tagged fields
of arrays have tag planes (`kernel_tags__VAR`). What is tagged is the
closure of the annotations over copies, arithmetic, direct calls and
returns, found by a fixpoint over the kernel. A store takes the tag of its
value: the first tagged operand, or the ambient tag.

- **`ambient VAR`**: the default tag, a variable of the kernel (TeX's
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
  reading the field gives no tag. `kernel_tag_at(lvalue)` reads it.
- **`sparse VAR...`**: the plane of VAR is allocated in chunks, for large
  arrays that are tagged at only a few places (eqtb).
- **`outside FUNC...`**: kernel functions called by code the pass does not
  see, such as C++ objects linked as they are. Their signatures are left
  untagged.

Only integers are tagged. Functions used through pointers, by the outside,
or variadic, keep their signatures. A tagged variable whose address is
passed to a call gets a fresh tag after the call.

## 4. Source-level hooks

These are calls made in the sources, or in a patch, when an annotation is
not enough:

- `kernel_trail_volatile(p)` registers a volatile block, copied at each
  checkpoint (used with `untracked`). The Lua patch wraps it as
  `luai_volatile`.
- `kernel_tag_of(x)` is the tag of `x`, and `kernel_tag_at(lv)` is the
  tag of a place. Without `-tags`, define them as the ambient tag.
- `kernel_trail_checkpoint`, `_backtrack`, `_release`, `_drop`, `_stop`,
  `_exited`, and `kernel_io_*` form the driver's interface
  (`runtime/kernel_trail.h`, `runtime/kernel_io.h`).

## 5. What is checked

### Statically, at rewrite time

| Check | Result |
|---|---|
| A name that is not a primitive, parameter, kernel variable, struct member, or integer variable (for `tagged`) | error |
| `field`/`place` on a variable not assigned from an allocation | error |
| Missing `ambient` | error |
| Primitives that may write buffers of unknown extent, with no annotation | warning in the report (LuaTeX: 20, such as `mkstemp`, `zzip_fread`, `png_read_row`; XeTeX: 0) |
| Kernel functions passed to primitives (callbacks: possible re-entry) | listed in the report |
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

- **Random walks.** The driver (`tools/check-texpresso-kernel`,
  `tools/luatex/walk.c`) runs the document in steps. After each step it
  records two hashes: one of the files, and one of the kernel's state,
  independent of addresses (pointers as allocation identity plus offset).
  It then backtracks to random checkpoints and replays, comparing the
  hashes at every step, and compares the final outputs with an
  uninstrumented engine. This catches:
  - unlogged writes, such as a missing `writes`, or a wrong `reads`, `stack`
    or `gap`;
  - undone frees, such as a missing `gives`;
  - non-determinism.

  `KERNEL_DUMP` and `KERNEL_DUMP_SERIALS` locate the region and the word
  that differ.
- **`-tag-check`.** Values are tagged with a hash of themselves, checked
  at each read of a tagged place. A store the pass did not see leaves a
  stale tag, and is counted.
- **The input clock check** (`tools/input-clock-check`). The tags of a
  trace are mapped back to the source text, and must point at the
  characters that produced each token.
- **Statistics** (`KERNEL_STATS`), allocation traces
  (`KERNEL_ALLOC_TRACE`, with `-DKERNEL_TRAIL_STATS`), and
  `KERNEL_WALKS=-1` for timings of the first run.

## 6. The annotations in use

| | TeXpresso's XeTeX | LuaTeX 1.27 |
|---|---|---|
| Trail directives | 27 (1 gives, 7 writes, 3 reads, 2 deferred, 1 transient, 1 stack, 1 gap, 1 snapshot-up-to, 10 array listing ~70 arrays) | 29 (19 alias for the kpathsea/zlib shims, 9 writes, 1 untracked) |
| Of which needed for correctness | 13 (gives, writes, reads, deferred, transient) | 28 (alias, writes) |
| Tag directives | 7 | none (tags not applied yet) |
| Command line | `-poll main_control -poll get_next -resume main_control:big_switch -io` | `-resume main_control:big_switch -io` |
| Source patches | input clock: ~960 lines of diff, the feature itself, not instrumentation | lua53.patch (580 lines of diff: volatile thread state, TValues copied without padding), luatexdir.patch (48: label, empty ffi, a zeroed array) |
