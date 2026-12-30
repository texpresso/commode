## Freeing token lists (XeTeX)

Most words freed by XeTeX are linked-list cells immediately linked to the main free list. Rewriting each cell generates many writes to the snapshot log.

Two alternatives are worth measuring:
- rewrite only the last cell of the linked list;
- change the free-list representation to a list of lists.

The second alternative was tested in an early prototype. It significantly reduced the number of logged writes, but performance impact was either negligible or negative.

## Idea: a CPS translation (as in CPC)

Not planned; noted 2026-12-20, out of curiosity. A tool translating a compartment into continuation-passing style, as Kerneis and Chroboczek's CPC (Continuation-Passing C) does for threaded C.

**What exists.** `-resume FUNC:LABEL` ([lib/trail/resume.ml](lib/trail/resume.ml)) is a narrow case of it: one chain of calls, each function with a single call site, no recursion, one thread. The functions of the chain return when the compartment yields and jump back to their resume point at the next call; the locals that may be live there become statics, saved by the trail; the other callers get `NAME__plain` copies.

| CPC step                                                                                        | commode today                                                                                |
|-------------------------------------------------------------------------------------------------|----------------------------------------------------------------------------------------------|
| The CPS functions: those that can reach a suspension point                                      | the call graph, walked for one chain; CPC checks `cps` annotations, commode could infer them |
| Normalisation: calls out of expressions, loops as gotos                                         | missing (commode keeps close to the source; CPC relied on CIL's lowering): the largest part  |
| Splitting functions at each suspension point into tail calls                                    | missing (`resume` re-enters through a jump)                                                  |
| Lambda-lifting: the live locals as parameters of the continuation                               | partly: locals to statics, chosen by where they are declared, not by a liveness analysis     |
| Boxing of the address-taken locals (on the heap), which the correctness of lambda-lifting needs | missing                                                                                      |
| Continuation frames, in a buffer per thread                                                     | missing: they would replace the statics, for recursion and several threads                   |

The C front end and its types, the call graph, the rewriting pass, and the printer can be reused as they are.

**The new part: CPS with the trail.** retcon assumes checkpoints only between compartment calls, so that the C stack never needs restoring. With CPS, continuations are data rather than C stack frames. Keeping continuation frames in memory would let the trail track them, so backtracking could restore the control state along with the data. This would permit checkpoints in the middle of a computation and backtrackable green threads, without the restrictions of `-resume`. (No known system combines the two.)

**Difficult cases, as in CPC:** `setjmp`/`longjmp` across CPS functions; variadic CPS functions; `alloca`; calls through function pointers (CPS in the type, as CPC); non-CPS primitives calling back into CPS code (commode already assumes no re-entry from primitives, so it can detect them).

**Potential cost:** A frame would be pushed at every CPS call, throughout all the code that can reach a suspension point: cheap for event-driven code (CPC's target), but expensive when suspension points lie below hot loops. In TeX, reading input lies below the tokenizer, so most of the core would become CPS; in LuaTeX, suspending inside a Lua callback would require translating Lua itself.

TeXpresso does not need it: its engines stay synchronous (JSPI, or the SharedArrayBuffer fallback).
