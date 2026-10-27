(* Randomized test of incremental preprocessing: after each random edit,
   the incrementally updated AST and the incrementally computed expansion
   must be identical to those obtained from scratch. *)

open Pp

let files = [
  "main.c", {|#include "defs.h"
#include "defs.h"
#define F(x, y) x + G(y)
#define G(z) [z] ## z
int a = F(1, 2) MAX(3, 4);
#if LIMIT > 2
int big = LIMIT;
#else
int small = STR(LIMIT);
#endif
#ifdef EXTRA
EXTRA
#endif
H
(5) __LINE__ __COUNTER__
/* comment
   spanning */ int c = F(
  G(7), 8);
|};
  "defs.h", {|#ifndef DEFS_H
#define DEFS_H
#define MAX(a, b) ((a) > (b) ? (a) : (b))
#define STR(x) #x
#define LIMIT 3
#define H(x) x * 2
#include "more.h"
#endif
|};
  "more.h", {|#pragma once
#define EXTRA extra_ \
  tokens
int more = __INCLUDE_LEVEL__;
|};
]

let fragments = [|
  "\n"; " "; "x"; "F"; "G"; "H"; "("; ")"; ","; "#"; "##"; "\\\n"; "/*"; "*/"; "//";
  "#define X 1\n"; "#define F(a) a\n"; "#undef LIMIT\n"; "#if 0\n"; "#endif\n";
  "#else\n"; "#ifdef X\n"; "X"; "LIMIT"; "\""; "'"; "#include \"more.h\"\n";
  "__LINE__"; "__COUNTER__"; "MAX(1,"; "#define LIMIT 1\n"; "1"; "\n\n";
|]

let render session (r : Expand.result) =
  Explain.linearize session r.tokens
  ^ String.concat "\n" (List.map (Explain.diagnostic_string session) r.diagnostics)

let fresh_session contents =
  let s = Expand.create Expand.default_options
      ~read_file:(fun p -> Hashtbl.find_opt contents p) in
  s

let () =
  let seed = try int_of_string Sys.argv.(1) with _ -> 42 in
  let iterations = try int_of_string Sys.argv.(2) with _ -> 400 in
  Random.init seed;
  let contents = Hashtbl.create 7 in
  List.iter (fun (p, c) -> Hashtbl.replace contents p c) files;
  let session = fresh_session contents in
  ignore (Expand.preprocess session "main.c");
  let reused = ref 0 and total = ref 0 in
  for i = 1 to iterations do
    let path, _ = List.nth files (Random.int (List.length files)) in
    let text = Hashtbl.find contents path in
    let offset = Random.int (String.length text + 1) in
    let length = min (Random.int 6) (String.length text - offset) in
    let insert = if Random.int 4 = 0 then "" else fragments.(Random.int (Array.length fragments)) in
    let text' = String.sub text 0 offset ^ insert ^
                String.sub text (offset + length) (String.length text - offset - length) in
    Hashtbl.replace contents path text';
    (* the file may not be loaded yet if it was never included *)
    if Hashtbl.mem session.files path then
      Expand.edit session path ~offset ~length ~text:insert;
    let r = Expand.preprocess session "main.c" in
    let s = session.stats in
    reused := !reused + s.text_hits + s.include_hits;
    total := !total + s.text_hits + s.text_misses + s.include_hits + s.include_misses;
    let fresh = fresh_session contents in
    let r' = Expand.preprocess fresh "main.c" in
    Hashtbl.iter (fun p (f : Ppast.file) ->
        match Hashtbl.find_opt contents p with
        | None -> ()      (* <built-in> and <command line> *)
        | Some expected ->
        if Ppast.to_string f <> expected then
          failwith (Printf.sprintf "iteration %d: %s does not round-trip" i p);
        let raws (f : Ppast.file) = Array.to_list (Array.map (fun (l : Ppast.pline) -> l.line.raw) f.lines) in
        match Hashtbl.find_opt fresh.files p with
        | Some f' when raws f <> raws f' ->
          failwith (Printf.sprintf "iteration %d: %s lines differ from a fresh lexing" i p)
        | _ -> ())
      session.files;
    let out = render session r and out' = render fresh r' in
    if out <> out' then begin
      Printf.printf "iteration %d: edit %s at %d (-%d, +%S)\n--- incremental\n%s\n--- fresh\n%s\n"
        i path offset length insert out out';
      exit 1
    end
  done;
  Printf.printf "%d random edits: incremental results identical to fresh ones\n" iterations;
  if !total > 0 then
    Printf.printf "reuse rate above 50%%: %b\n" (2 * !reused > !total)
