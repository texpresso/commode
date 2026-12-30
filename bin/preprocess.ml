(* Command line interface to the incremental preprocessor *)

open Pp

let usage_msg =
  "Usage: commode preprocess [options] file.c\n\
   Preprocess a C file and print the resulting tokens, or explain how a\n\
   piece of text expands.\n\
   Options available:"

type mode =
  | Output
  | Ast
  | Roundtrip
  | Explain of int * int
  | Origins

let mode = ref Output
let input = ref None
let quote_dirs = ref []
let include_dirs = ref []
let system_dirs = ref []
let defines = ref []
let target = ref Target.default
let edits = ref []
let stats = ref false

let parse_position s =
  match String.split_on_char ':' s with
  | [l; c] -> (match int_of_string_opt l, int_of_string_opt c with
      | Some l, Some c -> (l, c - 1)
      | _ -> raise (Arg.Bad "expected LINE:COLUMN"))
  | _ -> raise (Arg.Bad "expected LINE:COLUMN")

(* OFFSET:LENGTH:TEXT, with \n in TEXT for a newline *)
let parse_edit s =
  match String.index_opt s ':' with
  | None -> raise (Arg.Bad "expected OFFSET:LENGTH:TEXT")
  | Some i ->
    match String.index_from_opt s (i + 1) ':' with
    | None -> raise (Arg.Bad "expected OFFSET:LENGTH:TEXT")
    | Some j ->
      let offset = int_of_string (String.sub s 0 i) in
      let length = int_of_string (String.sub s (i + 1) (j - i - 1)) in
      let text = Scanf.unescaped (String.sub s (j + 1) (String.length s - j - 1)) in
      (offset, length, text)

let opts = Arg.align [
    "-ast", Arg.Unit (fun () -> mode := Ast), " Dump the preprocessor AST";
    "-roundtrip", Arg.Unit (fun () -> mode := Roundtrip),
    " Print the source reconstructed from the AST";
    "-explain", Arg.String (fun s -> let l, c = parse_position s in mode := Explain (l, c)),
    "LINE:COL Explain the expansion of the macro invoked at this position";
    "-origins", Arg.Unit (fun () -> mode := Origins),
    " Print each output token with its origin";
    "-edit", Arg.String (fun s -> edits := parse_edit s :: !edits),
    "OFF:LEN:TEXT Apply an edit and preprocess again, incrementally (repeatable)";
    "-stats", Arg.Set stats, " Print reuse statistics";
    "-I", Arg.String (fun d -> include_dirs := d :: !include_dirs), "DIR Add include directory";
    "-iquote", Arg.String (fun d -> quote_dirs := d :: !quote_dirs),
    "DIR Add directory for #include \"...\"";
    "-isystem", Arg.String (fun d -> system_dirs := d :: !system_dirs),
    "DIR Add system include directory";
    "-D", Arg.String (fun d ->
        match String.index_opt d '=' with
        | Some i -> defines := (String.sub d 0 i, Some (String.sub d (i + 1) (String.length d - i - 1))) :: !defines
        | None -> defines := (d, Some "1") :: !defines),
    "NAME[=VALUE] Define a macro";
    "-U", Arg.String (fun d -> defines := (d, None) :: !defines), "NAME Undefine a macro";
    "-target", Arg.Symbol (List.map (fun (t : Target.t) -> t.name) Target.all,
                           fun n -> target := Option.get (Target.find n)),
    " Target platform";
  ]

let print_diagnostics session (r : Expand.result) =
  List.iter (fun d -> prerr_endline (Explain.diagnostic_string session d)) r.diagnostics

let run args =
  Command.parse "preprocess" opts (fun f -> input := Some f) usage_msg args;
  let path = match !input with
    | Some p -> p
    | None -> Arg.usage opts usage_msg; exit 2
  in
  let options = { Expand.default_options with
                  quote_dirs = List.rev !quote_dirs; include_dirs = List.rev !include_dirs;
                  system_dirs = List.rev !system_dirs; defines = List.rev !defines;
                  target = !target } in
  let session = Expand.create options in
  let run () =
    let r = Expand.preprocess session path in
    if !stats then begin
      let s = session.stats in
      Printf.printf "[reuse: %d/%d text segments, %d/%d includes]\n"
        s.text_hits (s.text_hits + s.text_misses)
        s.include_hits (s.include_hits + s.include_misses)
    end;
    r
  in
  let r = run () in
  (* edits are applied in order, each followed by an incremental run whose
     result is checked against a fresh session *)
  let r = List.fold_left (fun _ (offset, length, text) ->
      Expand.edit session path ~offset ~length ~text;
      let r = run () in
      let fresh = Expand.create options in
      Expand.set_file fresh path (Ppast.to_string (Hashtbl.find session.files path));
      let r' = Expand.preprocess fresh path in
      if Explain.linearize session r.tokens <> Explain.linearize fresh r'.tokens then
        prerr_endline "incremental result differs from a fresh preprocessing!";
      r)
      r (List.rev !edits)
  in
  print_diagnostics session r;
  let file = Hashtbl.find_opt session.files path in
  begin match !mode, file with
    | _, None -> ()
    | Output, Some _ -> print_string (Explain.linearize session r.tokens)
    | Ast, Some f -> print_string (Explain.dump_ast f)
    | Roundtrip, Some f -> print_string (Ppast.to_string f)
    | Explain (line_number, column), Some _ ->
      print_string (Explain.explain session r ~file:path ~line_number ~column)
    | Origins, Some _ ->
      Array.iter (fun (t : Expand.otoken) ->
          Printf.printf "%-12s %s\n" t.text (Explain.origin_string session t))
        r.tokens
  end;
  if List.exists (fun (d : Expand.diagnostic) -> d.severity = Err) r.diagnostics then exit 1
