(* Find the primitives of a compartment: the symbols that the reachable code of a
   set of translation units uses without defining them. *)

let usage_msg =
  "Usage: commode boundary [options] COMPARTMENT.c... [-outside FILE.c...]\n\
   Each unit is preprocessed with the -I, -iquote, -D and -U options that\n\
   precede it, since the last -reset-flags.\n\
   Analyze the boundary of a compartment made of the given translation units:\n\
   report its entry points, primitives and state, and optionally write\n\
   the compartment with renamed primitives, the header of the primitives and\n\
   their default implementation, and the interface of the compartment; with\n\
   -trail, the compartment logs its mutations, to be backtracked.\n\
   Options available:"

(* the units, with their preprocessor flags *)
let compartment = ref []
let outside = ref []
let in_outside = ref false
let entries = ref []
let also_entries = ref []
let names = ref Boundary.default_names
let report = ref None
let header = ref None
let defaults = ref None
let interface = ref None
let interface_includes = ref []
let out_dir = ref None
let trail = ref None
let polls = ref []
let annotations = ref None
let resume = ref None
let io = ref false
let tags = ref None
let tag_check = ref false
let prune = ref false
let single = ref None
let keep = ref []

let opts = Arg.align ([
    "-outside", Arg.Set in_outside,
    " The units that follow are outside of the compartment, and use it";
    "-reset-flags", Arg.Unit Cli.reset_flags,
    " Forget the -I, -iquote, -D and -U options given so far, for the units that follow";
    "-entry", Arg.String (fun e -> entries := e :: !entries),
    "NAME Entry point of the compartment (default: the symbols used outside)";
    "-also-entry", Arg.String (fun e -> also_entries := e :: !also_entries),
    "NAME Entry point of the compartment, besides the others (a function only a driver calls)";
    "-prefix", Arg.String (fun p -> names := { !names with prefix = p }),
    "STRING Prefix of the primitives (default: prim_)";
    "-setter-prefix", Arg.String (fun p -> names := { !names with setter_prefix = p }),
    "STRING Prefix of the setters of compartment variables (default: compartment_set_)";
    "-report", Arg.String (fun f -> report := Some f), "FILE Write the report to FILE (default: stdout)";
    "-header", Arg.String (fun f -> header := Some f), "FILE Write the header of the primitives";
    "-defaults", Arg.String (fun f -> defaults := Some f),
    "FILE Write the default primitives, in C (needs -header)";
    "-interface", Arg.String (fun f -> interface := Some f),
    "FILE Write the interface of the compartment, for the outside";
    "-interface-include", Arg.String (fun f -> interface_includes := f :: !interface_includes),
    "HEADER Include HEADER in the interface instead of declaring its types";
    "-out-dir", Arg.String (fun d -> out_dir := Some d),
    "DIR Write the compartment units, using the primitives";
    "-trail", Arg.String (fun f -> trail := Some f),
    "FILE.c Log the mutations of the compartment; write the registration of its state and its interruptible entry points (needs -interface)";
    "-poll", Arg.String (fun f -> polls := f :: !polls),
    "FUNC Poll the stop flag in FUNC, that may run for an unbounded time (with -trail)";
    "-resume", Arg.String (fun r -> resume := Some r),
    "FUNC:LABEL Make the compartment resumable at LABEL in FUNC: it yields there (with -trail)";
    "-io", Arg.Set io,
    " Redirect the stdio and clock calls of the compartment to the restorable I/O of the runtime (with -trail)";
    "-annotations", Arg.String (fun f -> annotations := Some f),
    "FILE Annotations of the primitives, for the trail";
    "-tags", Arg.String (fun f -> tags := Some f),
    "FILE Carry tags with the values of the compartment, as annotated in FILE (with -trail)";
    "-tag-check", Arg.Set tag_check,
    " With -tags, tag the values with hashes of themselves, checked at each read";
    "-single", Arg.String (fun f -> single := Some f),
    "FILE Write the compartment units as one, in FILE: what they define and the outside does not use (not in the interface, the registration of -trail, or -keep) made static";
    "-keep", Arg.String (fun n -> keep := n :: !keep),
    "NAME With -single, NAME is used outside: not made static";
    "-prune", Arg.Set prune,
    " Write in the compartment units only the declarations their definitions need (with -out-dir)";
  ] @ Cli.options)

let elaborate ?flags ?contents path =
  let program, ok = Cli.elaborate_file ?flags ?contents path in
  if not ok then (Printf.eprintf "%s: elaboration failed\n" path; exit 1);
  program

let with_out f k = Out_channel.with_open_text f k

let guard f =
  String.uppercase_ascii
    (String.map (fun c -> match c with 'a'..'z' | 'A'..'Z' | '0'..'9' -> c | _ -> '_')
       (Filename.basename f))

let run args =
  Command.parse "boundary" opts (fun f ->
      let u = f, Cli.current_flags () in
      if !in_outside then outside := u :: !outside else compartment := u :: !compartment)
    usage_msg args;
  if !compartment = [] then (Arg.usage opts usage_msg; exit 2);
  if !defaults <> None && !header = None then
    (prerr_endline "commode boundary: -defaults needs -header"; exit 2);
  if !trail <> None && !interface = None then
    (prerr_endline "commode boundary: -trail needs -interface"; exit 2);
  let annotations = Option.map Trail.Log.parse_annotations !annotations in
  let aliases = match annotations with Some a -> a.aliases | None -> [] in
  let names_by_path = Boundary.unit_names (List.map fst (!compartment @ !outside)) in
  let unit ~compartment (path, flags) =
    let name = List.assoc path names_by_path in
    let program = elaborate ~flags path in
    let program =
      if compartment && !trail <> None then Trail.Log.prepare ~io:!io ~aliases program
      else program in
    { Boundary.path; name; program; compartment } in
  let tus = List.rev_map (unit ~compartment:true) !compartment
            @ List.rev_map (unit ~compartment:false) !outside in
  if !tags <> None && !trail = None then
    (prerr_endline "commode boundary: -tags needs -trail"; exit 2);
  let tag_info, tus = match !tags with
    | None -> None, tus
    | Some f ->
      let a = Trail.Tag.parse_annotations f in
      let compartment = List.filter (fun (tu : Boundary.tu) -> tu.compartment) tus in
      let outside = List.filter (fun (tu : Boundary.tu) -> not tu.compartment) tus in
      let programs = List.map (fun (tu : Boundary.tu) -> tu.program) compartment in
      let outside_names = Trail.Tag.referenced_names
          (List.map (fun (tu : Boundary.tu) -> tu.program) outside) in
      let t = Trail.Tag.analyze ~check:!tag_check a programs ~outside_names in
      let programs = ref (Trail.Tag.transform t programs) in
      Some t, List.map (fun (tu : Boundary.tu) ->
          if tu.compartment then begin
            let p = List.hd !programs in
            programs := List.tl !programs;
            { tu with program = p }
          end else tu) tus
  in
  if !io && !trail = None then
    (prerr_endline "commode boundary: -io needs -trail"; exit 2);
  if !resume <> None && !trail = None then
    (prerr_endline "commode boundary: -resume needs -trail"; exit 2);
  let (chain, copies), tus = match !resume with
    | None -> ([], []), tus
    | Some r ->
      let func, label = match String.split_on_char ':' r with
        | [f; l] -> f, l
        | _ -> prerr_endline "commode boundary: -resume FUNC:LABEL"; exit 2 in
      let compartment = List.filter (fun (tu : Boundary.tu) -> tu.compartment) tus in
      let chain, copies, programs =
        Trail.Resume.transform ~entries:!entries ~func ~label
          (List.map (fun (tu : Boundary.tu) -> tu.program) compartment) in
      let programs = ref programs in
      (chain, copies), List.map (fun (tu : Boundary.tu) ->
          if tu.compartment then begin
            let p = List.hd !programs in
            programs := List.tl !programs;
            { tu with program = p }
          end else tu) tus
  in
  let runtime = if !trail <> None then Trail.Log.is_runtime else fun _ -> false in
  let t = Boundary.analyze ~entries:(List.rev !entries) ~also:(List.rev !also_entries) ~runtime tus in
  List.iter (fun f ->
      if not (Hashtbl.mem t.nodes (Boundary.Ext f)) then
        (Printf.eprintf "commode boundary: -poll %s: not a function of the compartment\n" f; exit 2))
    !polls;
  let names = !names in
  Option.iter (fun a ->
      ignore (Trail.Log.resolve t a);
      ignore (Trail.Log.resolve_arrays t a);
      ignore (Trail.Log.resolve_snapshots t a);
      ignore (Trail.Log.resolve_transients t a);
      ignore (Trail.Log.resolve_stacks t a);
      ignore (Trail.Log.resolve_deferred t a)) annotations;
  Boundary.check_names names t;
  begin match !report with
    | None -> Boundary.report names stdout t
    | Some f -> with_out f (fun oc ->
        Boundary.report names oc t;
        if !trail <> None then Trail.Log.report ?annotations oc t;
        Option.iter (Trail.Tag.report oc) tag_info;
        if chain <> [] then
          Printf.fprintf oc "\nResumable at %s, through %s\n" (Option.get !resume)
            (String.concat " -> " chain);
        if copies <> [] then
          Printf.fprintf oc "Copies for the other callers: %s\n" (String.concat ", " copies))
  end;
  Option.iter (fun f ->
      with_out f (fun oc -> Boundary.prims_header names ~guard:(guard f) oc t)) !header;
  Option.iter (fun f ->
      let header = Filename.basename (Option.get !header) in
      with_out f (fun oc -> Boundary.defaults names ~header oc t)) !defaults;
  Option.iter (fun f ->
      let includes = List.rev_map (fun h ->
          Printf.sprintf "\"%s\"" (Filename.basename h), elaborate h) !interface_includes in
      (* the entry points of the trail need jmp_buf, which the types of the
         compartment may already need, when its units include setjmp.h *)
      let jmp_buf (tu : Boundary.tu) = List.exists (function
          | Typing.Types.D_typedef {name = "jmp_buf"; _} -> true
          | _ -> false) tu.program in
      let includes =
        if !trail = None || not (List.exists jmp_buf t.tus) then includes
        else ("<setjmp.h>", elaborate ~contents:"#include <setjmp.h>\n" "<setjmp>")
             :: includes in
      with_out f (fun oc ->
          Boundary.interface_header ~includes names ~guard:(guard f) oc t)) !interface;
  Option.iter (fun f ->
      let header = Filename.basename (Option.get !interface) in
      with_out f (fun oc -> Trail.Log.entries_file ~io:!io ~header oc t)) !trail;
  Option.iter (fun dir ->
      if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
      List.iter (fun (tu : Boundary.tu) ->
          if tu.compartment then
            with_out (Filename.concat dir (tu.name ^ ".c"))
              (fun oc ->
                 let transform = Option.map (fun _ ->
                     Trail.Log.transform ?annotations ~polls:!polls t) !trail in
                 if !trail <> None then output_string oc (Trail.Log.preamble ());
                 Boundary.print_unit ?transform ~prune:!prune names oc t tu))
        tus)
    !out_dir;
  Option.iter (fun f ->
      (* the names that the outside uses: in the files written for it *)
      let used = Hashtbl.create 997 in
      List.iter (fun n -> Hashtbl.replace used n ()) !keep;
      List.iter (Option.iter (fun h ->
          List.iter (fun n -> Hashtbl.replace used n ())
            (Typing.Prune.identifiers (In_channel.with_open_bin h In_channel.input_all))))
        [!interface; !trail];
      with_out f (fun oc ->
          let transform = Option.map (fun _ ->
              Trail.Log.transform ?annotations ~polls:!polls t) !trail in
          if !trail <> None then output_string oc (Trail.Log.preamble ());
          let conflicts = Boundary.print_single ?transform ~prune:!prune
              ~keep:(Hashtbl.mem used) names oc t in
          if conflicts > 0 then
            Printf.eprintf "commode boundary -single: %d tags or typedefs defined differently\n" conflicts))
    !single
