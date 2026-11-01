(* Find the primitives of a kernel: the symbols that the reachable code of a
   set of translation units uses without defining them. *)

let usage_msg =
  "Usage: boundary [options] KERNEL.c... [-outside FILE.c...]\n\
   Analyze the boundary of a kernel made of the given translation units:\n\
   report its entry points, primitives and state, and optionally write\n\
   the kernel with renamed primitives, the header of the primitives and\n\
   their default implementation, and the interface of the kernel.\n\
   Options available:"

let kernel = ref []
let outside = ref []
let entries = ref []
let names = ref Boundary.default_names
let report = ref None
let header = ref None
let defaults = ref None
let interface = ref None
let interface_includes = ref []
let out_dir = ref None

let opts = Arg.align ([
    "-outside", Arg.Rest (fun f -> outside := f :: !outside),
    "FILE... Translation units outside of the kernel, that use it (last option)";
    "-entry", Arg.String (fun e -> entries := e :: !entries),
    "NAME Entry point of the kernel (default: the symbols used outside)";
    "-prefix", Arg.String (fun p -> names := { !names with prefix = p }),
    "STRING Prefix of the primitives (default: prim_)";
    "-setter-prefix", Arg.String (fun p -> names := { !names with setter_prefix = p }),
    "STRING Prefix of the setters of kernel variables (default: kernel_set_)";
    "-report", Arg.String (fun f -> report := Some f), "FILE Write the report to FILE (default: stdout)";
    "-header", Arg.String (fun f -> header := Some f), "FILE Write the header of the primitives";
    "-defaults", Arg.String (fun f -> defaults := Some f),
    "FILE Write the default primitives, in C (needs -header)";
    "-interface", Arg.String (fun f -> interface := Some f),
    "FILE Write the interface of the kernel, for the outside";
    "-interface-include", Arg.String (fun f -> interface_includes := f :: !interface_includes),
    "HEADER Include HEADER in the interface instead of declaring its types";
    "-out-dir", Arg.String (fun d -> out_dir := Some d),
    "DIR Write the kernel units, using the primitives";
  ] @ Cli.options)

let elaborate path =
  let program, ok = Cli.elaborate_file path in
  if not ok then (Printf.eprintf "%s: elaboration failed\n" path; exit 1);
  program

let with_out f k = Out_channel.with_open_text f k

let guard f =
  String.uppercase_ascii
    (String.map (fun c -> match c with 'a'..'z' | 'A'..'Z' | '0'..'9' -> c | _ -> '_')
       (Filename.basename f))

let () =
  Arg.parse opts (fun f -> kernel := f :: !kernel) usage_msg;
  if !kernel = [] then (Arg.usage opts usage_msg; exit 2);
  if !defaults <> None && !header = None then
    (prerr_endline "boundary: -defaults needs -header"; exit 2);
  let unit ~kernel path =
    { Boundary.path; program = elaborate path; kernel } in
  let tus = List.rev_map (unit ~kernel:true) !kernel
            @ List.rev_map (unit ~kernel:false) !outside in
  let t = Boundary.analyze ~entries:(List.rev !entries) tus in
  let names = !names in
  Boundary.check_names names t;
  begin match !report with
    | None -> Boundary.report names stdout t
    | Some f -> with_out f (fun oc -> Boundary.report names oc t)
  end;
  Option.iter (fun f ->
      with_out f (fun oc -> Boundary.prims_header names ~guard:(guard f) oc t)) !header;
  Option.iter (fun f ->
      let header = Filename.basename (Option.get !header) in
      with_out f (fun oc -> Boundary.defaults names ~header oc t)) !defaults;
  Option.iter (fun f ->
      let includes = List.rev_map (fun h -> h, elaborate h) !interface_includes in
      with_out f (fun oc ->
          Boundary.interface_header ~includes names ~guard:(guard f) oc t)) !interface;
  Option.iter (fun dir ->
      if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
      List.iter (fun (tu : Boundary.tu) ->
          if tu.kernel then
            with_out (Filename.concat dir (Filename.basename tu.path))
              (fun oc -> Boundary.print_unit names oc t tu))
        tus)
    !out_dir
