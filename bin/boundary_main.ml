(* Find the primitives of a kernel: the symbols that the reachable code of a
   set of translation units uses without defining them. *)

let usage_msg =
  "Usage: boundary [options] KERNEL.c... [-outside FILE.c...]\n\
   Analyze the boundary of a kernel made of the given translation units:\n\
   report its entry points, primitives and state, and optionally write\n\
   the kernel with renamed primitives, their header and default\n\
   implementation.\n\
   Options available:"

let kernel = ref []
let outside = ref []
let entries = ref []
let prefix = ref "prim_"
let rename_data = ref false
let report = ref None
let header = ref None
let thunks = ref None
let out_dir = ref None

let opts = Arg.align ([
    "-outside", Arg.Rest (fun f -> outside := f :: !outside),
    "FILE... Translation units outside of the kernel, that use it";
    "-entry", Arg.String (fun e -> entries := e :: !entries),
    "NAME Entry point of the kernel (default: the symbols used outside)";
    "-prefix", Arg.Set_string prefix, "STRING Prefix of renamed primitives (default: prim_)";
    "-rename-data", Arg.Set rename_data, " Rename data primitives too";
    "-report", Arg.String (fun f -> report := Some f), "FILE Write the report to FILE (default: stdout)";
    "-header", Arg.String (fun f -> header := Some f), "FILE Write the header of the primitives";
    "-thunks", Arg.String (fun f -> thunks := Some f),
    "FILE Write the default primitives, as assembly";
    "-out-dir", Arg.String (fun d -> out_dir := Some d),
    "DIR Write the kernel units, with renamed primitives";
  ] @ Cli.options)

let elaborate path =
  let program, ok = Cli.elaborate_file path in
  if not ok then (Printf.eprintf "%s: elaboration failed\n" path; exit 1);
  program

let with_out f k = Out_channel.with_open_text f k

let () =
  Arg.parse opts (fun f -> kernel := f :: !kernel) usage_msg;
  if !kernel = [] then (Arg.usage opts usage_msg; exit 2);
  let unit ~kernel path =
    { Boundary.path; program = elaborate path; kernel } in
  let tus = List.rev_map (unit ~kernel:true) !kernel
            @ List.rev_map (unit ~kernel:false) !outside in
  let t = Boundary.analyze ~entries:(List.rev !entries) tus in
  begin match !report with
    | None -> Boundary.report stdout t
    | Some f -> with_out f (fun oc -> Boundary.report oc t)
  end;
  let rename = Boundary.renaming ~rename_data:!rename_data ~prefix:!prefix t in
  Option.iter (fun f ->
      let guard = String.uppercase_ascii
          (String.map (fun c -> match c with 'a'..'z' | 'A'..'Z' | '0'..'9' -> c | _ -> '_')
             (Filename.basename f)) in
      with_out f (fun oc -> Boundary.header ~rename ~guard oc t)) !header;
  Option.iter (fun f -> with_out f (fun oc -> Boundary.thunks ~rename oc t)) !thunks;
  Option.iter (fun dir ->
      if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
      List.iter (fun (tu : Boundary.tu) ->
          if tu.kernel then
            with_out (Filename.concat dir (Filename.basename tu.path))
              (fun oc -> Boundary.print_unit ~rename oc t tu))
        tus)
    !out_dir
