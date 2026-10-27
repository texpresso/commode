(* Preprocess, parse and type-check a C file, then print the elaborated
   program. *)

open C11parser

let usage_msg =
  "Usage: typer [options] [file.c]\n\
   Type-check a C11 file (standard input by default) and print the\n\
   elaborated program, with all conversions made explicit.\n\
   Options available:"

let quiet = ref false
let input = ref None
let target = ref Target.default
let quote_dirs = ref []
let include_dirs = ref []
let system_dirs = ref []
let defines = ref []

let set_target name =
  match Target.find name with
  | Some t -> target := t
  | None -> raise (Arg.Bad (Printf.sprintf "unknown target %S" name))

let list_targets () =
  List.iter (fun (t : Target.t) ->
      Printf.printf "%-16s %s\n" t.name t.description)
    Target.all;
  exit 0

let define d =
  match String.index_opt d '=' with
  | Some i ->
    defines := (String.sub d 0 i, Some (String.sub d (i + 1) (String.length d - i - 1)))
               :: !defines
  | None -> defines := (d, Some "1") :: !defines

let opts = Arg.align [
    "-q", Arg.Set quiet, " Only report diagnostics, do not print the program";
    "-target", Arg.Symbol (List.map (fun (t : Target.t) -> t.name) Target.all,
                           set_target),
    " Target platform (default: " ^ Target.default.name ^ ")";
    "-list-targets", Arg.Unit list_targets, " List the supported targets";
    "-I", Arg.String (fun d -> include_dirs := d :: !include_dirs), "DIR Add include directory";
    "-iquote", Arg.String (fun d -> quote_dirs := d :: !quote_dirs),
    "DIR Add directory for #include \"...\"";
    "-isystem", Arg.String (fun d -> system_dirs := d :: !system_dirs),
    "DIR Add system include directory";
    "-D", Arg.String define, "NAME[=VALUE] Define a macro";
    "-U", Arg.String (fun d -> defines := (d, None) :: !defines), "NAME Undefine a macro";
    "-atomic-permissive-syntax", Arg.Clear Options.atomic_strict_syntax,
    " An opening parenthesis after an _Atomic type qualifier is not a syntax error.";
  ]

let () =
  Arg.parse opts (fun f ->
      if !input <> None then raise (Arg.Bad "only one input file is supported");
      input := Some f)
    usage_msg;
  let path = Option.value !input ~default:"<stdin>" in
  let options = { Pp.Expand.default_options with
                  quote_dirs = List.rev !quote_dirs; include_dirs = List.rev !include_dirs;
                  system_dirs = List.rev !system_dirs; defines = List.rev !defines;
                  target = !target } in
  let session = Pp.Expand.create options in
  if !input = None then Pp.Expand.set_file session path (In_channel.input_all stdin);
  let pp = Pp.Expand.preprocess session path in
  if Frontend.report_diagnostics session pp then exit 1;
  let ast = Frontend.parse ~typedef_names:Typing.Elab.builtin_typedef_names
      (Frontend.tokens session pp) in
  let program, ok = Typing.Elab.translation_unit ~target:!target ast in
  if not !quiet then Typing.Print.program stdout program;
  exit (if ok then 0 else 1)
