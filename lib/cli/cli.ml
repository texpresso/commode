(* Command-line options shared by the tools that elaborate a C file *)

let input = ref None
let target = ref Target.default
let quote_dirs = ref []
let include_dirs = ref []
let system_dirs = ref []
let defines = ref []
let file_prefix_map = ref []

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

(* The system include directories of a C compiler, as reported by
   [cc -xc -E -v /dev/null] *)
let compiler_system_dirs cc =
  let cmd = Printf.sprintf "%s -xc -E -v /dev/null 2>&1 >/dev/null" cc in
  let ic = Unix.open_process_in cmd in
  let lines = In_channel.input_lines ic in
  ignore (Unix.close_process_in ic);
  let rec skip = function
    | [] -> []
    | l :: rest when String.starts_with ~prefix:"#include <...>" l -> take rest
    | _ :: rest -> skip rest
  and take = function
    | [] -> []
    | l :: _ when String.starts_with ~prefix:"End of search list" l -> []
    | l :: rest -> String.trim l :: take rest
  in
  match skip lines with
  | [] -> raise (Arg.Bad (Printf.sprintf "no system include directories found with %S" cc))
  | dirs -> dirs

let options = [
  "-target", Arg.Symbol (List.map (fun (t : Target.t) -> t.name) Target.all,
                         set_target),
  " Target platform (default: " ^ Target.default.name ^ ")";
  "-list-targets", Arg.Unit list_targets, " List the supported targets";
  "-I", Arg.String (fun d -> include_dirs := d :: !include_dirs), "DIR Add include directory";
  "-iquote", Arg.String (fun d -> quote_dirs := d :: !quote_dirs),
  "DIR Add directory for #include \"...\"";
  "-isystem", Arg.String (fun d -> system_dirs := d :: !system_dirs),
  "DIR Add system include directory";
  "-cc-system-dirs", Arg.String (fun cc ->
      system_dirs := List.rev_append (compiler_system_dirs cc) !system_dirs),
  "CC Add the system include directories of the C compiler CC";
  "-D", Arg.String define, "NAME[=VALUE] Define a macro";
  "-U", Arg.String (fun d -> defines := (d, None) :: !defines), "NAME Undefine a macro";
  "-file-prefix-map", Arg.String (fun m -> match String.index_opt m '=' with
      | Some i -> file_prefix_map := !file_prefix_map
                                     @ [String.sub m 0 i, String.sub m (i + 1) (String.length m - i - 1)]
      | None -> raise (Arg.Bad "-file-prefix-map OLD=NEW")),
  "OLD=NEW Replace the prefix OLD of the file names of __FILE__ by NEW";
  "-atomic-permissive-syntax", Arg.Clear C11parser.Options.atomic_strict_syntax,
  " An opening parenthesis after an _Atomic type qualifier is not a syntax error.";
]

(* The preprocessor flags in effect, as given so far: a tool elaborating
   several units can take them for each unit where it appears on the
   command line *)
type flags = {
  f_quote_dirs : string list;
  f_include_dirs : string list;
  f_system_dirs : string list;
  f_defines : (string * string option) list;
}

let current_flags () =
  { f_quote_dirs = !quote_dirs; f_include_dirs = !include_dirs;
    f_system_dirs = !system_dirs; f_defines = !defines }

(* Forget the -I, -iquote, -D and -U given so far, for the units that
   follow; the system directories and the target stay *)
let reset_flags () =
  quote_dirs := []; include_dirs := []; defines := []

let anonymous f =
  if !input <> None then raise (Arg.Bad "only one input file is supported");
  input := Some f

(* Preprocess, parse and elaborate the input file (or [path]). Exits on
   preprocessing errors; returns the program and whether it was elaborated
   without errors. *)
let rec elaborate () =
  match !input with
  | Some path -> elaborate_file path
  | None -> elaborate_file "<stdin>"

and elaborate_file ?flags ?contents path =
  let stdin_input = path = "<stdin>" in
  let f = match flags with Some f -> f | None -> current_flags () in
  let options = { Pp.Expand.default_options with
                  quote_dirs = List.rev f.f_quote_dirs; include_dirs = List.rev f.f_include_dirs;
                  system_dirs = List.rev f.f_system_dirs; defines = List.rev f.f_defines;
                  target = !target; file_prefix_map = !file_prefix_map } in
  let session = Pp.Expand.create options in
  if stdin_input then Pp.Expand.set_file session path (In_channel.input_all stdin);
  Option.iter (Pp.Expand.set_file session path) contents;
  let pp = Pp.Expand.preprocess session path in
  if Frontend.report_diagnostics session pp then exit 1;
  let ast = Frontend.parse ~typedef_names:Typing.Elab.builtin_typedef_names
      (Frontend.tokens session pp) in
  Typing.Elab.translation_unit ~target:!target ast
