(* Preprocess, parse and elaborate a C file, then print it back as C source
   that can be compiled again. *)

let usage_msg =
  "Usage: commode [options] [file.c]\n\
   Elaborate a C11 file (standard input by default) and print it back as\n\
   self-contained C, to be compiled for the same target in gnu11 mode;\n\
   with -io, the unit does the I/O of a compartment transformed by boundary -io.\n\
   Options available:"

let output = ref None
let explicit_casts = ref false
let io = ref false

let opts = Arg.align (
    ("-o", Arg.String (fun f -> output := Some f), "FILE Write the output to FILE")
    :: ("-explicit-casts", Arg.Set explicit_casts, " Print implicit conversions as casts")
    :: ("-io", Arg.Set io,
        " Redirect the stdio and clock calls to the restorable I/O of the commode runtime (runtime/retcon_io.h), for the outside of a compartment transformed with boundary -io")
    :: Cli.options)

let () =
  Arg.parse opts Cli.anonymous usage_msg;
  let program, ok = Cli.elaborate () in
  if not ok then exit 1;
  let program = if !io then Trail.Log.redirect_io program else program in
  let config = { Typing.Cprint.default_config with explicit_casts = !explicit_casts } in
  match !output with
  | None -> Typing.Cprint.program ~config stdout program
  | Some f -> Out_channel.with_open_text f (fun oc -> Typing.Cprint.program ~config oc program)
