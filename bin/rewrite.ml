(* Preprocess, parse and elaborate a C file, then print it back as C source
   that can be compiled again. *)

let output = ref None
let explicit_casts = ref false

let opts = Arg.align (
    ("-o", Arg.String (fun f -> output := Some f), "FILE Write the output to FILE")
    :: ("-explicit-casts", Arg.Set explicit_casts, " Print implicit conversions as casts")
    :: Cli.options)

let run ~redirect_io args =
  let command = if redirect_io then "redirect-io" else "rewrite" in
  let usage_msg =
    "Usage: commode " ^ command ^ " [options] [file.c]\n" ^
    if redirect_io then
      "Elaborate a C file (standard input by default) and print it back as\n\
       self-contained C, redirecting stdio and clock calls to the restorable\n\
       I/O of the commode runtime (runtime/retcon_io.h). This is for the outside\n\
       of a compartment transformed with commode boundary -io.\n\
       Options available:"
    else
      "Elaborate a C11 file (standard input by default) and print it back as\n\
       self-contained C, to be compiled for the same target in gnu11 mode.\n\
       Options available:"
  in
  Command.parse command opts Cli.anonymous usage_msg args;
  let program, ok = Cli.elaborate () in
  if not ok then exit 1;
  let program = if redirect_io then Trail.Log.redirect_io program else program in
  let config = { Typing.Cprint.default_config with explicit_casts = !explicit_casts } in
  match !output with
  | None -> Typing.Cprint.program ~config stdout program
  | Some f -> Out_channel.with_open_text f (fun oc -> Typing.Cprint.program ~config oc program)
