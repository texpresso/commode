(* Preprocess, parse and type-check a C file, then print the elaborated
   program. *)

let usage_msg =
  "Usage: typer [options] [file.c]\n\
   Type-check a C11 file (standard input by default) and print the\n\
   elaborated program, with all conversions made explicit.\n\
   Options available:"

let quiet = ref false

let opts = Arg.align (
    ("-q", Arg.Set quiet, " Only report diagnostics, do not print the program")
    :: Cli.options)

let () =
  Arg.parse opts Cli.anonymous usage_msg;
  let program, ok = Cli.elaborate () in
  if not !quiet then Typing.Print.program stdout program;
  exit (if ok then 0 else 1)
