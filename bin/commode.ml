(* Command-line interface of commode. *)

let usage_msg =
  "Usage: commode COMMAND [options]...\n\
   Rewrite C programs and compartments. Commands:\n\
     preprocess    Preprocess C and inspect or incrementally edit expansions\n\
     parse         Parse C and print its syntax tree\n\
     elaborate     Type-check C and print the elaborated representation\n\
     rewrite       Print C as self-contained, compilable source\n\
     redirect-io   Rewrite an outside unit with restorable stdio and clock I/O\n\
     boundary      Analyze and rewrite a compartment (retcon)\n\
   Use [commode COMMAND -help] for the options of a command."

let print_usage () =
  print_string usage_msg

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] ->
    prerr_string usage_msg;
    exit 2
  | ["help"] | ["-help"] | ["--help"] ->
    print_usage ()
  | command :: args ->
    match command with
    | "preprocess" -> Preprocess.run args
    | "parse" -> Parser.run args
    | "elaborate" -> Typer.run args
    | "rewrite" -> Rewrite.run ~redirect_io:false args
    | "redirect-io" -> Rewrite.run ~redirect_io:true args
    | "boundary" -> Boundary_main.run args
    | _ ->
      Printf.eprintf "commode: unknown command %S\n\n%s" command usage_msg;
      exit 2
