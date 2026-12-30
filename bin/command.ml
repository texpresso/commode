(* Parse the arguments of one [commode] sub-command. *)

let parse command options anonymous usage_msg args =
  let argv = Array.of_list (("commode " ^ command) :: args) in
  try Arg.parse_argv ~current:(ref 0) argv options anonymous usage_msg with
  | Arg.Help msg -> print_string msg; exit 0
  | Arg.Bad msg -> prerr_endline msg; exit 2
