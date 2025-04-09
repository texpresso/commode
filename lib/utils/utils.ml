type position = Lexing.position = {
  pos_fname : string;
  pos_lnum : int;
  pos_bol : int;
  pos_cnum : int;
}
[@@deriving show { with_path = false }]

type range = {
  startp: position;
  endp: position;
}
[@@deriving show { with_path = false }]

let range_of_lexbuf lexbuf = {
  startp = lexbuf.Lexing.lex_start_p;
  endp = lexbuf.Lexing.lex_curr_p;
}

(** Print position for error or warning messages *)
let gnu_position (pos : Lexing.position) =
  if pos = Lexing.dummy_pos then
    "lrgrep"
  else if pos.pos_cnum > -1 then
    Printf.sprintf "%s:%d.%d" pos.pos_fname pos.pos_lnum (pos.pos_cnum - pos.pos_bol)
  else if pos.pos_lnum > 0 then
    Printf.sprintf "%s:%d" pos.pos_fname pos.pos_lnum
  else
    pos.pos_fname

let gnu_range {startp; endp} =
  let start = gnu_position startp in
  let ecol = endp.pos_cnum - endp.pos_bol in
  if endp = Lexing.dummy_pos || endp = startp then
    start
  else if endp.pos_fname <> startp.pos_fname then
    start ^ "-" ^ gnu_position endp
  else if endp.pos_lnum <> startp.pos_lnum then
    Printf.sprintf "%s-%d.%d" start endp.pos_lnum ecol
  else if endp.pos_cnum <> startp.pos_cnum && startp.pos_cnum > -1 then
    Printf.sprintf "%s-%d" start ecol
  else
    start

let warning range fmt =
  Format.eprintf "%s: (offset %d) warning: " (gnu_range range) range.startp.pos_cnum;
  Format.kfprintf (fun ppf -> Format.pp_print_string ppf "\n")
    Format.err_formatter
    fmt

let error range fmt =
  Format.eprintf "%s: (offset %d) error: " (gnu_range range) range.startp.pos_cnum;
  Format.kfprintf (fun ppf -> Format.pp_print_string ppf "\n")
    Format.err_formatter
    fmt

let fatal_error range fmt =
  Format.eprintf "%s: (offset %d) error: " (gnu_range range) range.startp.pos_cnum;
  Format.kfprintf (fun ppf -> Format.pp_print_string ppf "\n"; exit 1)
    Format.err_formatter
    fmt
