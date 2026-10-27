(* Glue between the preprocessor and the C parser: the linearized
   preprocessing tokens are converted to parser tokens, with source
   positions. *)

open Pp
open C11parser

(* Line markers ("# 12 "file"" or "#line 12 "file"") with literal operands
   remap the positions of the following lines. They are found statically,
   which covers the output of other preprocessors. *)
let markers = Hashtbl.create 16

let line_markers (f : Ppast.file) =
  match Hashtbl.find_opt markers f.path with
  | Some (version, m) when version = f.version -> m
  | _ ->
    let m = ref [] in
    Array.iteri (fun i (pl : Ppast.pline) ->
        match pl.directive with
        | Some (Line toks) when Array.length toks > 0 && toks.(0).kind = Number ->
          begin match int_of_string_opt toks.(0).text with
            | Some n ->
              let name =
                if Array.length toks > 1 && toks.(1).kind = String_lit then
                  let t = toks.(1).text in
                  Some (Scanf.unescaped (String.sub t 1 (String.length t - 2)))
                else None
              in
              (* the line after the marker has number n *)
              let next_physical = f.first_lines.(i) + Pplex.newline_count pl.line in
              m := (i, n - next_physical, name) :: !m
            | None -> ()
          end
        | _ -> ())
      f.lines;
    let m = Array.of_list (List.rev !m) in
    Hashtbl.replace markers f.path (f.version, m);
    m

let presumed (f : Ppast.file) line_index (p : Ppast.position) =
  let m = line_markers f in
  let delta = ref 0 and name = ref f.path in
  Array.iter (fun (i, d, n) ->
      if i < line_index then begin
        delta := d;
        Option.iter (fun n -> name := n) n
      end)
    m;
  !name, p.line_number + !delta

let positions session (t : Expand.otoken) =
  match Expand.site t with
  | None -> Lexing.dummy_pos, Lexing.dummy_pos
  | Some (path, line, index) ->
    match Hashtbl.find_opt session.Expand.files path with
    | None -> Lexing.dummy_pos, Lexing.dummy_pos
    | Some f ->
      let tok = line.tokens.(index) in
      match Ppast.position f line tok.pos, Ppast.line_index f line with
      | Some p, Some i ->
        let fname, lnum = presumed f i p in
        let start = { Lexing.pos_fname = fname; pos_lnum = lnum;
                      pos_bol = p.offset - p.column; pos_cnum = p.offset } in
        start, { start with pos_cnum = p.offset + String.length tok.raw }
      | _ -> Lexing.dummy_pos, Lexing.dummy_pos

let error (startp, endp) fmt = Utils.fatal_error { Utils.startp; endp } fmt

(* Convert a preprocessing token with the C lexer *)
let c_token (t : Expand.otoken) (startp, endp) =
  match t.kind with
  | Punct when t.text = "#" || t.text = "##" ->
    error (startp, endp) "stray '%s' in program" t.text
  | Other -> error (startp, endp) "stray '%s' in program" t.text
  | _ ->
    let lexbuf = Lexing.from_string t.text in
    Lexing.set_position lexbuf startp;
    let tok = Lexer.initial lexbuf in
    if lexbuf.lex_curr_pos <> String.length t.text then
      error (startp, endp) "invalid token '%s'" t.text;
    tok

let tokens session (r : Expand.result) =
  Array.map (fun t ->
      let pos = positions session t in
      c_token t pos, fst pos, snd pos)
    r.tokens

let report_diagnostics session (r : Expand.result) =
  List.iter (fun d -> prerr_endline (Explain.diagnostic_string session d)) r.diagnostics;
  List.exists (fun (d : Expand.diagnostic) -> d.severity = Err) r.diagnostics

(* Parse an array of tokens with positions *)
let parse ?(typedef_names=[]) toks =
  let lexbuf = Lexing.from_string "" in
  let i = ref 0 in
  let next (lexbuf : Lexing.lexbuf) =
    if !i >= Array.length toks then begin
      if !i > 0 then begin
        let _, _, endp = toks.(Array.length toks - 1) in
        lexbuf.lex_start_p <- endp; lexbuf.lex_curr_p <- endp
      end;
      Tokens.EOF
    end else begin
      let tok, startp, endp = toks.(!i) in
      incr i;
      lexbuf.lex_start_p <- startp;
      lexbuf.lex_curr_p <- endp;
      tok
    end
  in
  snd (Context.with_context typedef_names @@ fun () ->
       let lex_state = Lex_state.make next in
       try Parser.translation_unit_file (Lex_state.lexer lex_state) lexbuf
       with Parser.Error ->
         Utils.fatal_error (Utils.range_of_lexbuf lexbuf) "parse error")
