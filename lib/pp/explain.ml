(* Presentation of preprocessing results: linearized text, expansion trees
   for a source position, origins of output tokens, AST dumps. *)

open Pplex
open Ppast
open Expand

let spelling (toks : otoken list) =
  let b = Buffer.create 64 in
  List.iteri (fun i t ->
      if i > 0 && t.space then Buffer.add_char b ' ';
      Buffer.add_string b t.text)
    toks;
  Buffer.contents b

(* The source token where the expansion producing [t] was invoked *)
let rec expansion_point t =
  match t.origin with
  | Source {file; line; index} -> (file, line, index)
  | Body {exp; _} | Arg {exp; _} | Stringified {exp; _} | Pasted {exp; _} | Builtin {exp} ->
    expansion_point exp.name

let position_string session (file, (line : line), index) =
  match Hashtbl.find_opt session.files file with
  | None -> file
  | Some f ->
    match Ppast.position f line line.tokens.(index).pos with
    | Some p -> Printf.sprintf "%s:%d:%d" p.file p.line_number (p.column + 1)
    | None -> file

(* Text of the output, one line per source line of the expansion points *)
let linearize session (tokens : otoken array) =
  let b = Buffer.create 4096 in
  let last = ref None in
  Array.iter (fun t ->
      let file, line, index = expansion_point t in
      let key = match Hashtbl.find_opt session.files file with
        | Some f ->
          (match Ppast.position f line line.tokens.(index).pos with
           | Some p -> Some (file, p.line_number)
           | None -> None)
        | None -> None
      in
      begin match !last with
        | None -> ()
        | Some k when k = key -> if t.space then Buffer.add_char b ' '
        | Some _ -> Buffer.add_char b '\n'
      end;
      last := Some key;
      Buffer.add_string b t.text)
    tokens;
  if !last <> None then Buffer.add_char b '\n';
  Buffer.contents b

(* Expansions an output token went through, innermost first *)
let rec ancestors t =
  match t.origin with
  | Source _ -> []
  | Body {exp; _} | Stringified {exp; _} | Builtin {exp} -> exp :: ancestors exp.name
  | Arg {exp; token; _} -> exp :: ancestors token
  | Pasted {exp; left; _} -> exp :: ancestors left

let final_result (r : result) exp =
  List.filter (fun t -> List.memq exp (ancestors t)) (Array.to_list r.tokens)

let definition_string session (m : macro) =
  match m.m_line with
  | None -> Printf.sprintf "%s is a builtin macro" m.m_name
  | Some l ->
    let text = String.concat "" (Array.to_list (Array.mapi (fun i (t : token) ->
        (if i > 1 && t.pre <> "" then " " else "") ^ t.text) l.tokens)) in
    let where = match Hashtbl.find_opt session.files m.m_file with
      | Some f ->
        (match Ppast.position f l 0 with
         | Some p -> Printf.sprintf "%s:%d" p.file p.line_number
         | None -> m.m_file)
      | None -> m.m_file
    in
    Printf.sprintf "%s  (%s)" text where

let invocation_text (e : expansion) =
  match e.args with
  | None -> e.name.text
  | Some args ->
    e.name.text ^ "(" ^ String.concat ", " (Array.to_list (Array.map spelling args)) ^ ")"

(* Render the expansion tree of [exp] *)
let rec render session (r : result) ?(final=true) indent b exp =
  let line fmt = Printf.ksprintf (fun s ->
      Buffer.add_string b (String.make indent ' '); Buffer.add_string b s;
      Buffer.add_char b '\n') fmt in
  line "%s" (invocation_text exp);
  line "  defined as: %s" (definition_string session exp.macro);
  let same a b = match a, b with
    | Rescan e, Rescan e' -> e == e'
    | Argument (e, i), Argument (e', j) -> e == e' && i = j
    | Top, Top | Directive, Directive -> true
    | _ -> false
  in
  let children ctx = List.filter (fun e -> same e.context ctx) r.expansions in
  begin match exp.args, exp.macro.m_params with
    | Some args, Some params ->
      Array.iteri (fun i a ->
          let name = params.names.(i) in
          line "  argument %s: %s" name (spelling a);
          match exp.expanded_args.(i) with
          | Some e when spelling e <> spelling a ->
            List.iter (render session r ~final:false (indent + 4) b)
              (children (Argument (exp, i)));
            line "    expands to: %s" (spelling e)
          | _ -> ())
        args
    | _ -> ()
  end;
  line "  substitution: %s" (spelling exp.result);
  let nested = children (Rescan exp) in
  if nested <> [] then begin
    line "  rescan:";
    List.iter (render session r ~final:false (indent + 4) b) nested
  end;
  if final then line "  result: %s" (spelling (final_result r exp))

(* Top-level expansions invoked at a source token *)
let expansions_at (r : result) (l : line) index =
  List.filter (fun e ->
      match e.name.origin with
      | Source {line; index = i; _} -> line == l && i = index
      | _ -> false)
    r.expansions

let explain session (r : result) ~file ~line_number ~column =
  match Hashtbl.find_opt session.files file with
  | None -> Printf.sprintf "%s: unknown file\n" file
  | Some f ->
    match Ppast.token_at f ~line_number ~column with
    | None -> Printf.sprintf "%s:%d:%d: no token here\n" file line_number (column + 1)
    | Some (pl, index) ->
      let tok = pl.line.tokens.(index) in
      match expansions_at r pl.line index with
      | [] ->
        Printf.sprintf "%s:%d:%d: '%s' is not expanded%s\n" file line_number (column + 1)
          tok.text
          (if pl.directive <> None then " (directive line)" else "")
      | exps ->
        let b = Buffer.create 256 in
        List.iteri (fun i e ->
            if i > 0 then Buffer.add_char b '\n';
            render session r 0 b e)
          exps;
        Buffer.contents b

(* Where an output token comes from *)
let rec origin_string session t =
  let pos t = position_string session (expansion_point t) in
  match t.origin with
  | Source {file; line; index} -> Printf.sprintf "source %s" (position_string session (file, line, index))
  | Body {exp; index} ->
    Printf.sprintf "token %d of the body of %s, expanded at %s" index exp.macro.m_name
      (pos exp.name)
  | Arg {exp; param; token} ->
    let name = match exp.macro.m_params with
      | Some p -> p.names.(param) | None -> string_of_int param in
    Printf.sprintf "argument %s of %s at %s, from %s" name exp.macro.m_name (pos exp.name)
      (origin_string session token)
  | Stringified {exp; param} ->
    let name = match exp.macro.m_params with
      | Some p -> p.names.(param) | None -> string_of_int param in
    Printf.sprintf "#%s in %s at %s" name exp.macro.m_name (pos exp.name)
  | Pasted {exp; left; right} ->
    Printf.sprintf "'%s' ## '%s' in %s at %s" left.text right.text exp.macro.m_name
      (pos exp.name)
  | Builtin {exp} -> Printf.sprintf "builtin %s at %s" exp.macro.m_name (pos exp.name)

(* AST dump *)

let directive_name = function
  | Define {params = None; name; _} -> "define " ^ name.text
  | Define {params = Some p; name; _} ->
    Printf.sprintf "define %s(%s)" name.text (String.concat ", " (Array.to_list p.names))
  | Undef t -> "undef " ^ t.text
  | Include {header = Quoted n; kind; _} ->
    (if kind = Include_next then "include_next" else "include") ^ " \"" ^ n ^ "\""
  | Include {header = Angled n; kind; _} ->
    (if kind = Include_next then "include_next" else "include") ^ " <" ^ n ^ ">"
  | Include {header = Computed; _} -> "include (computed)"
  | If _ -> "if" | Ifdef t -> "ifdef " ^ t.text | Ifndef t -> "ifndef " ^ t.text
  | Elif _ -> "elif" | Else -> "else" | Endif -> "endif"
  | Line _ -> "line" | Error _ -> "error" | Warning _ -> "warning"
  | Pragma _ -> "pragma" | Ignored k -> k | Null -> "null directive"
  | Invalid msg -> "invalid: " ^ msg

let dump_ast (f : Ppast.file) =
  let b = Buffer.create 1024 in
  let line_no (pl : pline) =
    match Ppast.line_index f pl.line with Some i -> f.first_lines.(i) | None -> 0 in
  let rec items indent l = List.iter (item indent) l
  and item indent = function
    | Text lines ->
      let first = List.hd lines in
      Printf.bprintf b "%s%d: text, %d line%s, %d tokens\n" (String.make indent ' ')
        (line_no first) (List.length lines) (if List.length lines > 1 then "s" else "")
        (List.fold_left (fun n (pl : pline) -> n + Array.length pl.line.tokens) 0 lines)
    | Directive pl ->
      Printf.bprintf b "%s%d: #%s\n" (String.make indent ' ') (line_no pl)
        (directive_name (Option.get pl.directive))
    | Conditional c ->
      List.iter (fun br ->
          Printf.bprintf b "%s%d: #%s\n" (String.make indent ' ') (line_no br.opening)
            (directive_name (Option.get br.opening.directive));
          items (indent + 2) br.body)
        c.branches;
      match c.endif with
      | Some e -> Printf.bprintf b "%s%d: #endif\n" (String.make indent ' ') (line_no e)
      | None -> Printf.bprintf b "%s(unterminated)\n" (String.make indent ' ')
  in
  items 0 f.items;
  Buffer.contents b

let diagnostic_string session (d : diagnostic) =
  let where = match diagnostic_position session d with
    | Some p -> Printf.sprintf "%s:%d:%d: " p.file p.line_number (p.column + 1)
    | None -> ""
  in
  Printf.sprintf "%s%s: %s" where (match d.severity with Err -> "error" | Warn -> "warning")
    d.message
