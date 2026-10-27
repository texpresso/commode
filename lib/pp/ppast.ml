(* The preprocessor AST: a structured, lossless view of a source file, before
   any macro substitution.

   A file is a sequence of logical lines. Each line is either text (a run of
   tokens) or a directive, parsed once when the line is lexed. Conditional
   directives are grouped into a tree. Line objects are shared between
   versions of a file: an edit only replaces the lines it touches, which is
   what the expander relies on to reuse previous work. *)

open Pplex

type include_kind = Include | Include_next | Import

type header =
  | Quoted of string
  | Angled of string
  | Computed            (* operand needs macro expansion *)

type params = {
  names: string array;          (* the variadic parameter is __VA_ARGS__ or named *)
  variadic: bool;
}

type definition = {
  name: token;
  params: params option;        (* None for object-like macros *)
  body: token array;
}

type directive =
  | Define of definition
  | Undef of token
  | Include of { kind: include_kind; header: header; operands: token array }
  | If of token array
  | Ifdef of token
  | Ifndef of token
  | Elif of token array
  | Else
  | Endif
  | Line of token array         (* #line, or a "# 12 file" line marker *)
  | Error of token array
  | Warning of token array
  | Pragma of token array
  | Ignored of string           (* #ident, #sccs, #assert, #unassert *)
  | Null                        (* a lone # *)
  | Invalid of string           (* malformed directive, with an error message *)

(* A line, with its directive if any *)
type pline = {
  line: line;
  directive: directive option;
}

type item =
  | Text of pline list          (* consecutive text lines *)
  | Directive of pline          (* a non-conditional directive *)
  | Conditional of conditional

and conditional = {
  branches: branch list;        (* #if/#ifdef/#ifndef, #elif..., #else *)
  endif: pline option;          (* None if unterminated *)
}

and branch = {
  opening: pline;
  body: item list;
}

type file = {
  path: string;
  version: int;
  source: string;
  lines: pline array;
  offsets: int array;           (* offset of each line in [source] *)
  first_lines: int array;       (* physical line number (1-based) of each line *)
  index: (int, int) Hashtbl.t;  (* line id -> index in [lines] *)
  items: item list;
}

(* Directives *)

let slice a i = if i >= Array.length a then [||] else Array.sub a i (Array.length a - i)

let is_punct (t : token) s = t.kind = Punct && t.text = s

let parse_define (args : token array) =
  if Array.length args = 0 then Invalid "macro name missing"
  else begin
    let name = args.(0) in
    if name.kind <> Ident then Invalid "macro names must be identifiers"
    else if name.text = "defined" then Invalid "\"defined\" cannot be used as a macro name"
    else if Array.length args > 1 && is_punct args.(1) "(" && args.(1).pre = "" then begin
      (* function-like: parse the parameter list *)
      let n = Array.length args in
      let rec params i acc =
        if i >= n then Stdlib.Error "missing ')' in macro parameter list"
        else
          let t = args.(i) in
          if is_punct t "..." then
            if i + 1 < n && is_punct args.(i + 1) ")" then
              Ok (List.rev ("__VA_ARGS__" :: acc), true, i + 2)
            else Stdlib.Error "missing ')' after \"...\""
          else if t.kind = Ident then begin
            if t.text = "__VA_ARGS__" then
              Stdlib.Error "__VA_ARGS__ can not be used as a parameter name"
            else if List.mem t.text acc then
              Stdlib.Error (Printf.sprintf "duplicate macro parameter \"%s\"" t.text)
            else if i + 1 < n && is_punct args.(i + 1) "," then params (i + 2) (t.text :: acc)
            else if i + 1 < n && is_punct args.(i + 1) ")" then
              Ok (List.rev (t.text :: acc), false, i + 2)
            else if i + 2 < n && is_punct args.(i + 1) "..." && is_punct args.(i + 2) ")" then
              Ok (List.rev (t.text :: acc), true, i + 3)
            else Stdlib.Error "expected ',' or ')' in macro parameter list"
          end
          else if is_punct t ")" && acc = [] then Ok ([], false, i + 1)
          else Stdlib.Error "expected parameter name"
      in
      match params 2 [] with
      | Stdlib.Error msg -> Invalid msg
      | Ok (names, variadic, start) ->
        let body = slice args start in
        let names = Array.of_list names in
        let is_param (t : token) = t.kind = Ident && Array.mem t.text names in
        let nb = Array.length body in
        let rec check i =
          if i >= nb then None
          else if is_punct body.(i) "#" && not (i + 1 < nb && is_param body.(i + 1)) then
            Some "'#' is not followed by a macro parameter"
          else check (i + 1)
        in
        if nb > 0 && (is_punct body.(0) "##" || is_punct body.(nb - 1) "##") then
          Invalid "'##' cannot appear at either end of a macro expansion"
        else match check 0 with
          | Some msg -> Invalid msg
          | None -> Define { name; params = Some { names; variadic }; body }
    end else begin
      let body = slice args 1 in
      let nb = Array.length body in
      if nb > 0 && (is_punct body.(0) "##" || is_punct body.(nb - 1) "##") then
        Invalid "'##' cannot appear at either end of a macro expansion"
      else Define { name; params = None; body }
    end
  end

let parse_include kind (line : line) (args : token array) =
  let header =
    if Array.length args = 0 then None
    else match args.(0) with
      | {kind = String_lit; text; _} when text.[0] = '"' ->
        Some (Quoted (String.sub text 1 (String.length text - 2)))
      | t when is_punct t "<" ->
        (* the header name is the source text up to the next '>' *)
        let close = ref None in
        Array.iteri (fun i (t : token) -> if !close = None && i > 0 && is_punct t ">" then close := Some t)
          args;
        begin match !close with
          | None -> None
          | Some c ->
            let start = args.(0).pos + 1 in
            Some (Angled (remove_splices (String.sub line.raw start (c.pos - start))))
        end
      | _ -> Some Computed
  in
  match header with
  | None -> Invalid "#include expects \"FILENAME\" or <FILENAME>"
  | Some header -> Include { kind; header; operands = args }

let parse_directive (line : line) =
  let toks = line.tokens in
  if Array.length toks = 1 then Null
  else
    let name = toks.(1) and args = slice toks 2 in
    match name.kind, name.text with
    | Number, _ -> Line (slice toks 1)
    | Ident, "define" -> parse_define args
    | Ident, "undef" ->
      if Array.length args = 0 || args.(0).kind <> Ident then Invalid "no macro name given in #undef directive"
      else Undef args.(0)
    | Ident, ("include" | "include_next" | "import" as k) ->
      parse_include (match k with "include" -> Include | "import" -> Import | _ -> Include_next)
        line args
    | Ident, "if" -> If args
    | Ident, ("ifdef" | "ifndef" as k) ->
      if Array.length args = 0 || args.(0).kind <> Ident then
        Invalid (Printf.sprintf "no macro name given in #%s directive" k)
      else if k = "ifdef" then Ifdef args.(0) else Ifndef args.(0)
    | Ident, "elif" -> Elif args
    | Ident, "else" -> Else
    | Ident, "endif" -> Endif
    | Ident, "line" -> Line args
    | Ident, "error" -> Error args
    | Ident, "warning" -> Warning args
    | Ident, "pragma" -> Pragma args
    | Ident, ("ident" | "sccs" | "assert" | "unassert" as k) -> Ignored k
    | _, d -> Invalid (Printf.sprintf "invalid preprocessing directive #%s" d)

let make_pline line =
  { line; directive = (if is_directive line then Some (parse_directive line) else None) }

(* Tree *)

let build_items (lines : pline list) : item list =
  (* returns the items up to a closing directive (#elif, #else, #endif) *)
  let rec items acc text lines =
    let flush acc = match text with [] -> acc | t -> Text (List.rev t) :: acc in
    match lines with
    | [] -> List.rev (flush acc), None, []
    | ({directive = None; _} as l) :: rest -> items acc (l :: text) rest
    | ({directive = Some d; _} as l) :: rest ->
      match d with
      | If _ | Ifdef _ | Ifndef _ ->
        let cond, rest = conditional l rest in
        items (Conditional cond :: flush acc) [] rest
      | Elif _ | Else | Endif -> List.rev (flush acc), Some l, rest
      | _ -> items (Directive l :: flush acc) [] rest
  and conditional opening lines =
    let body, closing, rest = items [] [] lines in
    let branch = { opening; body } in
    match closing with
    | None -> { branches = [branch]; endif = None }, rest
    | Some ({directive = Some Endif; _} as e) -> { branches = [branch]; endif = Some e }, rest
    | Some next ->
      let cond, rest = conditional next rest in
      { cond with branches = branch :: cond.branches }, rest
  in
  let rec top acc lines =
    let body, closing, rest = items [] [] lines in
    let acc = List.rev_append body acc in
    match closing with
    | None -> List.rev acc
    | Some stray -> top (Directive stray :: acc) rest
  in
  top [] lines

let version_counter = ref 0

let make_file path source (lines : pline array) =
  incr version_counter;
  let n = Array.length lines in
  let offsets = Array.make n 0 and first_lines = Array.make n 1 in
  let index = Hashtbl.create (max 16 n) in
  let off = ref 0 and ln = ref 1 in
  Array.iteri (fun i (l : pline) ->
      offsets.(i) <- !off;
      first_lines.(i) <- !ln;
      Hashtbl.replace index l.line.lid i;
      off := !off + String.length l.line.raw;
      ln := !ln + newline_count l.line)
    lines;
  { path; version = !version_counter; source; lines; offsets; first_lines; index;
    items = build_items (Array.to_list lines) }

let of_string path source =
  make_file path source (Array.of_list (List.map make_pline (lex_lines source)))

let to_string file =
  String.concat "" (Array.to_list (Array.map (fun l -> l.line.raw) file.lines))

(* Find the index of the line containing [offset] *)
let line_at file offset =
  let rec search lo hi =
    if lo >= hi then lo
    else
      let mid = (lo + hi + 1) / 2 in
      if file.offsets.(mid) <= offset then search mid hi else search lo (mid - 1)
  in
  if Array.length file.lines = 0 then 0 else search 0 (Array.length file.lines - 1)

(* Replace [length] bytes at [offset] by [text]. Only the lines touched by
   the edit are relexed; the other line objects are reused. *)
let edit file ~offset ~length ~text =
  let src = file.source in
  let n = Array.length file.lines in
  if offset < 0 || length < 0 || offset + length > String.length src then
    invalid_arg "Ppast.edit";
  let source =
    String.sub src 0 offset ^ text ^
    String.sub src (offset + length) (String.length src - offset - length)
  in
  let delta = String.length text - length in
  if n = 0 then of_string file.path source
  else begin
    let first = line_at file offset in
    (* an edit at the very start of a line can affect the previous line,
       e.g. when deleting a newline or inserting after a backslash *)
    let first = if first > 0 && file.offsets.(first) = offset then first - 1 else first in
    let edit_end = offset + length in
    (* old line boundaries after the edit, shifted to the new source *)
    let old_end i =
      if i + 1 < n then file.offsets.(i + 1) else String.length src
    in
    let start = file.offsets.(first) in
    (* an old line starting after the edit, at [pos] once shifted: lexing
       from there gives back the old lines *)
    let old_line_at pos =
      let k = line_at file (pos - delta) in
      if k < n && file.offsets.(k) >= edit_end && file.offsets.(k) + delta = pos
      then Some k else None
    in
    (* keep the old line object when the text did not change *)
    let reuse_or_make (line : line) pos =
      let k = line_at file pos in
      if k < first + 1 && k < n && file.offsets.(k) = pos
         && pos + String.length line.raw <= offset
         && file.lines.(k).line.raw = line.raw
      then file.lines.(k)
      else make_pline line
    in
    let rec relex pos k acc =
      (* [k]: first old line that may still be reused *)
      if pos >= String.length source then List.rev acc, n
      else begin match old_line_at pos with
      | Some k' when pos > start -> List.rev acc, k'
      | _ ->
        let line, next = lex_line source pos in
        let acc = reuse_or_make line pos :: acc in
        (* skip old lines ending before [next] *)
        let rec resync k =
          if k >= n then None
          else
            let e = old_end k in
            if e <= edit_end then resync (k + 1)
            else if e + delta = next then Some (k + 1)
            else if e + delta > next then None
            else resync (k + 1)
        in
        match resync k with
        | Some k' -> List.rev acc, k'
        | None -> relex next k acc
      end
    in
    let fresh, reuse_from = relex start first [] in
    let lines = Array.concat [
        Array.sub file.lines 0 first;
        Array.of_list fresh;
        Array.sub file.lines reuse_from (n - reuse_from);
      ] in
    make_file file.path source lines
  end

(* Positions *)

type position = {
  file: string;
  line_number: int;     (* 1-based physical line *)
  column: int;          (* 0-based byte column *)
  offset: int;          (* byte offset in the file *)
}

let line_index file (l : line) = Hashtbl.find_opt file.index l.lid

let position file (l : line) pos =
  match line_index file l with
  | None -> None
  | Some i ->
    let nl = newlines_before l pos in
    let bol =
      match String.rindex_from_opt l.raw (max 0 (pos - 1)) '\n' with
      | Some k when pos > 0 && k < pos -> k + 1
      | _ -> 0
    in
    let column = if nl = 0 then pos else pos - bol in
    Some { file = file.path; line_number = file.first_lines.(i) + nl;
           column; offset = file.offsets.(i) + pos }

(* The token at a given physical line and column, if any *)
let token_at file ~line_number ~column =
  let result = ref None in
  Array.iteri (fun i (pl : pline) ->
      let first = file.first_lines.(i) in
      if !result = None && first <= line_number
         && line_number <= first + newline_count pl.line then
        Array.iteri (fun k (t : token) ->
            match position file pl.line t.pos with
            | Some p when p.line_number = line_number
                       && p.column <= column && column < p.column + String.length t.raw ->
              result := Some (pl, k)
            | _ -> ())
          pl.line.tokens)
    file.lines;
  !result
