(* The expander: turns the preprocessor AST into a stream of tokens.

   Every output token records its origin: a source token, or a token
   produced by a macro expansion (from the macro body, from an argument, by
   stringification or token pasting). Expansions are recorded with their
   arguments and their result before rescanning, which is what an IDE needs
   to show how a piece of text expands.

   Reuse across edits: the output of each text segment (a run of lines whose
   expansion does not continue past it) and of each included file is
   memoized, together with the macro definitions it consulted. A segment is
   replayed when its lines are physically the same and the definitions it
   depends on have not changed. *)

open Pplex
open Ppast

module SMap = Map.Make (String)
module SSet = Set.Make (String)

(* Macros *)

type builtin =
  | B_file | B_line | B_counter | B_include_level | B_base_file | B_date | B_time

type macro = {
  m_name: string;
  m_params: params option;
  m_body: token array;
  m_file: string;                 (* file of the definition *)
  m_line: line option;            (* line of the definition *)
  m_builtin: builtin option;
}

(* Output tokens *)

type otoken = {
  kind: kind;
  text: string;
  space: bool;                    (* preceded by whitespace *)
  painted: bool;                  (* can never be expanded again *)
  origin: origin;
}

and origin =
  | Source of { file: string; line: line; index: int }
  | Body of { exp: expansion; index: int }
  | Arg of { exp: expansion; param: int; token: otoken }
  | Stringified of { exp: expansion; param: int }
  | Pasted of { exp: expansion; left: otoken; right: otoken }
  | Builtin of { exp: expansion }

and expansion = {
  e_id: int;
  macro: macro;
  name: otoken;                   (* the macro name, as invoked *)
  args: otoken list array option; (* arguments, as written *)
  mutable expanded_args: otoken list option array;  (* fully expanded, when used *)
  mutable result: otoken list;    (* replacement, before rescanning *)
  context: context;
}

and context =
  | Top                           (* expansion of source text *)
  | Rescan of expansion           (* during the rescan of another expansion *)
  | Argument of expansion * int   (* during the pre-expansion of an argument *)
  | Directive                     (* in the operand of #if or #include *)

type severity = Err | Warn

type diagnostic = {
  severity: severity;
  site: (string * line * int) option;     (* file, line and token index *)
  message: string;
}

(* Memoization *)

type deps = {
  d_macros: (string * macro option) list;
  d_counter: int option;
  d_once: (string * bool) list;
  d_files: (string * int) list;           (* included files and their version *)
  d_lines: (string * line * int) list;    (* __LINE__ values *)
  d_level: int option;                    (* __INCLUDE_LEVEL__ *)
}

type effects = {
  f_macros: macro option SMap.t;
  f_counter: int;
  f_once: SSet.t;
}

type recorded = {
  deps: deps;
  effects: effects;
  output: otoken list;                    (* in order *)
  expansions: expansion list;             (* in order *)
  diagnostics: diagnostic list;
}

type text_entry = {
  t_lines: line list;                     (* lines of the segment *)
  t_next: line option option;             (* line peeked after the segment *)
  t_line_state: int * string;             (* #line state at the start *)
  t_recorded: recorded;
  mutable t_used: int;
}

type include_entry = {
  i_version: int;
  i_recorded: recorded;
  mutable i_used: int;
}

(* A recorder collects what a segment reads and writes *)
type recorder = {
  mutable r_macros: (string * macro option) list;
  r_seen: (string, unit) Hashtbl.t;
  mutable r_written: macro option SMap.t;
  mutable r_counter_in: int option;
  mutable r_counter: int;
  mutable r_once_reads: (string * bool) list;
  mutable r_once: SSet.t;
  mutable r_files: (string * int) list;
  mutable r_lines: (string * line * int) list;
  r_start_level: int;                     (* include depth when recording started *)
  mutable r_level: bool;                  (* depends on the include depth *)
  mutable r_output: otoken list;          (* reversed *)
  mutable r_expansions: expansion list;   (* reversed *)
  mutable r_diagnostics: diagnostic list; (* reversed *)
}

(* Sessions *)

type options = {
  quote_dirs: string list;        (* -iquote *)
  include_dirs: string list;      (* -I *)
  system_dirs: string list;       (* -isystem and defaults *)
  defines: (string * string option) list;   (* -D name=value, -U name (None) *)
  target: Target.t;
  date: string;                   (* value of __DATE__, fixed for reproducibility *)
  time: string;
  file_prefix_map: (string * string) list;  (* -file-prefix-map OLD=NEW, for __FILE__ *)
}

let default_options = {
  quote_dirs = []; include_dirs = []; system_dirs = []; defines = [];
  target = Target.default;
  date = "\"Jan  1 1970\""; time = "\"00:00:00\"";
  file_prefix_map = [];
}

type stats = {
  mutable text_hits: int;
  mutable text_misses: int;
  mutable include_hits: int;
  mutable include_misses: int;
}

type session = {
  options: options;
  files: (string, Ppast.file) Hashtbl.t;
  read_file: string -> string option;
  text_cache: (int, text_entry) Hashtbl.t;        (* first line id -> entry *)
  include_cache: (string, include_entry) Hashtbl.t;
  macros_of_lines: (int, macro) Hashtbl.t;        (* line id -> definition *)
  mutable generation: int;
  stats: stats;
}

let read_from_disk path =
  match open_in_bin path with
  | ic ->
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic; Some s
  | exception Sys_error _ -> None

let create ?(read_file = read_from_disk) options = {
  options; files = Hashtbl.create 16; read_file;
  text_cache = Hashtbl.create 1024; include_cache = Hashtbl.create 64;
  macros_of_lines = Hashtbl.create 256; generation = 0;
  stats = { text_hits = 0; text_misses = 0; include_hits = 0; include_misses = 0 };
}

let set_file session path contents =
  Hashtbl.replace session.files path (Ppast.of_string path contents)

let edit session path ~offset ~length ~text =
  match Hashtbl.find_opt session.files path with
  | None -> invalid_arg ("Expand.edit: unknown file " ^ path)
  | Some f -> Hashtbl.replace session.files path (Ppast.edit f ~offset ~length ~text)

let find_file session path =
  match Hashtbl.find_opt session.files path with
  | Some f -> Some f
  | None ->
    match session.read_file path with
    | None -> None
    | Some contents ->
      let f = Ppast.of_string path contents in
      Hashtbl.replace session.files path f;
      Some f

(* Expansion state *)

type state = {
  session: session;
  mutable env: macro SMap.t;
  mutable counter: int;
  mutable once: SSet.t;
  mutable recorders: recorder list;
  mutable includes: (string * string) list;   (* file path, directory where found *)
  mutable line_state: int * string;           (* #line: delta and presumed name *)
  base_file: string;
  mutable expansion_counter: int;
}

let new_recorder start_level = {
  r_macros = []; r_seen = Hashtbl.create 16; r_written = SMap.empty;
  r_counter_in = None; r_counter = 0; r_once_reads = []; r_once = SSet.empty;
  r_files = []; r_lines = []; r_start_level = start_level; r_level = false;
  r_output = []; r_expansions = []; r_diagnostics = [];
}

let current_file st = match st.includes with (f, _) :: _ -> f | [] -> st.base_file

let lookup st name =
  let v = SMap.find_opt name st.env in
  List.iter (fun r ->
      if not (SMap.mem name r.r_written) && not (Hashtbl.mem r.r_seen name) then begin
        Hashtbl.add r.r_seen name ();
        r.r_macros <- (name, v) :: r.r_macros
      end)
    st.recorders;
  v

let set_macro st name v =
  st.env <- (match v with Some m -> SMap.add name m st.env | None -> SMap.remove name st.env);
  List.iter (fun r -> r.r_written <- SMap.add name v r.r_written) st.recorders

let next_counter st =
  let v = st.counter in
  List.iter (fun r ->
      if r.r_counter_in = None && r.r_counter = 0 then r.r_counter_in <- Some v;
      r.r_counter <- r.r_counter + 1)
    st.recorders;
  st.counter <- v + 1;
  v

let read_once st path =
  let v = SSet.mem path st.once in
  List.iter (fun r ->
      if not (SSet.mem path r.r_once) && not (List.mem_assoc path r.r_once_reads) then
        r.r_once_reads <- (path, v) :: r.r_once_reads)
    st.recorders;
  v

let add_once st path =
  st.once <- SSet.add path st.once;
  List.iter (fun r -> r.r_once <- SSet.add path r.r_once) st.recorders

let read_file_dep st path version =
  List.iter (fun r ->
      if not (List.mem_assoc path r.r_files) then r.r_files <- (path, version) :: r.r_files)
    st.recorders

let emit st t =
  List.iter (fun r -> r.r_output <- t :: r.r_output) st.recorders

let record_expansion st e =
  List.iter (fun r -> r.r_expansions <- e :: r.r_expansions) st.recorders

let report st severity site fmt =
  Printf.ksprintf (fun message ->
      let d = { severity; site; message } in
      List.iter (fun r -> r.r_diagnostics <- d :: r.r_diagnostics) st.recorders)
    fmt

(* Run [f] with a fresh recorder, returning what it recorded *)
let recording st f =
  let r = new_recorder (List.length st.includes) in
  st.recorders <- r :: st.recorders;
  let finish () = st.recorders <- List.tl st.recorders in
  (match f () with () -> finish () | exception e -> finish (); raise e);
  { deps = { d_macros = List.rev r.r_macros; d_counter = r.r_counter_in;
             d_once = r.r_once_reads; d_files = r.r_files; d_lines = r.r_lines;
             d_level = (if r.r_level then Some r.r_start_level else None) };
    effects = { f_macros = r.r_written; f_counter = r.r_counter; f_once = r.r_once };
    output = List.rev r.r_output; expansions = List.rev r.r_expansions;
    diagnostics = List.rev r.r_diagnostics }

let physical_line_number st path (l : line) =
  match Hashtbl.find_opt st.session.files path with
  | None -> None
  | Some f ->
    match Ppast.line_index f l with
    | Some i -> Some f.first_lines.(i)
    | None -> None

let deps_valid st d =
  List.for_all (fun (name, v) ->
      match SMap.find_opt name st.env, v with
      | None, None -> true
      | Some m, Some m' -> m == m'
      | _ -> false)
    d.d_macros
  && (match d.d_counter with None -> true | Some c -> c = st.counter)
  && List.for_all (fun (p, v) -> SSet.mem p st.once = v) d.d_once
  && List.for_all (fun (p, version) ->
      match find_file st.session p with
      | Some f -> f.version = version
      | None -> false)
    d.d_files
  && List.for_all (fun (path, l, n) -> physical_line_number st path l = Some n) d.d_lines
  && (match d.d_level with None -> true | Some n -> n = List.length st.includes)

(* Replay recorded output and effects; dependencies are propagated to the
   enclosing recorders. *)
let replay st (r : recorded) =
  List.iter (fun (name, _) -> ignore (lookup st name)) r.deps.d_macros;
  List.iter (fun (p, _) -> ignore (read_once st p)) r.deps.d_once;
  List.iter (fun (p, v) -> read_file_dep st p v) r.deps.d_files;
  List.iter (fun dep -> List.iter (fun rc -> rc.r_lines <- dep :: rc.r_lines) st.recorders)
    r.deps.d_lines;
  if r.deps.d_level <> None then List.iter (fun rc -> rc.r_level <- true) st.recorders;
  if r.deps.d_counter <> None then
    List.iter (fun rc -> if rc.r_counter_in = None && rc.r_counter = 0 then
                  rc.r_counter_in <- Some st.counter) st.recorders;
  SMap.iter (fun name v -> set_macro st name v) r.effects.f_macros;
  st.counter <- st.counter + r.effects.f_counter;
  List.iter (fun rc -> rc.r_counter <- rc.r_counter + r.effects.f_counter) st.recorders;
  SSet.iter (fun p -> add_once st p) r.effects.f_once;
  List.iter (emit st) r.output;
  List.iter (record_expansion st) r.expansions;
  List.iter (fun d -> List.iter (fun rc -> rc.r_diagnostics <- d :: rc.r_diagnostics)
                st.recorders) r.diagnostics

(* Token streams

   Tokens are read from a stack of contexts, each holding the result of a
   macro expansion; the macro is disabled while its context is on the
   stack. Below the contexts is a base stream (source lines, or the tokens
   of an argument). *)

type ctx = {
  toks: otoken array;
  mutable pos: int;
  c_macro: macro;
  c_exp: expansion;
}

type stream = {
  mutable ctxs: ctx list;
  base_next: unit -> otoken option;
  mutable base_peeked: otoken option;
  outer: macro list;              (* macros disabled by an enclosing expansion *)
  base_context: context;
}

let make_stream ?(outer=[]) base_context base_next =
  { ctxs = []; base_next; base_peeked = None; outer; base_context }

let disabled s m =
  List.exists (fun c -> c.c_macro == m) s.ctxs || List.memq m s.outer

let base_peek s =
  match s.base_peeked with
  | Some t -> Some t
  | None -> let t = s.base_next () in s.base_peeked <- t; t

(* Next token, and the context it comes from *)
let rec next s =
  match s.ctxs with
  | c :: rest ->
    if c.pos < Array.length c.toks then begin
      let t = c.toks.(c.pos) in
      c.pos <- c.pos + 1;
      Some (t, Rescan c.c_exp)
    end else (s.ctxs <- rest; next s)
  | [] ->
    match base_peek s with
    | None -> None
    | Some t -> s.base_peeked <- None; Some (t, s.base_context)

(* Peek at the next token, popping exhausted contexts as GCC does *)
let rec peek s =
  match s.ctxs with
  | c :: rest ->
    if c.pos < Array.length c.toks then Some c.toks.(c.pos)
    else (s.ctxs <- rest; peek s)
  | [] -> base_peek s

let is_punct_tok t p = t.kind = Punct && t.text = p

let fresh_expansion st macro name args context =
  st.expansion_counter <- st.expansion_counter + 1;
  { e_id = st.expansion_counter; macro; name; args;
    expanded_args = (match args with Some a -> Array.make (Array.length a) None
                                   | None -> [||]);
    result = []; context }

let site_of_source = function
  | Source {file; line; index} -> Some (file, line, index)
  | _ -> None

let rec site t =
  match t.origin with
  | Source _ -> site_of_source t.origin
  | Body {exp; _} | Stringified {exp; _} | Builtin {exp} -> site exp.name
  | Arg {token; _} -> site token
  | Pasted {left; _} -> site left

(* Stringification (C11 6.10.3.2) *)
let stringify (toks : otoken list) =
  let b = Buffer.create 16 in
  Buffer.add_char b '"';
  List.iteri (fun i t ->
      if i > 0 && t.space then Buffer.add_char b ' ';
      if t.kind = String_lit || t.kind = Char_lit then
        String.iter (fun c ->
            if c = '"' || c = '\\' then Buffer.add_char b '\\';
            Buffer.add_char b c) t.text
      else Buffer.add_string b t.text)
    toks;
  Buffer.add_char b '"';
  Buffer.contents b

let date_time st = function
  | B_date -> st.session.options.date
  | B_time -> st.session.options.time
  | _ -> assert false

let quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter (fun c -> if c = '"' || c = '\\' then Buffer.add_char b '\\'; Buffer.add_char b c) s;
  Buffer.add_char b '"';
  Buffer.contents b

let presumed_line st (t : otoken) =
  match site t with
  | Some (path, line, index) ->
    begin match physical_line_number st path line with
      | Some n ->
        List.iter (fun r -> r.r_lines <- (path, line, n) :: r.r_lines) st.recorders;
        let tok = line.tokens.(index) in
        n + newlines_before line tok.pos + fst st.line_state
      | None -> 0
    end
  | None -> 0

(* A file name for __FILE__, its first prefix of -file-prefix-map replaced (as
   gcc's -fmacro-prefix-map): the code generated does not depend on where its
   sources were *)
let mapped_file st path =
  match List.find_opt (fun (old, _) -> String.starts_with ~prefix:old path)
          st.session.options.file_prefix_map with
  | Some (old, nw) -> nw ^ String.sub path (String.length old) (String.length path - String.length old)
  | None -> path

let builtin_value st b name =
  match b with
  | B_file -> String_lit, quote (mapped_file st (snd st.line_state))
  | B_base_file -> String_lit, quote (mapped_file st st.base_file)
  | B_line -> Number, string_of_int (presumed_line st name)
  | B_counter -> Number, string_of_int (next_counter st)
  | B_include_level ->
    let n = List.length st.includes - 1 in
    List.iter (fun r -> r.r_level <- true) st.recorders;
    Number, string_of_int (max 0 n)
  | B_date | B_time -> String_lit, date_time st b

(* Expand one token read from a stream: either output it, or push the
   expansion of the macro it names *)
let rec process st s out t context =
  if t.kind = Ident && t.text = "defined" && s.base_context = Directive
     && (match context with Rescan _ -> true | _ -> false) then
    defined_operator st s out t
  else if t.kind = Ident && not t.painted then
    match lookup st t.text with
    | Some m when disabled s m -> out { t with painted = true }
    | Some m ->
      begin match invoke st s m t context with
        | Some (exp, toks) ->
          s.ctxs <- { toks = Array.of_list toks; pos = 0; c_macro = m; c_exp = exp } :: s.ctxs
        | None -> out t
      end
    | None ->
      if t.text = "_Pragma" && (match peek s with Some p -> is_punct_tok p "(" | None -> false)
      then pragma_operator st s t
      else out t
  else out t

(* Expand all the macros of a stream, calling [out] on each token *)
and expand_stream st s out =
  match next s with
  | None -> ()
  | Some (t, context) -> process st s out t context; expand_stream st s out

(* "defined" produced by the expansion of a macro in a directive operand,
   whose operand is read unexpanded (as GCC and Clang do; C11 6.10.1/4
   leaves it undefined): MinGW's headers use it (__INTRINSIC_PROLOG) *)
and defined_operator st s out t =
  let operand = match next s with
    | Some (p, _) when is_punct_tok p "(" ->
      begin match next s with
        | Some (({kind = Ident; _} as n), _) ->
          begin match next s with
            | Some (c, _) when is_punct_tok c ")" -> Some n
            | _ -> None
          end
        | _ -> None
      end
    | Some (({kind = Ident; _} as n), _) -> Some n
    | _ -> None
  in
  match operand with
  | Some n ->
    let v = match lookup st n.text with Some _ -> "1" | None -> "0" in
    out { t with kind = Number; text = v; painted = false }
  | None -> report st Err (site t) "operator \"defined\" requires an identifier"

and pragma_operator st s t =
  ignore (next s);
  let arg = next s in
  let close = next s in
  match arg, close with
  | Some ({kind = String_lit; _}, _), Some (c, _) when is_punct_tok c ")" -> ()
  | _ -> report st Err (site t) "_Pragma takes a parenthesized string literal"

(* Try to invoke macro [m] whose name [name] was just read. Returns the
   expansion and its replacement list. *)
and invoke st s m name context =
  match m.m_builtin, m.m_params with
  | Some b, _ ->
    let exp = fresh_expansion st m name None context in
    let kind, text = builtin_value st b name in
    let tok = { kind; text; space = name.space; painted = false; origin = Builtin {exp} } in
    exp.result <- [tok];
    record_expansion st exp;
    Some (exp, [tok])
  | None, None ->
    let exp = fresh_expansion st m name None context in
    let result = substitute st s exp m [||] in
    exp.result <- result;
    record_expansion st exp;
    Some (exp, result)
  | None, Some params ->
    match peek s with
    | Some p when is_punct_tok p "(" ->
      ignore (next s);
      begin match collect_args st s m params name with
        | None -> None
        | Some args ->
          let exp = fresh_expansion st m name (Some args) context in
          record_expansion st exp;
          let result = substitute st s exp m args in
          exp.result <- result;
          Some (exp, result)
      end
    | _ -> None

and collect_args st s m params name =
  let nparams = Array.length params.names in
  let args = ref [] and current = ref [] and depth = ref 0 in
  let finish_arg () = args := List.rev !current :: !args; current := [] in
  let rec loop () =
    match next s with
    | None ->
      report st Err (site name) "unterminated argument list invoking macro \"%s\"" m.m_name;
      false
    | Some (t, _) ->
      if is_punct_tok t "(" then (incr depth; current := t :: !current; loop ())
      else if is_punct_tok t ")" then
        if !depth = 0 then (finish_arg (); true)
        else (decr depth; current := t :: !current; loop ())
      else if is_punct_tok t "," && !depth = 0
              && not (params.variadic && List.length !args = nparams - 1) then
        (finish_arg (); loop ())
      else (current := t :: !current; loop ())
  in
  if not (loop ()) then None
  else begin
    let args = List.rev !args in
    let args = match args, nparams with
      | [[]], 0 -> []
      | _ -> args
    in
    let nargs = List.length args in
    let args =
      if nargs = nparams - 1 && params.variadic then args @ [[]]
      else args
    in
    if List.length args <> nparams then begin
      if List.length args > nparams then
        report st Err (site name) "macro \"%s\" passed %d arguments, but takes just %d"
          m.m_name nargs nparams
      else
        report st Err (site name) "macro \"%s\" requires %d arguments, but only %d given"
          m.m_name nparams nargs;
      None
    end else Some (Array.of_list args)
  end

(* Fully expand an argument, with the macros of the current contexts
   disabled *)
and expand_arg st s exp i (arg : otoken list) =
  match exp.expanded_args.(i) with
  | Some e -> e
  | None ->
    let rest = ref arg in
    let base () = match !rest with [] -> None | t :: r -> rest := r; Some t in
    let outer = List.map (fun c -> c.c_macro) s.ctxs @ s.outer in
    let s' = make_stream ~outer (Argument (exp, i)) base in
    let out = ref [] in
    expand_stream st s' (fun t -> out := t :: !out);
    let e = List.rev !out in
    exp.expanded_args.(i) <- Some e;
    e

and substitute st s exp m (args : otoken list array) =
  let body = m.m_body in
  let n = Array.length body in
  let param_index (t : token) =
    match m.m_params with
    | Some p when t.kind = Ident ->
      let rec find i = if i >= Array.length p.names then None
        else if p.names.(i) = t.text then Some i else find (i + 1) in
      find 0
    | _ -> None
  in
  let is_paste i = i >= 0 && i < n && body.(i).kind = Punct && body.(i).text = "##" in
  let body_tok i space =
    let t = body.(i) in
    { kind = t.kind; text = t.text; space; painted = false; origin = Body {exp; index = i} }
  in
  let arg_toks p toks space =
    List.mapi (fun k (t : otoken) ->
        { t with space = (if k = 0 then space else t.space);
                 origin = Arg {exp; param = p; token = t} })
      toks
  in
  let acc = ref [] in             (* reversed result *)
  let last_empty = ref false in
  let paste_pending = ref false in
  let push (operand : otoken list) =
    if !paste_pending then begin
      paste_pending := false;
      match operand, !acc with
      | [], _ -> ()
      | _, _ when !last_empty -> acc := List.rev_append operand !acc; last_empty := false
      | r :: rest, l :: acc' ->
        let pasted = paste st exp l r in
        acc := List.rev_append rest (List.rev_append pasted acc');
        last_empty := false
      | _ :: _, [] -> acc := List.rev operand; last_empty := false
    end else begin
      acc := List.rev_append operand !acc;
      last_empty := operand = []
    end
  in
  let i = ref 0 in
  while !i < n do
    let t = body.(!i) in
    let space = if !i = 0 then exp.name.space else t.pre <> "" in
    if m.m_params <> None && t.kind = Punct && t.text = "#" && !i + 1 < n
       && param_index body.(!i + 1) <> None then begin
      let p = Option.get (param_index body.(!i + 1)) in
      push [{ kind = String_lit; text = stringify args.(p); space; painted = false;
              origin = Stringified {exp; param = p} }];
      i := !i + 2
    end else if t.kind = Punct && t.text = "##" then begin
      (* GNU comma elision: , ## __VA_ARGS__ with no variadic argument *)
      let va = match m.m_params with
        | Some p when p.variadic -> Some (Array.length p.names - 1)
        | _ -> None
      in
      (match va, (if !i + 1 < n then param_index body.(!i + 1) else None), !acc with
       | Some v, Some p, l :: rest when p = v && is_punct_tok l "," ->
         if args.(v) = [] then acc := rest
         else begin
           (* no pasting, the comma is kept *)
           push (arg_toks v args.(v) (body.(!i + 1).pre <> ""));
           i := !i + 1
         end
       | _ -> paste_pending := true);
      i := !i + 1
    end else begin
      match param_index t with
      | Some p ->
        let toks =
          if is_paste (!i - 1) || is_paste (!i + 1) then args.(p)
          else expand_arg st s exp p args.(p)
        in
        push (arg_toks p toks space);
        i := !i + 1
      | None ->
        push [body_tok !i space];
        i := !i + 1
    end
  done;
  List.rev !acc

and paste st exp (l : otoken) (r : otoken) =
  let text = l.text ^ r.text in
  match Pplex.lex_single text with
  | Some tok ->
    [{ kind = tok.kind; text = Pplex.canonical tok.text; space = l.space; painted = false;
       origin = Pasted {exp; left = l; right = r} }]
  | None ->
    report st Err (site exp.name)
      "pasting \"%s\" and \"%s\" does not give a valid preprocessing token" l.text r.text;
    [l; r]

(* Conditional expressions (C11 6.10.1) *)

exception Bad_expr of string

type value = { v: int64; unsigned: bool }

let eval_condition st (toks : otoken list) =
  let parse_number text =
    let len = String.length text in
    let rec suffix i = if i > 0 && String.contains "uUlL" text.[i - 1] then suffix (i - 1) else i in
    let k = suffix len in
    let digits = String.sub text 0 k in
    let unsigned = String.contains (String.sub text k (len - k)) 'u'
                   || String.contains (String.sub text k (len - k)) 'U' in
    let repr =
      if String.length digits > 1 && digits.[0] = '0' && (digits.[1] = 'x' || digits.[1] = 'X')
      then digits
      else if String.length digits > 1 && digits.[0] = '0' && (digits.[1] = 'b' || digits.[1] = 'B')
      then digits
      else if String.length digits > 1 && digits.[0] = '0'
      then "0o" ^ String.sub digits 1 (String.length digits - 1)
      else "0u" ^ digits
    in
    match Int64.of_string repr with
    | v -> { v; unsigned = unsigned || v < 0L }
    | exception Failure _ -> raise (Bad_expr ("invalid integer constant " ^ text))
  in
  let char_value text =
    let start = String.index text '\'' + 1 in
    let body = String.sub text start (String.length text - start - 1) in
    let c =
      if String.length body = 0 then raise (Bad_expr "empty character constant")
      else if body.[0] <> '\\' then Char.code body.[0]
      else match body.[1] with
        | 'n' -> 10 | 't' -> 9 | 'r' -> 13 | '0'..'7' ->
          int_of_string ("0o" ^ String.sub body 1 (min 3 (String.length body - 1)))
        | 'x' -> int_of_string ("0" ^ String.sub body 1 (String.length body - 1))
        | 'a' -> 7 | 'b' -> 8 | 'f' -> 12 | 'v' -> 11 | c -> Char.code c
    in
    let c = if text.[0] = '\'' && c > 127 && not st.session.options.target.char_signed
      then c else if text.[0] = '\'' && c > 127 then c - 256 else c in
    { v = Int64.of_int c; unsigned = false }
  in
  let toks = ref toks in
  (* > 0 while parsing an operand that is not evaluated *)
  let unevaluated = ref 0 in
  let skipping f = incr unevaluated; let v = f () in decr unevaluated; v in
  let peek () = match !toks with t :: _ -> Some t | [] -> None in
  let advance () = match !toks with _ :: r -> toks := r | [] -> () in
  let expect p =
    match peek () with
    | Some t when is_punct_tok t p -> advance ()
    | _ -> raise (Bad_expr (Printf.sprintf "expected '%s'" p))
  in
  let arith a b f = { v = f a.v b.v; unsigned = a.unsigned || b.unsigned } in
  let cmp a b f =
    let c = if a.unsigned || b.unsigned then Int64.unsigned_compare a.v b.v
      else Int64.compare a.v b.v in
    { v = (if f c then 1L else 0L); unsigned = false }
  in
  let truth a = a.v <> 0L in
  let bool b = { v = (if b then 1L else 0L); unsigned = false } in
  let rec primary () =
    match peek () with
    | None -> raise (Bad_expr "missing expression")
    | Some t ->
      advance ();
      match t.kind with
      | Number -> parse_number t.text
      | Char_lit -> char_value t.text
      | Ident -> { v = (if t.text = "true" then 1L else 0L); unsigned = false }
      | Punct when t.text = "(" -> let v = conditional () in expect ")"; v
      | Punct when t.text = "-" -> let a = unary () in { a with v = Int64.neg a.v }
      | Punct when t.text = "+" -> unary ()
      | Punct when t.text = "~" -> let a = unary () in { a with v = Int64.lognot a.v }
      | Punct when t.text = "!" -> bool (not (truth (unary ())))
      | _ -> raise (Bad_expr (Printf.sprintf "token \"%s\" is not valid in preprocessor expressions" t.text))
  and unary () = primary ()
  and binary level =
    let ops = [|
      ["*"; "/"; "%"]; ["+"; "-"]; ["<<"; ">>"]; ["<"; ">"; "<="; ">="];
      ["=="; "!="]; ["&"]; ["^"]; ["|"]; ["&&"]; ["||"] |] in
    if level < 0 then unary ()
    else begin
      let lhs = ref (binary (level - 1)) in
      let rec loop () =
        match peek () with
        | Some t when t.kind = Punct && List.mem t.text ops.(level) ->
          advance ();
          if t.text = "&&" && not (truth !lhs) then
            (ignore (skipping (fun () -> binary (level - 1))); lhs := bool false)
          else if t.text = "||" && truth !lhs then
            (ignore (skipping (fun () -> binary (level - 1))); lhs := bool true)
          else begin
            let rhs = binary (level - 1) in
            let a = !lhs in
            lhs := (match t.text with
                | "*" -> arith a rhs Int64.mul
                | "/" | "%" ->
                  let u = a.unsigned || rhs.unsigned in
                  if rhs.v = 0L then
                    if !unevaluated > 0 then { v = 0L; unsigned = u }
                    else raise (Bad_expr "division by zero in #if")
                  else
                  arith a rhs (match t.text, u with
                      | "/", true -> Int64.unsigned_div | "/", false -> Int64.div
                      | _, true -> Int64.unsigned_rem | _, false -> Int64.rem)
                | "+" -> arith a rhs Int64.add
                | "-" -> arith a rhs Int64.sub
                | "<<" -> { a with v = Int64.shift_left a.v (Int64.to_int rhs.v) }
                | ">>" -> { a with v = (if a.unsigned then Int64.shift_right_logical
                                        else Int64.shift_right) a.v (Int64.to_int rhs.v) }
                | "<" -> cmp a rhs (fun c -> c < 0) | ">" -> cmp a rhs (fun c -> c > 0)
                | "<=" -> cmp a rhs (fun c -> c <= 0) | ">=" -> cmp a rhs (fun c -> c >= 0)
                | "==" -> bool (a.v = rhs.v) | "!=" -> bool (a.v <> rhs.v)
                | "&" -> arith a rhs Int64.logand
                | "^" -> arith a rhs Int64.logxor
                | "|" -> arith a rhs Int64.logor
                | "&&" -> bool (truth rhs)
                | "||" -> bool (truth rhs)
                | _ -> assert false)
          end;
          loop ()
        | _ -> ()
      in
      loop ();
      !lhs
    end
  and conditional () =
    let c = binary 9 in
    match peek () with
    | Some t when is_punct_tok t "?" ->
      advance ();
      let a = if truth c then comma () else skipping comma in
      expect ":";
      let b = if truth c then skipping conditional else conditional () in
      let r = if truth c then a else b in
      { r with unsigned = a.unsigned || b.unsigned }
    | _ -> c
  and comma () =
    let v = ref (conditional ()) in
    while (match peek () with Some t -> is_punct_tok t "," | None -> false) do
      advance (); v := conditional ()
    done;
    !v
  in
  let v = comma () in
  if peek () <> None then
    raise (Bad_expr (Printf.sprintf "missing binary operator before token \"%s\""
                       (Option.get (peek ())).text));
  truth v

(* Include resolution *)

let dirname path =
  match String.rindex_opt path '/' with
  | Some i -> String.sub path 0 i
  | None -> "."

let concat_path dir name =
  if name <> "" && name.[0] = '/' then name
  else if dir = "." then name
  else dir ^ "/" ^ name

let resolve_include st ~next header =
  let o = st.session.options in
  let name, dirs = match header with
    | `Quoted name ->
      let cur = dirname (current_file st) in
      name, (cur :: o.quote_dirs) @ o.include_dirs @ o.system_dirs
    | `Angled name -> name, o.include_dirs @ o.system_dirs
  in
  let dirs =
    if not next then dirs
    else match st.includes with
      | (_, found_in) :: _ ->
        (* continue after the directory where the current file was found *)
        let rec drop = function
          | [] -> o.include_dirs @ o.system_dirs
          | d :: rest -> if d = found_in then rest else drop rest
        in
        drop (o.include_dirs @ o.system_dirs)
      | [] -> dirs
  in
  if name <> "" && name.[0] = '/' then
    Option.map (fun f -> f, dirname name) (find_file st.session name)
  else
    List.find_map (fun dir ->
        let path = concat_path dir name in
        Option.map (fun f -> f, dir) (find_file st.session path))
      dirs

(* Source lines as a token stream *)

let source_token path (l : line) i =
  let t = l.tokens.(i) in
  { kind = t.kind; text = t.text; space = t.pre <> "" || i = 0; painted = false;
    origin = Source {file = path; line = l; index = i} }

let directive_operands path (pl : pline) start =
  let l = pl.line in
  List.init (max 0 (Array.length l.tokens - start)) (fun k -> source_token path l (start + k))

(* Expand the tokens of a directive operand, handling "defined" *)
let expand_operand st (toks : otoken list) ~in_if =
  let rec handle_defined acc = function
    | [] -> List.rev acc
    | ({kind = Ident; text = "defined"; _} as d) :: rest when in_if ->
      let name, rest = match rest with
        | ({kind = Punct; text = "("; _}) :: ({kind = Ident; _} as n)
          :: ({kind = Punct; text = ")"; _}) :: rest -> n, rest
        | ({kind = Ident; _} as n) :: rest -> n, rest
        | _ -> raise (Bad_expr "operator \"defined\" requires an identifier")
      in
      let v = match lookup st name.text with Some _ -> "1" | None -> "0" in
      handle_defined ({ d with kind = Number; text = v } :: acc) rest
    | ({kind = Ident; text = ("__has_include" | "__has_include_next" as h); _} as d) :: rest
      when in_if ->
      let rec until_close acc = function
        | ({kind = Punct; text = ")"; _}) :: rest -> List.rev acc, rest
        | t :: rest -> until_close (t :: acc) rest
        | [] -> raise (Bad_expr "missing ')' after __has_include")
      in
      let inner, rest = match rest with
        | ({kind = Punct; text = "("; _}) :: rest -> until_close [] rest
        | _ -> raise (Bad_expr "missing '(' after __has_include")
      in
      let header = match inner with
        | [{kind = String_lit; text; _}] -> `Quoted (String.sub text 1 (String.length text - 2))
        | {kind = Punct; text = "<"; _} :: rest ->
          `Angled (String.concat "" (List.filter_map (fun t ->
              if is_punct_tok t ">" then None else Some t.text) rest))
        | _ -> raise (Bad_expr "invalid __has_include operand")
      in
      let found = resolve_include st ~next:(h = "__has_include_next") header in
      Option.iter (fun ((f : Ppast.file), _) -> read_file_dep st f.path f.version) found;
      handle_defined ({ d with kind = Number; text = if found <> None then "1" else "0" } :: acc) rest
    | ({kind = Ident; text = ("__has_attribute" | "__has_builtin" | "__has_feature"
                             | "__has_extension" | "__has_c_attribute" | "__building_module"); _} as d)
      :: ({kind = Punct; text = "("; _}) :: _ :: ({kind = Punct; text = ")"; _}) :: rest
      when in_if ->
      handle_defined ({ d with kind = Number; text = "0" } :: acc) rest
    | t :: rest -> handle_defined (t :: acc) rest
  in
  let toks = handle_defined [] toks in
  let rest = ref toks in
  let base () = match !rest with [] -> None | t :: r -> rest := r; Some t in
  let s = make_stream Directive base in
  let out = ref [] in
  expand_stream st s (fun t -> out := t :: !out);
  List.rev !out

(* Directives and items *)

let max_include_depth = 200

let macro_of_definition st path (pl : pline) (d : definition) =
  match Hashtbl.find_opt st.session.macros_of_lines pl.line.lid with
  | Some m -> m
  | None ->
    let m = { m_name = d.name.text; m_params = d.params; m_body = d.body;
              m_file = path; m_line = Some pl.line; m_builtin = None } in
    Hashtbl.replace st.session.macros_of_lines pl.line.lid m;
    m

let same_definition m1 m2 =
  let spelling (b : token array) =
    Array.to_list (Array.mapi (fun i (t : token) -> (i > 0 && t.pre <> ""), t.text) b) in
  m1.m_params = m2.m_params && spelling m1.m_body = spelling m2.m_body

let rec run_items st path (file : Ppast.file) items =
  List.iter (function
      | Text lines -> run_text st path lines
      | Directive pl -> run_directive st path pl
      | Conditional c -> run_conditional st path file c)
    items

and run_conditional st path file c =
  let site (pl : pline) = Some (path, pl.line, 0) in
  let rec branches = function
    | [] -> ()
    | b :: rest ->
      let taken =
        match b.opening.directive with
        | Some (Ifdef name) -> lookup st name.text <> None
        | Some (Ifndef name) -> lookup st name.text = None
        | Some (If _ | Elif _) ->
          let toks = directive_operands path b.opening 2 in
          begin match eval_condition st (expand_operand st toks ~in_if:true) with
            | v -> v
            | exception Bad_expr msg -> report st Err (site b.opening) "%s" msg; false
          end
        | Some Else -> true
        | Some (Invalid msg) -> report st Err (site b.opening) "%s" msg; false
        | _ -> false
      in
      if taken then run_items st path file b.body else branches rest
  in
  branches c.branches;
  if c.endif = None then
    report st Err (site (List.hd c.branches).opening) "unterminated conditional directive"

and run_directive st path (pl : pline) =
  let site = Some (path, pl.line, 0) in
  match pl.directive with
  | None -> ()
  | Some d ->
    match d with
    | Define def ->
      let m = macro_of_definition st path pl def in
      begin match lookup st m.m_name with
        | Some old when old.m_builtin <> None ->
          report st Warn site "redefining builtin macro \"%s\"" m.m_name
        | Some old when old != m && not (same_definition old m) ->
          report st Warn site "\"%s\" redefined" m.m_name
        | _ -> ()
      end;
      set_macro st m.m_name (Some m)
    | Undef name -> ignore (lookup st name.text); set_macro st name.text None
    | Include {kind; header; operands = _} -> run_include st path pl kind header
    | Line toks -> run_line st path pl toks
    | Error _ -> report st Err site "#error%s" (directive_text pl)
    | Warning _ -> report st Warn site "#warning%s" (directive_text pl)
    | Pragma toks ->
      if Array.length toks > 0 && toks.(0).text = "once" then add_once st path
    | Ignored _ | Null -> ()
    | Invalid msg -> report st Err site "%s" msg
    | Elif _ | Else -> report st Err site "#%s without #if" pl.line.tokens.(1).text
    | Endif -> report st Err site "#endif without #if"
    | If _ | Ifdef _ | Ifndef _ -> assert false

and directive_text (pl : pline) =
  let toks = pl.line.tokens in
  if Array.length toks <= 2 then ""
  else
    " " ^ String.concat " " (Array.to_list (Array.map (fun (t : token) -> t.text)
                                              (Array.sub toks 2 (Array.length toks - 2))))

and run_line st path pl toks =
  let site = Some (path, pl.line, 0) in
  let operands = List.init (Array.length toks) (fun k ->
      source_token path pl.line (Array.length pl.line.tokens - Array.length toks + k)) in
  let operands = expand_operand st operands ~in_if:false in
  match operands with
  | {kind = Number; text; _} :: rest ->
    begin match int_of_string_opt text with
      | Some n ->
        (* the line following the directive gets number [n] *)
        let physical = match physical_line_number st path pl.line with
          | Some p -> p + newline_count pl.line | None -> n in
        let name = match rest with
          | {kind = String_lit; text; _} :: _ -> Scanf.unescaped (String.sub text 1 (String.length text - 2))
          | _ -> snd st.line_state
        in
        st.line_state <- (n - physical, name)
      | None -> report st Err site "\"%s\" after #line is not a positive integer" text
    end
  | _ -> report st Err site "#line directive requires a simple digit sequence"

and run_include st path pl kind header =
  let site = Some (path, pl.line, 0) in
  let header =
    match header with
    | Quoted name -> Some (`Quoted name)
    | Angled name -> Some (`Angled name)
    | Computed ->
      let toks = expand_operand st (directive_operands path pl 2) ~in_if:false in
      match toks with
      | [{kind = String_lit; text; _}] -> Some (`Quoted (String.sub text 1 (String.length text - 2)))
      | {kind = Punct; text = "<"; _} :: rest ->
        let rec name acc = function
          | [{kind = Punct; text = ">"; _}] -> Some (`Angled (String.concat "" (List.rev acc)))
          | t :: rest -> name ((if t.space && acc <> [] then " " ^ t.text else t.text) :: acc) rest
          | [] -> None
        in
        name [] rest
      | _ -> None
  in
  match header with
  | None -> report st Err site "#include expects \"FILENAME\" or <FILENAME>"
  | Some header ->
    if List.length st.includes >= max_include_depth then
      report st Err site "#include nested depth %d exceeds maximum" max_include_depth
    else
      match resolve_include st ~next:(kind = Include_next) header with
      | None ->
        let name = match header with `Quoted n | `Angled n -> n in
        report st Err site "%s: No such file or directory" name
      | Some (file, dir) ->
        read_file_dep st file.path file.version;
        if read_once st file.path then ()
        else if kind = Import && read_once st ("#import:" ^ file.path) then ()
        else begin
          if kind = Import then add_once st ("#import:" ^ file.path);
          include_file st file dir
        end

and include_file st (file : Ppast.file) dir =
  let session = st.session in
  let saved_line_state = st.line_state in
  let run () =
    st.includes <- (file.path, dir) :: st.includes;
    st.line_state <- (0, file.path);
    Fun.protect ~finally:(fun () ->
        st.includes <- List.tl st.includes;
        st.line_state <- saved_line_state)
      (fun () -> run_items st file.path file file.items)
  in
  match Hashtbl.find_opt session.include_cache file.path with
  | Some e when e.i_version = file.version && deps_valid st e.i_recorded.deps ->
    session.stats.include_hits <- session.stats.include_hits + 1;
    e.i_used <- session.generation;
    replay st e.i_recorded
  | _ ->
    session.stats.include_misses <- session.stats.include_misses + 1;
    (* events reach the enclosing recorders directly, no replay needed *)
    let r = recording st run in
    Hashtbl.replace session.include_cache file.path
      { i_version = file.version; i_recorded = r; i_used = session.generation }

(* Text lines are expanded in segments. A segment ends at a line boundary
   where no expansion is pending; its result is memoized by its first
   line. *)
and run_text st path (lines : pline list) =
  let session = st.session in
  let lines = Array.of_list lines in
  let n = Array.length lines in
  let rec segment i =
    if i < n then begin
      let first = lines.(i).line in
      if Array.length first.tokens = 0 then segment (i + 1)
      else
        let cached =
          match Hashtbl.find_opt session.text_cache first.lid with
          | Some e when e.t_line_state = st.line_state ->
            let k = List.length e.t_lines in
            let rec same j = function
              | [] -> true
              | l :: rest -> j < n && lines.(j).line == l && same (j + 1) rest
            in
            let next_ok = match e.t_next with
              | None -> true
              | Some None -> i + k = n
              | Some (Some l) -> i + k < n && lines.(i + k).line == l
            in
            if same i e.t_lines && next_ok && deps_valid st e.t_recorded.deps
            then Some (e, k) else None
          | _ -> None
        in
        match cached with
        | Some (e, k) ->
          session.stats.text_hits <- session.stats.text_hits + 1;
          e.t_used <- session.generation;
          replay st e.t_recorded;
          segment (i + k)
        | None ->
          session.stats.text_misses <- session.stats.text_misses + 1;
          let line_state = st.line_state in
          let stop = ref n and next_dep = ref None in
          let r = recording st (fun () ->
              let e, d = expand_segment st path lines i in
              stop := e; next_dep := d) in
          Hashtbl.replace session.text_cache first.lid
            { t_lines = List.init (!stop - i) (fun j -> lines.(i + j).line);
              t_next = !next_dep; t_line_state = line_state; t_recorded = r;
              t_used = session.generation };
          segment !stop
    end
  in
  segment 0

(* Expand the lines from [i] until a line boundary with nothing pending.
   Returns the index of the first line after the segment, and the line the
   segment looked at beyond its end, if any ([Some None] for the end of the
   text). *)
and expand_segment st path (lines : pline array) i =
  let n = Array.length lines in
  let cur_line = ref i and cur_tok = ref 0 in
  let hit_end = ref false in
  let base () =
    while !cur_line < n && !cur_tok >= Array.length lines.(!cur_line).line.tokens do
      incr cur_line; cur_tok := 0
    done;
    if !cur_line >= n then (hit_end := true; None)
    else begin
      let t = source_token path lines.(!cur_line).line !cur_tok in
      incr cur_tok;
      Some t
    end
  in
  let s = make_stream Top base in
  let out = emit st in
  let rec drain () =
    match s.ctxs with
    | [] -> ()
    | c :: rest when c.pos >= Array.length c.toks -> s.ctxs <- rest; drain ()
    | _ ->
      (match next s with Some (t, context) -> process st s out t context | None -> ());
      drain ()
  in
  let rec loop () =
    match next s with
    | None -> n, (if !hit_end then Some None else None)
    | Some (t, context) ->
      process st s out t context;
      drain ();
      match s.base_peeked with
      | None ->
        if !cur_line >= n then n, (if !hit_end then Some None else None)
        else if !cur_tok >= Array.length lines.(!cur_line).line.tokens then !cur_line + 1, None
        else loop ()
      | Some _ when !cur_tok = 1 ->
        (* the lookahead read the first token of a line: end before it *)
        !cur_line, Some (Some lines.(!cur_line).line)
      | Some _ -> loop ()
  in
  loop ()

(* Predefined macros *)

let type_name : Target.int_kind -> string = function
  | Char -> "char" | Schar -> "signed char" | Uchar -> "unsigned char"
  | Short -> "short" | Ushort -> "unsigned short"
  | Int -> "int" | Uint -> "unsigned int"
  | Long -> "long" | Ulong -> "unsigned long"
  | Llong -> "long long" | Ullong -> "unsigned long long"

(* The characteristics of the floating types, as GCC predefines them for
   <float.h>: the prefix, then the values of the format *)
let float_macros (t : Target.t) =
  let binary32 = [
    "MANT_DIG", "24"; "DIG", "6"; "MIN_EXP", "(-125)"; "MIN_10_EXP", "(-37)";
    "MAX_EXP", "128"; "MAX_10_EXP", "38"; "DECIMAL_DIG", "9";
    "MAX", "3.40282346638528859811704183484516925e+38"; "NORM_MAX", "3.40282346638528859811704183484516925e+38";
    "MIN", "1.17549435082228750796873653722224568e-38";
    "EPSILON", "1.19209289550781250000000000000000000e-7";
    "DENORM_MIN", "1.40129846432481707092372958328991613e-45" ]
  and binary64 = [
    "MANT_DIG", "53"; "DIG", "15"; "MIN_EXP", "(-1021)"; "MIN_10_EXP", "(-307)";
    "MAX_EXP", "1024"; "MAX_10_EXP", "308"; "DECIMAL_DIG", "17";
    "MAX", "1.79769313486231570814527423731704357e+308"; "NORM_MAX", "1.79769313486231570814527423731704357e+308";
    "MIN", "2.22507385850720138309023271733240406e-308";
    "EPSILON", "2.22044604925031308084726333618164062e-16";
    "DENORM_MIN", "4.94065645841246544176568792868221372e-324" ]
  and x87 = [
    "MANT_DIG", "64"; "DIG", "18"; "MIN_EXP", "(-16381)"; "MIN_10_EXP", "(-4931)";
    "MAX_EXP", "16384"; "MAX_10_EXP", "4932"; "DECIMAL_DIG", "21";
    "MAX", "1.18973149535723176502126385303097021e+4932"; "NORM_MAX", "1.18973149535723176502126385303097021e+4932";
    "MIN", "3.36210314311209350626267781732175260e-4932";
    "EPSILON", "1.08420217248550443400745280086994171e-19";
    "DENORM_MIN", "3.64519953188247460252840593361941982e-4951" ]
  and binary128 = [
    "MANT_DIG", "113"; "DIG", "33"; "MIN_EXP", "(-16381)"; "MIN_10_EXP", "(-4931)";
    "MAX_EXP", "16384"; "MAX_10_EXP", "4932"; "DECIMAL_DIG", "36";
    "MAX", "1.18973149535723176508575932662800702e+4932"; "NORM_MAX", "1.18973149535723176508575932662800702e+4932";
    "MIN", "3.36210314311209350626267781732175260e-4932";
    "EPSILON", "1.92592994438723585305597794258492732e-34";
    "DENORM_MIN", "6.47517511943802511092443895822764655e-4966" ] in
  let long_double = match t.long_double_format with
    | Ld_double -> binary64 | Ld_x87 -> x87 | Ld_binary128 -> binary128 in
  (* the limits are constants of their type *)
  let typed suffix l = List.map (fun (k, v) ->
      k, if String.contains v '.' then v ^ suffix else v) l in
  let common = [ "HAS_DENORM", "1"; "HAS_INFINITY", "1"; "HAS_QUIET_NAN", "1";
                 "IS_IEC_60559", "1" ] in
  let fmt prefix l = List.map (fun (k, v) -> Printf.sprintf "__%s_%s__" prefix k, v) (l @ common) in
  fmt "FLT" (typed "F" binary32) @ fmt "DBL" binary64 @ fmt "LDBL" (typed "L" long_double)
  @ [ "__FLT_RADIX__", "2";
      "__FLT_EVAL_METHOD__", string_of_int t.flt_eval_method;
      "__FLT_EVAL_METHOD_TS_18661_3__", string_of_int t.flt_eval_method;
      "__DECIMAL_DIG__", List.assoc "DECIMAL_DIG" long_double ]

let predefined (t : Target.t) =
  let size (k : Target.int_kind) = (Target.int_kind_scalar t k).size in
  let signed : Target.int_kind -> bool = function
    | Char -> t.char_signed
    | Schar | Short | Int | Long | Llong -> true
    | Uchar | Ushort | Uint | Ulong | Ullong -> false
  in
  let suffix : Target.int_kind -> string = function
    | Long -> "L" | Ulong -> "UL" | Llong -> "LL" | Ullong -> "ULL" | Uint -> "U" | _ -> ""
  in
  let max k =
    let bits = 8 * size k - (if signed k then 1 else 0) in
    let v = if bits >= 64 then "18446744073709551615"
      else Printf.sprintf "%Lu" (Int64.pred (Int64.shift_left 1L bits)) in
    let v = if bits = 63 then "9223372036854775807" else v in
    v ^ suffix k
  in
  let intmax : Target.int_kind = if size Long = 8 then Long else Llong in
  let uintmax : Target.int_kind = if size Long = 8 then Ulong else Ullong in
  (* the types of <stdint.h>, as clang defines them: the least and the
     fast types are the exact ones *)
  let exact_width =
    let kinds : (int * Target.int_kind * Target.int_kind) list =
      [ 8, Schar, Uchar; 16, Short, Ushort; 32, Int, Uint; 64, intmax, uintmax ] in
    List.concat_map (fun (n, sk, uk) ->
        List.concat_map (fun pre ->
            [ Printf.sprintf "__%sINT%s%d_TYPE__" "" pre n, type_name sk;
              Printf.sprintf "__%sINT%s%d_TYPE__" "U" pre n, type_name uk;
              Printf.sprintf "__%sINT%s%d_MAX__" "" pre n, max sk;
              Printf.sprintf "__%sINT%s%d_MAX__" "U" pre n, max uk ])
          [""; "_LEAST"; "_FAST"])
      kinds
    (* the constants: __INT64_C(c) is c ## L or c ## LL *)
    @ List.concat_map (fun (n, sk, uk) ->
        let c k = if suffix k = "" then "c" else "c ## " ^ suffix k in
        [ Printf.sprintf "__INT%d_C(c)" n, c sk; Printf.sprintf "__UINT%d_C(c)" n, c uk ])
      kinds
    @ [ "__INTMAX_C(c)", (if suffix intmax = "" then "c" else "c ## " ^ suffix intmax);
        "__UINTMAX_C(c)", "c ## " ^ suffix uintmax ]
  in
  [ "__STDC__", "1"; "__STDC_VERSION__", "201112L"; "__STDC_HOSTED__", "1";
    "__STDC_UTF_16__", "1"; "__STDC_UTF_32__", "1";
    "__CHAR_BIT__", "8";
    "__SIZEOF_SHORT__", string_of_int t.short.size;
    "__SIZEOF_INT__", string_of_int t.int.size;
    "__SIZEOF_LONG__", string_of_int t.long.size;
    "__SIZEOF_LONG_LONG__", string_of_int t.long_long.size;
    "__SIZEOF_POINTER__", string_of_int t.pointer.size;
    "__SIZEOF_FLOAT__", string_of_int t.float.size;
    "__SIZEOF_DOUBLE__", string_of_int t.double.size;
    "__SIZEOF_LONG_DOUBLE__", string_of_int t.long_double.size;
    "__SIZEOF_SIZE_T__", string_of_int (size t.size_t);
    "__SIZEOF_PTRDIFF_T__", string_of_int (size t.ptrdiff_t);
    "__SIZEOF_WCHAR_T__", string_of_int (size t.wchar_t);
    "__SIZEOF_WINT_T__", string_of_int (size t.wint_t);
    "__SIZE_TYPE__", type_name t.size_t;
    "__PTRDIFF_TYPE__", type_name t.ptrdiff_t;
    "__WCHAR_TYPE__", type_name t.wchar_t;
    "__WINT_TYPE__", type_name t.wint_t;
    "__CHAR16_TYPE__", type_name t.char16_t;
    "__CHAR32_TYPE__", type_name t.char32_t;
    "__INTMAX_TYPE__", type_name intmax;
    "__UINTMAX_TYPE__", type_name uintmax;
    "__INTPTR_TYPE__", type_name t.ptrdiff_t;
    "__UINTPTR_TYPE__", type_name t.size_t;
    "__SCHAR_MAX__", max Schar; "__SHRT_MAX__", max Short; "__INT_MAX__", max Int;
    "__LONG_MAX__", max Long; "__LONG_LONG_MAX__", max Llong;
    "__WCHAR_MAX__", max t.wchar_t; "__SIZE_MAX__", max t.size_t;
    "__PTRDIFF_MAX__", max t.ptrdiff_t;
    "__INTMAX_MAX__", max intmax; "__UINTMAX_MAX__", max uintmax;
    "__INTPTR_MAX__", max t.ptrdiff_t; "__UINTPTR_MAX__", max t.size_t;
    "__WINT_MAX__", max t.wint_t;
    "__ORDER_LITTLE_ENDIAN__", "1234"; "__ORDER_BIG_ENDIAN__", "4321";
    "__ORDER_PDP_ENDIAN__", "3412"; "__BYTE_ORDER__", "__ORDER_LITTLE_ENDIAN__";
  ]
  @ exact_width
  @ float_macros t
  @ (if t.char_signed then [] else ["__CHAR_UNSIGNED__", "1"])
  @ (if t.long.size = 8 && t.pointer.size = 8 then ["__LP64__", "1"; "_LP64", "1"] else [])
  @ (if t.long.size = 4 && t.pointer.size = 4 then ["__ILP32__", "1"; "_ILP32", "1"] else [])
  @ t.macros

let builtin_file = "<built-in>"
let command_line_file = "<command line>"

let builtin_macros = [
  "__FILE__", B_file; "__LINE__", B_line; "__COUNTER__", B_counter;
  "__INCLUDE_LEVEL__", B_include_level; "__BASE_FILE__", B_base_file;
  "__DATE__", B_date; "__TIME__", B_time;
]

(* Builtin macros are created once, they must stay physically equal for
   memoization *)
let builtin_table = lazy (List.map (fun (name, b) ->
    name, { m_name = name; m_params = None; m_body = [||]; m_file = builtin_file;
            m_line = None; m_builtin = Some b })
    builtin_macros)

let ensure_pseudo_files session =
  if not (Hashtbl.mem session.files builtin_file) then begin
    let defs = List.map (fun (n, v) -> Printf.sprintf "#define %s %s\n" n v)
        (predefined session.options.target) in
    set_file session builtin_file (String.concat "" defs);
    let cmd = List.map (function
        | n, Some v -> Printf.sprintf "#define %s %s\n" n v
        | n, None -> Printf.sprintf "#undef %s\n" n)
        session.options.defines in
    set_file session command_line_file (String.concat "" cmd)
  end

type result = {
  tokens: otoken array;
  expansions: expansion list;     (* all expansions, in order *)
  diagnostics: diagnostic list;
  final_macros: macro SMap.t;
}

let prune session =
  let g = session.generation in
  let dead = Hashtbl.fold (fun k e acc -> if e.t_used < g then k :: acc else acc)
      session.text_cache [] in
  List.iter (Hashtbl.remove session.text_cache) dead;
  let dead = Hashtbl.fold (fun k e acc -> if e.i_used < g then k :: acc else acc)
      session.include_cache [] in
  List.iter (Hashtbl.remove session.include_cache) dead;
  let live = Hashtbl.create 256 in
  Hashtbl.iter (fun _ (f : Ppast.file) ->
      Array.iter (fun (pl : pline) -> Hashtbl.replace live pl.line.lid ()) f.lines)
    session.files;
  let dead = Hashtbl.fold (fun k _ acc -> if Hashtbl.mem live k then acc else k :: acc)
      session.macros_of_lines [] in
  List.iter (Hashtbl.remove session.macros_of_lines) dead

let reset_stats session =
  let s = session.stats in
  s.text_hits <- 0; s.text_misses <- 0; s.include_hits <- 0; s.include_misses <- 0

let preprocess session path =
  ensure_pseudo_files session;
  session.generation <- session.generation + 1;
  reset_stats session;
  let st = {
    session; env = SMap.of_seq (List.to_seq (Lazy.force builtin_table));
    counter = 0; once = SSet.empty; recorders = [];
    includes = []; line_state = (0, path); base_file = path; expansion_counter = 0;
  } in
  let r = recording st (fun () ->
      List.iter (fun name ->
          let f = Option.get (find_file session name) in
          st.line_state <- (0, name);
          run_items st name f f.items)
        [builtin_file; command_line_file];
      match find_file session path with
      | None -> report st Err None "%s: No such file or directory" path
      | Some f ->
        st.includes <- [path, dirname path];
        st.line_state <- (0, path);
        run_items st path f f.items)
  in
  prune session;
  { tokens = Array.of_list r.output; expansions = r.expansions;
    diagnostics = r.diagnostics; final_macros = st.env }

(* Source position of an output token: where it was spelled when it comes
   from an argument, the invocation site otherwise *)
let token_position session t =
  match site t with
  | None -> None
  | Some (path, line, index) ->
    match Hashtbl.find_opt session.files path with
    | None -> None
    | Some f -> Ppast.position f line line.tokens.(index).pos

let diagnostic_position session d =
  match d.site with
  | None -> None
  | Some (path, line, index) ->
    match Hashtbl.find_opt session.files path with
    | None -> None
    | Some f ->
      let pos = if index < Array.length line.tokens then line.tokens.(index).pos else 0 in
      Ppast.position f line pos
