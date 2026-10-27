(* Lossless lexer for preprocessing tokens (C11 6.4).

   The source is split into logical lines: a logical line ends at a newline
   that is neither escaped by a backslash (a line splice) nor inside a
   comment. Each token keeps its exact source text and the trivia
   (whitespace, comments, splices) preceding it, so that concatenating the
   lines gives back the source byte for byte.

   A logical line always starts in the initial lexer state, which is what
   makes incremental relexing possible: after an edit, relexing can stop as
   soon as a new line ends where an old line ended. *)

type kind =
  | Ident
  | Number
  | Char_lit
  | String_lit
  | Punct
  | Other           (* stray character, or unterminated literal *)

type token = {
  kind: kind;
  text: string;     (* spelling, without line splices *)
  raw: string;      (* exact source text *)
  pre: string;      (* source text of the trivia before the token *)
  pos: int;         (* offset of [raw] in its line *)
}

type line = {
  lid: int;                 (* unique identifier of this line object *)
  raw: string;              (* full source text, including the newline *)
  tokens: token array;
  trailing: string;         (* trivia after the last token, newline included *)
  unterminated_comment: bool;
}

let line_counter = ref 0
let fresh_lid () = incr line_counter; !line_counter

let punctuators = [
  (* longest first *)
  "%:%:"; "..."; "<<="; ">>=";
  "->"; "++"; "--"; "<<"; ">>"; "<="; ">="; "=="; "!="; "&&"; "||";
  "*="; "/="; "%="; "+="; "-="; "&="; "^="; "|="; "##";
  "<:"; ":>"; "<%"; "%>"; "%:";
  "["; "]"; "("; ")"; "{"; "}"; "."; "&"; "*"; "+"; "-"; "~"; "!";
  "/"; "%"; "<"; ">"; "^"; "|"; "?"; ":"; ";"; "="; ","; "#";
]

(* Canonical spelling of digraphs *)
let canonical = function
  | "<:" -> "[" | ":>" -> "]" | "<%" -> "{" | "%>" -> "}"
  | "%:" -> "#" | "%:%:" -> "##"
  | s -> s

let is_ident_start c =
  match c with
  | 'a'..'z' | 'A'..'Z' | '_' | '$' -> true
  | c -> Char.code c >= 0x80
let is_ident_char c = is_ident_start c || (match c with '0'..'9' -> true | _ -> false)
let is_digit c = match c with '0'..'9' -> true | _ -> false
let is_space c = match c with ' ' | '\t' | '\012' | '\011' | '\r' -> true | _ -> false

(* A cursor over the source that transparently skips line splices *)
type cursor = {
  src: string;
  mutable i: int;
  stop: int;
}

let rec skip_splices c i =
  if i + 1 < c.stop && c.src.[i] = '\\' && c.src.[i + 1] = '\n' then skip_splices c (i + 2)
  else if i + 2 < c.stop && c.src.[i] = '\\' && c.src.[i + 1] = '\r' && c.src.[i + 2] = '\n'
  then skip_splices c (i + 3)
  else i

let peek_at c n =
  let rec go i n =
    let i = skip_splices c i in
    if i >= c.stop then None
    else if n = 0 then Some c.src.[i]
    else go (i + 1) (n - 1)
  in
  go c.i n

let peek c = peek_at c 0
let advance c = c.i <- skip_splices c c.i + 1

let remove_splices s =
  if not (String.contains s '\\') then s
  else begin
    let b = Buffer.create (String.length s) in
    let n = String.length s in
    let i = ref 0 in
    while !i < n do
      if !i + 1 < n && s.[!i] = '\\' && s.[!i + 1] = '\n' then i := !i + 2
      else if !i + 2 < n && s.[!i] = '\\' && s.[!i + 1] = '\r' && s.[!i + 2] = '\n'
      then i := !i + 3
      else (Buffer.add_char b s.[!i]; incr i)
    done;
    Buffer.contents b
  end

(* Skip trivia, stopping before a newline that ends the line. Returns
   [true] if an unterminated comment reached the end of input. *)
let skip_trivia c =
  let unterminated = ref false in
  let rec loop () =
    match peek c with
    | Some ch when is_space ch -> advance c; loop ()
    | Some '/' ->
      begin match peek_at c 1 with
        | Some '*' ->
          advance c; advance c;
          let rec comment () =
            match peek c with
            | None -> unterminated := true
            | Some '*' when peek_at c 1 = Some '/' -> advance c; advance c
            | Some _ -> advance c; comment ()
          in
          comment (); loop ()
        | Some '/' ->
          let rec comment () =
            match peek c with
            | None | Some '\n' -> ()
            | Some _ -> advance c; comment ()
          in
          comment (); loop ()
        | _ -> ()
      end
    | _ ->
      (* splices at the end of the trivia *)
      c.i <- skip_splices c c.i
  in
  loop ();
  !unterminated

let lex_literal c quote =
  (* the opening quote is consumed *)
  let rec loop () =
    match peek c with
    | None | Some '\n' -> false
    | Some ch when ch = quote -> advance c; true
    | Some '\\' -> advance c; (if peek c <> Some '\n' && peek c <> None then advance c); loop ()
    | Some _ -> advance c; loop ()
  in
  loop ()

(* Lex one token at the cursor, which is not at trivia nor newline *)
let lex_token c =
  let ch = Option.get (peek c) in
  let literal_prefix () =
    (* L u U u8 prefixes *)
    let check n = match peek_at c n with Some ('\'' | '"') -> Some n | _ -> None in
    match ch with
    | 'L' | 'U' -> check 1
    | 'u' -> (match check 1 with Some n -> Some n
                              | None -> if peek_at c 1 = Some '8' then check 2 else None)
    | _ -> None
  in
  match literal_prefix () with
  | Some n ->
    for _ = 1 to n do advance c done;
    let quote = Option.get (peek c) in
    advance c;
    if lex_literal c quote then (if quote = '"' then String_lit else Char_lit) else Other
  | None ->
    if ch = '\'' || ch = '"' then begin
      advance c;
      if lex_literal c ch then (if ch = '"' then String_lit else Char_lit) else Other
    end
    else if is_ident_start ch then begin
      while (match peek c with Some ch -> is_ident_char ch | None -> false) do advance c done;
      Ident
    end
    else if is_digit ch || (ch = '.' && (match peek_at c 1 with Some d -> is_digit d | None -> false))
    then begin
      advance c;
      let rec loop () =
        match peek c with
        | Some ('e' | 'E' | 'p' | 'P') ->
          advance c;
          (match peek c with Some ('+' | '-') -> advance c | _ -> ());
          loop ()
        | Some ch when is_ident_char ch || ch = '.' -> advance c; loop ()
        | _ -> ()
      in
      loop ();
      Number
    end
    else begin
      let matches p =
        let n = String.length p in
        let rec go k = k = n || (peek_at c k = Some p.[k] && go (k + 1)) in
        go 0
      in
      match List.find_opt matches punctuators with
      | Some p -> String.iter (fun _ -> advance c) p; Punct
      | None -> advance c; Other
    end

(* Lex the logical line starting at [start]; returns it and the offset of
   the next line. *)
let lex_line src start =
  let c = { src; i = start; stop = String.length src } in
  let tokens = ref [] in
  let unterminated = ref false in
  let rec loop () =
    let trivia_start = c.i in
    if skip_trivia c then unterminated := true;
    let pre = String.sub src trivia_start (c.i - trivia_start) in
    match peek c with
    | None -> pre
    | Some '\n' ->
      c.i <- skip_splices c c.i + 1;
      pre ^ "\n"
    | Some _ ->
      let tok_start = c.i in
      let kind = lex_token c in
      let raw = String.sub src tok_start (c.i - tok_start) in
      let text = remove_splices raw in
      let text = if kind = Punct then canonical text else text in
      tokens := { kind; text; raw; pre; pos = tok_start - start } :: !tokens;
      loop ()
  in
  let trailing = loop () in
  let line = {
    lid = fresh_lid ();
    raw = String.sub src start (c.i - start);
    tokens = Array.of_list (List.rev !tokens);
    trailing;
    unterminated_comment = !unterminated;
  } in
  line, c.i

let lex_lines ?(start=0) ?stop src =
  let stop = Option.value stop ~default:(String.length src) in
  let rec loop i acc =
    if i >= stop then List.rev acc
    else let line, next = lex_line src i in loop next (line :: acc)
  in
  loop start []

(* Lex a string that should form a single token, for ## *)
let lex_single text =
  match lex_lines text with
  | [{tokens = [|tok|]; trailing = ""; _}] when tok.pre = "" -> Some tok
  | _ -> None

let line_text (l : line) = l.raw

let is_directive (l : line) =
  Array.length l.tokens > 0 && l.tokens.(0).kind = Punct && l.tokens.(0).text = "#"

let newlines_before (l : line) pos =
  let n = ref 0 in
  for k = 0 to pos - 1 do if l.raw.[k] = '\n' then incr n done;
  !n

let newline_count (l : line) = newlines_before l (String.length l.raw)
