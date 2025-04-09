(* In the following, we define a new lexer, which wraps [lexer], and applies
   the following two transformations to the token stream:

   - A [NAME] token is replaced with a sequence of either [NAME VARIABLE] or
     [NAME TYPE]. The decision is made via a call to [Context.is_typedefname].
     The call takes place only when the second element of the sequence is
     demanded.

   - When [Options.atomic_strict_syntax] is [true] and an opening parenthesis
     [LPAREN] follows an [ATOMIC] keyword, the parenthesis is replaced by a
     special token, [ATOMIC_LPAREN], so as to allow the parser to treat it
     specially. *)

(* This second lexer is implemented using a 3-state state machine, whose
   states are as follows. *)

open Tokens
open Options

type state =
  | SRegular          (* Nothing to recall from the previous tokens. *)
  | SAtomic           (* The previous token was [ATOMIC]. If an opening
                         parenthesis follows, then it needs special care. *)
  | SIdent of string  (* We have seen an identifier: we have just
                         emitted a [NAME] token. The next token will be
                         either [VARIABLE] or [TYPE], depending on
                         what kind of identifier this is. *)
type t = {
  lexer: Lexing.lexbuf -> token;
  mutable state: state;
  mutable last_id: string;
  mutable comments : token list;
}

let make lexer = { lexer; state = SRegular; last_id = ""; comments = [] }

let rec get t lexbuf =
  let token = t.lexer lexbuf in
  match t.state, token with
  | _, (COMMENT_MULTI _ | COMMENT_SINGLE _) ->
    t.state <- SRegular;
    t.comments <- token :: t.comments;
    get t lexbuf

  | _, LINE_DIRECTIVE ld ->
    t.state <- SRegular;
    lexbuf.Lexing.lex_curr_p <- {
      lexbuf.Lexing.lex_curr_p with
      pos_fname = ld.ld_filename;
      pos_lnum = ld.ld_linenum;
    };
    get t lexbuf

  | _, NAME id ->
    t.state <- SIdent id;
    token

  | SAtomic, LPAREN ->
    t.state <- SRegular;
    ATOMIC_LPAREN

  | _, ATOMIC ->
    t.state <- (if !atomic_strict_syntax then SAtomic else SRegular);
    token

  | _, _ ->
    t.state <- SRegular;
    token

let lexer t (lexbuf : Lexing.lexbuf) =
  match t.state with
  | SIdent id ->
    t.state <- SRegular;
    t.last_id <- id;
    if Context.is_typedefname id
    then TYPE
    else VARIABLE
  | SAtomic | SRegular ->
    get t lexbuf
