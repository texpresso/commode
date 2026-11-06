(*
Jacques-Henri Jourdan, Inria Paris
François Pottier, Inria Paris

Copyright (c) 2016-2017, Inria
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:
    * Redistributions of source code must retain the above copyright
      notice, this list of conditions and the following disclaimer.
    * Redistributions in binary form must reproduce the above copyright
      notice, this list of conditions and the following disclaimer in the
      documentation and/or other materials provided with the distribution.
    * Neither the name of Inria nor the
      names of its contributors may be used to endorse or promote products
      derived from this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL INRIA BE LIABLE FOR ANY
DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
(INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*)

{
open Parser
open Ast.Defs

let warning lexbuf fmt = Utils.warning (Utils.range_of_lexbuf lexbuf) fmt
let error lexbuf fmt = Utils.fatal_error (Utils.range_of_lexbuf lexbuf) fmt
}

(* Identifiers *)
let digit = ['0'-'9']
let hexadecimal_digit = ['0'-'9' 'A'-'F' 'a'-'f']
let nondigit = ['_' 'a'-'z' 'A'-'Z']

let hex_quad = hexadecimal_digit hexadecimal_digit
                 hexadecimal_digit hexadecimal_digit
let universal_character_name =
    "\\u" hex_quad
  | "\\U" hex_quad hex_quad

let identifier_nondigit =
    nondigit
  | universal_character_name

let identifier = identifier_nondigit (identifier_nondigit|digit)*

(* Whitespaces *)
let whitespace_char_no_newline = [' ' '\t' '\012' '\r']

(* Integer constants *)
let nonzero_digit = ['1'-'9']
let decimal_constant = nonzero_digit digit*

let octal_digit = ['0'-'7']
let octal_constant = '0' octal_digit*

let hexadecimal_prefix = "0x" | "0X"
let hexadecimal_constant =
  hexadecimal_prefix hexadecimal_digit+

let unsigned_suffix = ['u' 'U']
let long_suffix = ['l' 'L']
let long_long_suffix = "ll" | "LL"
let integer_suffix =
    unsigned_suffix long_suffix?
  | unsigned_suffix long_long_suffix
  | long_suffix unsigned_suffix?
  | long_long_suffix unsigned_suffix?

let integer_constant =
    decimal_constant integer_suffix?
  | octal_constant integer_suffix?
  | hexadecimal_constant integer_suffix?

(* Floating constants *)
let sign = ['-' '+']
let digit_sequence = digit+
let floating_suffix = ['f' 'l' 'F' 'L']

let fractional_constant =
    digit_sequence? '.' digit_sequence
  | digit_sequence '.'
let exponent_part =
    ['e' 'E'] sign? digit_sequence
let decimal_floating_constant =
    fractional_constant exponent_part? floating_suffix?
  | digit_sequence exponent_part floating_suffix?

let hexadecimal_digit_sequence = hexadecimal_digit+
let hexadecimal_fractional_constant =
    hexadecimal_digit_sequence? '.' hexadecimal_digit_sequence
  | hexadecimal_digit_sequence '.'
let binary_exponent_part =
    ['p' 'P'] sign? digit_sequence
let hexadecimal_floating_constant =
    hexadecimal_prefix hexadecimal_fractional_constant
        binary_exponent_part floating_suffix?
  | hexadecimal_prefix hexadecimal_digit_sequence
        binary_exponent_part floating_suffix?

(* Preprocessing numbers *)
let preprocessing_number =
  '.'? ['0'-'9']
  (['0'-'9' 'A'-'Z' 'a'-'z' '_' '.'] | ['e' 'E' 'p' 'P']['+' '-'])*

(* Character and string constants *)
let simple_escape_sequence =
  '\\' ['\''  '\"'  '?'  '\\'  'a'  'b'  'f'  'n'  'r'  't'  'v']
let octal_escape_sequence =
  '\\' (octal_digit
         | octal_digit octal_digit
         | octal_digit octal_digit octal_digit)
let hexadecimal_escape_sequence = "\\x" hexadecimal_digit+
let escape_sequence =
    simple_escape_sequence
  | octal_escape_sequence
  | hexadecimal_escape_sequence
  | universal_character_name

rule initial = parse
  | whitespace_char_no_newline+   { initial lexbuf }
  | '\n'                          { Lexing.new_line lexbuf; initial_linebegin lexbuf }
  | "/*"                          { let b = Buffer.create 7 in multiline_comment b lexbuf; COMMENT_MULTI (Buffer.contents b) }
  | "//"                          { let b = Buffer.create 7 in singleline_comment b lexbuf; COMMENT_SINGLE (Buffer.contents b) }
  | integer_constant              { CONSTANT (Cst_integer (Lexing.lexeme lexbuf)) }
  | decimal_floating_constant     { CONSTANT (Cst_decimal_float (Lexing.lexeme lexbuf)) }
  | hexadecimal_floating_constant { CONSTANT (Cst_hexadecimal_float (Lexing.lexeme lexbuf)) }
  | preprocessing_number          { error lexbuf "these characters form a preprocessor number, but not a constant" }
  | (['L' 'u' 'U']|"") "'"        { let b = Buffer.create 7 in Buffer.add_string b (Lexing.lexeme lexbuf); char_literal b lexbuf; CONSTANT (Cst_char (Buffer.contents b)) }
  | (['L' 'u' 'U']|""|"u8") "\""  { let b = Buffer.create 7 in Buffer.add_string b (Lexing.lexeme lexbuf); string_literal b lexbuf; STRING_LITERAL (Str_literal (Buffer.contents b)) }
  | "..."                         { ELLIPSIS }
  | "+="                          { ADD_ASSIGN }
  | "-="                          { SUB_ASSIGN }
  | "*="                          { MUL_ASSIGN }
  | "/="                          { DIV_ASSIGN }
  | "%="                          { MOD_ASSIGN }
  | "|="                          { OR_ASSIGN }
  | "&="                          { AND_ASSIGN }
  | "^="                          { XOR_ASSIGN }
  | "<<="                         { LEFT_ASSIGN }
  | ">>="                         { RIGHT_ASSIGN }
  | "<<"                          { LEFT }
  | ">>"                          { RIGHT }
  | "=="                          { EQEQ }
  | "!="                          { NEQ }
  | "<="                          { LEQ }
  | ">="                          { GEQ }
  | "="                           { EQ }
  | "<"                           { LT }
  | ">"                           { GT }
  | "++"                          { INC }
  | "--"                          { DEC }
  | "->"                          { PTR }
  | "+"                           { PLUS }
  | "-"                           { MINUS }
  | "*"                           { STAR }
  | "/"                           { SLASH }
  | "%"                           { PERCENT }
  | "!"                           { BANG }
  | "&&"                          { ANDAND }
  | "||"                          { BARBAR }
  | "&"                           { AND }
  | "|"                           { BAR }
  | "^"                           { HAT }
  | "?"                           { QUESTION }
  | ":"                           { COLON }
  | "~"                           { TILDE }
  | "{"|"<%"                      { LBRACE }
  | "}"|"%>"                      { RBRACE }
  | "["|"<:"                      { LBRACK }
  | "]"|":>"                      { RBRACK }
  | "("                           { LPAREN }
  | ")"                           { RPAREN }
  | ";"                           { SEMICOLON }
  | ","                           { COMMA }
  | "."                           { DOT }
  | "__asm__"                     { GNU_ASM }
  | "__asm"                       { GNU_ASM }
  | "asm"                         { GNU_ASM }
  | "__typeof__"                  { TYPEOF }
  | "__typeof"                    { TYPEOF }
  | "typeof"                      { TYPEOF }
  | "__int128"                    { INT128 }
  | "__builtin_va_arg"            { BUILTIN_VA_ARG }
  | "__builtin_offsetof"          { BUILTIN_OFFSETOF }
  | "__attribute__"               { GNU_ATTRIBUTE }
  | "__extension__"               { GNU_EXTENSION }
  | "_Alignas"                    { ALIGNAS }
  | "_Alignof"                    { ALIGNOF }
  | "__alignof__"                 { ALIGNOF }
  | "__alignof"                   { ALIGNOF }
  | "_Atomic"                     { ATOMIC }
  | "_Bool"                       { BOOL }
  | "_Complex"                    { COMPLEX }
  | "_Generic"                    { GENERIC }
  | "_Imaginary"                  { IMAGINARY }
  | "_Noreturn"                   { NORETURN }
  | "_Static_assert"              { STATIC_ASSERT }
  | "_Thread_local"               { THREAD_LOCAL }
  | "auto"                        { AUTO }
  | "break"                       { BREAK }
  | "case"                        { CASE }
  | "char"                        { CHAR }
  | "const"                       { CONST }
  | "__const"                     { CONST }
  | "__const__"                   { CONST }
  | "continue"                    { CONTINUE }
  | "default"                     { DEFAULT }
  | "do"                          { DO }
  | "double"                      { DOUBLE }
  | "else"                        { ELSE }
  | "enum"                        { ENUM }
  | "extern"                      { EXTERN }
  | "float"                       { FLOAT }
  | "for"                         { FOR }
  | "goto"                        { GOTO }
  | "if"                          { IF }
  | "inline"                      { INLINE }
  | "__inline"                    { INLINE }
  | "__inline__"                  { INLINE }
  | "int"                         { INT }
  | "long"                        { LONG }
  | "register"                    { REGISTER }
  | "restrict"                    { RESTRICT }
  | "__restrict"                  { RESTRICT }
  | "__restrict__"                { RESTRICT }
  | "return"                      { RETURN }
  | "short"                       { SHORT }
  | "signed"                      { SIGNED }
  | "__signed"                    { SIGNED }
  | "__signed__"                  { SIGNED }
  | "sizeof"                      { SIZEOF }
  | "static"                      { STATIC }
  | "struct"                      { STRUCT }
  | "switch"                      { SWITCH }
  | "typedef"                     { TYPEDEF }
  | "union"                       { UNION }
  | "unsigned"                    { UNSIGNED }
  | "void"                        { VOID }
  | "volatile"                    { VOLATILE }
  | "__volatile"                  { VOLATILE }
  | "__volatile__"                { VOLATILE }
  | "while"                       { WHILE }
  (* (keywords looked up here: as patterns, the automaton would be too big
     for ocamllex) *)
  | identifier as id              { match id with
                                    | "__builtin_types_compatible_p" -> BUILTIN_TYPES_COMPATIBLE_P
                                    | "__builtin_choose_expr" -> BUILTIN_CHOOSE_EXPR
                                    | _ -> NAME id }
  | eof                           { EOF }
  | _                             { error lexbuf "lexer error" }

and initial_linebegin = parse
  | '\n'                          { Lexing.new_line lexbuf; initial_linebegin lexbuf }
  | whitespace_char_no_newline    { initial_linebegin lexbuf }
  | '#' | "%:"                    { hash lexbuf }
  | ""                            { initial lexbuf }

and char b = parse
  | simple_escape_sequence        { Buffer.add_string b (Lexing.lexeme lexbuf) }
  | octal_escape_sequence         { Buffer.add_string b (Lexing.lexeme lexbuf) }
  | hexadecimal_escape_sequence   { Buffer.add_string b (Lexing.lexeme lexbuf) }
  | universal_character_name      { Buffer.add_string b (Lexing.lexeme lexbuf) }
  | '\\' _                        { error lexbuf "incorrect escape sequence" }
  | _ as c                        { Buffer.add_char b c }

and char_literal b = parse
  | '\''       { Buffer.add_char b '\'' }
  | '\n' | eof { error lexbuf "missing terminating \"'\" character" }
  | ""         { char b lexbuf; char_literal b lexbuf }

and string_literal b = parse
  | '\"'       { Buffer.add_char b '"' }
  | '\n' | eof { error lexbuf "missing terminating '\"' character" }
  | ""         { char b lexbuf; string_literal b lexbuf }

(* We assume gcc -E syntax but try to tolerate variations. *)
and hash = parse
  | whitespace_char_no_newline+
    (digit+ as ld_linenum) whitespace_char_no_newline*
    "\"" (("\\\"" | [^ '\n' '\"'])* as ld_filename) "\""
    ([^ '\n']* as rest) '\n'
    {
      Lexing.new_line lexbuf;
      LINE_DIRECTIVE {
        ld_linenum = int_of_string ld_linenum;
        ld_filename = Utils.unescape_string ld_filename;
        ld_flags = String.split_on_char ' ' (String.trim rest);
      }
    }
  | whitespace_char_no_newline* "pragma"
    whitespace_char_no_newline+ [^ '\n']* '\n'
      { warning lexbuf "#pragma ignored";
        Lexing.new_line lexbuf; initial_linebegin lexbuf }
  | [^ '\n']* eof
      { error lexbuf "unexpected end of file" }
  | _
      { error lexbuf "lexer error after '#'" }

(* Multi-line comment terminated by "*/" *)
and multiline_comment b = parse
  | "*/"   { () }
  | eof    { error lexbuf "unterminated comment" }
  | '\n'   { Buffer.add_char b '\n'; Lexing.new_line lexbuf; multiline_comment b lexbuf }
  | _ as c { Buffer.add_char b c; multiline_comment b lexbuf }

(* Single-line comment terminated by a newline *)
and singleline_comment b = parse
  | '\n'   { Lexing.new_line lexbuf }
  | eof    { () }
  | _ as c { Buffer.add_char b c; singleline_comment b lexbuf }

{
  (* This lexer chooses between [inital] or [initial_linebegin],
     depending on whether we are at the beginning of the line or
     not. *)

  let lexer : Lexing.lexbuf -> token =
    fun lexbuf ->
      if lexbuf.lex_curr_p.pos_cnum = lexbuf.lex_curr_p.pos_bol then
        initial_linebegin lexbuf
      else
        initial lexbuf

}
