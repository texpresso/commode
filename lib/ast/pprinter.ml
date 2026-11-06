(* Printing of syntax trees as C source.

   The printer is faithful: parsing its output gives back the same tree, up
   to source positions (see [Preast.equal_translation_unit]). The few trees
   that have no textual representation are printed as the closest valid
   program:
   - a statement whose tail is an [if] without [else], used as the [then]
     branch of an [if] with an [else], is wrapped in braces;
   - a declaration in statement position is wrapped in braces.

   Parentheses are inserted according to the precedence of the context, so
   trees built by program transformations are printed correctly. *)

open Defs
open Preast
open PPrint

let node f e = f e.t

(* [a ^?^ b] separates [a] and [b] by a space, unless one of them is empty *)
let (^?^) lhs rhs =
  match is_empty lhs, is_empty rhs with
  | true, _ -> rhs
  | _, true -> lhs
  | false, false -> lhs ^^ space ^^ rhs

let words f xs = separate_map space f xs

let optional f = function
  | None -> empty
  | Some x -> f x

let comma_list f xs = separate_map (comma ^^ break 1) f xs

(* A delimited, comma-separated list. When it does not fit on a line, the
   elements are indented on their own lines. *)
let delimited_list l r f xs =
  group (l ^^ nest 2 (break 0 ^^ comma_list f xs) ^^ break 0 ^^ r)

let paren_list f xs = delimited_list lparen rparen f xs
let brace_list f xs = delimited_list lbrace rbrace f xs

let brace_block = function
  | [] -> lbrace ^^ hardline ^^ rbrace
  | docs -> lbrace ^^ nest 2 (hardline ^^ separate hardline docs) ^^ hardline ^^ rbrace

let identifier id = string id.t

let dummy_range =
  { Utils.startp = Lexing.dummy_pos; endp = Lexing.dummy_pos }

let constant ( Cst_char s | Cst_decimal_float s
             | Cst_hexadecimal_float s | Cst_integer s ) =
  string s

let struct_or_union = function
  | `Struct -> !^"struct"
  | `Union  -> !^"union"

let string_literal (Str_literal s) = string s

let string_literals ss = group (separate_map (break 1) (node string_literal) ss)

let type_qualifier = function
  | `const    -> !^"const"
  | `restrict -> !^"restrict"
  | `volatile -> !^"volatile"
  | `_Atomic  -> !^"_Atomic"

let type_qualifiers tqs = words (node type_qualifier) tqs

let function_specifier = function
  | `inline    -> !^"inline"
  | `_Noreturn -> !^"_Noreturn"

let storage_class_specifier = function
  | `extern        -> !^"extern"
  | `static        -> !^"static"
  | `_Thread_local -> !^"_Thread_local"
  | `auto          -> !^"auto"
  | `register      -> !^"register"

let type_specifier_nonunique = function
  | Tsnu_char     -> !^"char"
  | Tsnu_short    -> !^"short"
  | Tsnu_int      -> !^"int"
  | Tsnu_long     -> !^"long"
  | Tsnu_float    -> !^"float"
  | Tsnu_double   -> !^"double"
  | Tsnu_signed   -> !^"signed"
  | Tsnu_unsigned -> !^"unsigned"
  | Tsnu__Complex -> !^"_Complex"
  | Tsnu__int128  -> !^"__int128"

let other_unary_operator : other_unary_op -> string = function
  | `U_address_of       -> "&"
  | `U_dereference      -> "*"
  | `U_plus             -> "+"
  | `U_minus            -> "-"
  | `U_bitwise_negation -> "~"
  | `U_logical_negation -> "!"

let binary_operator : [binary_op | relation_op] -> string = function
  | `B_multiply         -> "*"
  | `B_divise           -> "/"
  | `B_modulus          -> "%"
  | `B_add              -> "+"
  | `B_subtract         -> "-"
  | `B_shift_left       -> "<<"
  | `B_shift_right      -> ">>"
  | `R_less             -> "<"
  | `R_greater          -> ">"
  | `R_less_or_equal    -> "<="
  | `R_greater_or_equal -> ">="
  | `R_equal            -> "=="
  | `R_not_equal        -> "!="
  | `B_bitwise_and      -> "&"
  | `B_bitwise_xor      -> "^"
  | `B_bitwise_or       -> "|"
  | `R_logical_and      -> "&&"
  | `R_logical_or       -> "||"

let assignment_operator = function
  | None    -> "="
  | Some op -> binary_operator (op :> [binary_op | relation_op]) ^ "="

(* Precedence levels of binary operators, and the level of their operands.
   All binary operators are left-associative. *)
type level =
  | Multiplicative | Additive | Shift | Relational | Equality
  | Bitwise_and | Bitwise_xor | Bitwise_or | Logical_and | Logical_or

let level_of : [binary_op | relation_op] -> level = function
  | #multiplicative_op -> Multiplicative
  | #additive_op -> Additive
  | #shift_op -> Shift
  | #order_op -> Relational
  | #equality_op -> Equality
  | `B_bitwise_and -> Bitwise_and
  | `B_bitwise_xor -> Bitwise_xor
  | `B_bitwise_or -> Bitwise_or
  | `R_logical_and -> Logical_and
  | `R_logical_or -> Logical_or

(* The operator that starts the printed form of a unary expression, used to
   avoid gluing operators into a different token: [- -x], [+ ++x], [& &x] *)
let leading_operator = function
  | Expression_unary_op ({t = `U_pre_inc; _}, _) -> "++"
  | Expression_unary_op ({t = `U_pre_dec; _}, _) -> "--"
  | Expression_unary_op ({t = #other_unary_op as op; _}, _) -> other_unary_operator op
  | Expression_label_address _ -> "&&"
  | _ -> ""

let prefix_operator op e =
  let next = leading_operator e in
  let last = op.[String.length op - 1] in
  if next <> "" && next.[0] = last && String.contains "+-&" last
  then !^op ^^ space
  else !^op

(* Expressions whose printed form contains a block (a statement expression
   or a struct definition), which forces enclosing groups to break. A break
   before such an expression looks odd. *)
let rec has_block = function
  | Expression_statement_extension _ -> true
  | Expression_var _ | Expression_constant _ | Expression_string _
  | Expression_label_address _ -> false
  | Expression_generic_selection (e, assocs) ->
    has_block e.t
    || List.exists (fun a -> match a.t with
        | Generic_association_type (t, e) -> type_has_block t.t || has_block e.t
        | Generic_association_default (_, e) -> has_block e.t) assocs
  | Expression_index (a, b) | Expression_binary_op (_, a, b)
  | Expression_comma (a, b) | Expression_assignment (a, _, b) ->
    has_block a.t || has_block b.t
  | Expression_call (f, args) ->
    has_block f.t || List.exists (fun e -> has_block e.t) args
  | Expression_dot (e, _) | Expression_arrow (e, _)
  | Expression_unary_op (_, e) | Expression_sizeof_expr e -> has_block e.t
  | Expression_conditional {cond; then_; else_} ->
    has_block cond.t || has_block then_.t || has_block else_.t
  | Expression_cast (t, e) | Expression_va_arg (e, t) ->
    type_has_block t.t || has_block e.t
  | Expression_types_compatible (t1, t2) -> type_has_block t1.t || type_has_block t2.t
  | Expression_choose_expr (c, e1, e2) -> has_block c.t || has_block e1.t || has_block e2.t
  | Expression_initializer (t, inits) ->
    type_has_block t.t || List.exists initializer_has_block inits
  | Expression_sizeof_type t | Expression_alignof_type t
  | Expression_offsetof (t, _, _) -> type_has_block t.t

and type_has_block (Type_name (specs, _)) =
  match specs.sp_type with
  | Ts_unique {t = Tsu_struct {t = Struct_def _; _}; _} -> true
  | Ts_unique {t = Tsu_typeof_expr e; _} -> has_block e.t
  | Ts_unique {t = Tsu_typeof_type t; _} -> type_has_block t.t
  | _ -> false

and initializer_has_block i =
  match i.t.init_expr.t with
  | Init_expr e -> has_block e.t
  | Init_list l -> List.exists initializer_has_block l

(* [lhs op rhs], breaking before [rhs] when it does not fit *)
let break_before rhs_has_block lhs rhs =
  group (lhs ^^ (if rhs_has_block then space ^^ rhs else nest 2 (break 1 ^^ rhs)))

(* Does the printed form of a declarator start with a parenthesis? *)
let rec declarator_starts_with_paren = function
  | Declarator_identifier _ -> false
  | Declarator_pointer _ -> false
  | Declarator_attributes (d, _) -> declarator_starts_with_paren d
  | Declarator_array (d, _) | Declarator_function (d, _) | Declarator_other (d, _) ->
    direct_declarator_starts_with_paren d

and direct_declarator_starts_with_paren = function
  | Declarator_pointer _ | Declarator_attributes _ -> true
  | d -> declarator_starts_with_paren d

let rec abstract_declarator_starts_with_paren = function
  | Abstract_declarator_pointer _ -> false
  | Abstract_declarator_array (None, _) -> false
  | Abstract_declarator_function (None, _) -> true
  | Abstract_declarator_array (Some d, _) | Abstract_declarator_function (Some d, _) ->
    match d.t with
    | Abstract_declarator_pointer _ -> true
    | d -> abstract_declarator_starts_with_paren d

(* [_Atomic (] always starts an atomic type specifier: a trailing [_Atomic]
   qualifier must not be followed by a parenthesis. Qualifiers commute, so it
   is moved before the type. *)
let protect_atomic ~before_paren (specs : _ specifiers) =
  let is_atomic s = match s.t with `_Atomic -> true | _ -> false in
  match List.rev specs.sp_after with
  | last :: _ when before_paren && is_atomic last ->
    let atomics, others = List.partition is_atomic specs.sp_after in
    { specs with sp_before = specs.sp_before @ atomics; sp_after = others }
  | _ -> specs

(* Types *)

let rec atomic_type_specifier t =
  !^"_Atomic" ^^ parens (type_name t)

and static_assert_declaration (Static_assert (e, ss)) =
  !^"_Static_assert"
  ^^ group (parens (nest 2 (constant_expression e.t ^^ comma ^^ break 1
                            ^^ string_literals ss)))
  ^^ semi

and alignment_specifier = function
  | `Align_as_type t -> !^"_Alignas" ^^ parens (type_name t.t)
  | `Align_as_expr e -> !^"_Alignas" ^^ parens (constant_expression e.t)

and attribute_specifier : _ attribute_specifier -> _ = function
  | `Gnu_Attribute ls ->
    !^"__attribute__" ^^ parens (paren_list attribute ls)
  | `Gnu_Extension -> !^"__extension__"
  | `Gnu_Asm es ->
    !^"__asm__" ^^ paren_list (node assignment_expression) es

and attribute_specifiers attrs = words (node attribute_specifier) attrs

and attribute = function
  | (id, None) -> identifier id
  | (id, Some es) ->
    identifier id ^^ paren_list (node assignment_expression) es

and specifier_qualifier = function
  | #type_qualifier as tq -> type_qualifier tq
  | #alignment_specifier as as_ -> alignment_specifier as_
  | #attribute_specifier as as_ -> attribute_specifier as_

and type_specifier_unique = function
  | Tsu_void    -> !^"void"
  | Tsu__Bool   -> !^"_Bool"
  | Tsu__Atomic t -> atomic_type_specifier     t.t
  | Tsu_struct  t -> struct_or_union_specifier t.t
  | Tsu_enum    t -> enum_specifier            t.t
  | Tsu_typedef t -> identifier t
  | Tsu_typeof_expr e -> !^"__typeof__" ^^ parens (expression e.t)
  | Tsu_typeof_type t -> !^"__typeof__" ^^ parens (type_name t.t)

and type_specifier = function
  | Ts_unique tsu -> type_specifier_unique tsu.t
  | Ts_nonunique tsnu -> words (node type_specifier_nonunique) tsnu

and declaration_specifier = function
  | #storage_class_specifier as scs -> storage_class_specifier scs
  | #type_qualifier as tq -> type_qualifier tq
  | #function_specifier as fs -> function_specifier fs
  | #alignment_specifier as as_ -> alignment_specifier as_
  | #attribute_specifier as as_ -> attribute_specifier as_

and specifiers : 'a. ('a -> document) -> 'a node specifiers -> document =
  fun f s ->
  words (node f) s.sp_before
  ^?^ type_specifier s.sp_type
  ^?^ words (node f) s.sp_after

and declaration_specifiers ?(before_paren=false) specs =
  specifiers declaration_specifier (protect_atomic ~before_paren specs)

and specifier_qualifier_list ?(before_paren=false) specs =
  specifiers specifier_qualifier (protect_atomic ~before_paren specs)

(* [next] is what follows the pointer: the rest of the declarator *)
and pointer ?(next=empty) (Pointer (_, quals, ptr')) =
  let next = match ptr' with
    | None -> next
    | Some ptr' -> pointer ~next ptr'
  in
  !^"*" ^^ (type_qualifiers quals ^?^ next)

and declarator = function
  | Declarator_pointer (ptr, d) ->
    pointer ~next:(direct_declarator d) ptr
  | Declarator_attributes (Declarator_attributes _ as d, attrs) ->
    (* the attributes would be merged *)
    direct_declarator d ^^ space ^^ attribute_specifiers attrs
  | Declarator_attributes (d, attrs) ->
    declarator d ^^ space ^^ attribute_specifiers attrs
  | d -> direct_declarator d

and direct_declarator = function
  | Declarator_identifier id -> identifier id
  | Declarator_array (d, ad) ->
    direct_declarator d ^^ brackets (array_declarator ad)
  | Declarator_function (d, params) ->
    direct_declarator d ^^ parameter_type_list params
  | Declarator_other (d, names) ->
    direct_declarator d ^^ paren_list identifier names
  | (Declarator_pointer _ | Declarator_attributes _) as d ->
    parens (declarator d)

and array_declarator = function
  | Array_simple tqs ->
    type_qualifiers tqs
  | Array_expr (tqs, e) ->
    type_qualifiers tqs ^?^ assignment_expression e.t
  | Array_static_expr (_, tqs, e) ->
    !^"static" ^?^ type_qualifiers tqs ^?^ assignment_expression e.t
  | Array_star (tqs, _) ->
    type_qualifiers tqs ^?^ !^"*"

and struct_declarator = function
  | Field_declarator d -> declarator d
  | Field_width (None, e) ->
    colon ^^ space ^^ constant_expression e.t
  | Field_width (Some d, e) ->
    declarator d ^^ space ^^ colon ^^ space ^^ constant_expression e.t

and struct_declaration = function
  | Struct_declaration (specs, ds) ->
    let before_paren = match ds with
      | (Field_declarator d | Field_width (Some d, _)) :: _ ->
        declarator_starts_with_paren d
      | _ -> false
    in
    group (specifier_qualifier_list ~before_paren specs
           ^?^ nest 2 (comma_list struct_declarator ds)) ^^ semi
  | Struct_assert e ->
    static_assert_declaration e

and struct_or_union_specifier = function
  | Struct_def (su, attrs, name, sd) ->
    (struct_or_union su.t ^?^ attribute_specifiers attrs ^?^ optional identifier name)
    ^^ space ^^ (match sd with
        | [] -> lbrace ^^ rbrace
        | sd -> brace_block (List.map struct_declaration sd))
  | Struct_ref (su, attrs, name) ->
    struct_or_union su.t ^?^ attribute_specifiers attrs ^?^ identifier name

and enumerator (name, attrs, value) =
  let name = identifier name ^?^ attribute_specifiers attrs in
  match value with
  | None -> name
  | Some e -> name ^^ !^" = " ^^ constant_expression e.t

and enum_specifier = function
  | Enum_definition {attrs; name; members} ->
    (!^"enum" ^?^ attribute_specifiers attrs ^?^ optional identifier name)
    ^^ space ^^ brace_list (node enumerator) members
  | Enum_name (attrs, name) ->
    !^"enum" ^?^ attribute_specifiers attrs ^?^ identifier name

and abstract_declarator = function
  | Abstract_declarator_pointer (ptr, rest) ->
    pointer ~next:(optional (node direct_abstract_declarator) rest) ptr
  | ad -> direct_abstract_declarator ad

and direct_abstract_declarator = function
  | Abstract_declarator_array (ad, a) ->
    optional (node direct_abstract_declarator) ad
    ^^ brackets (array_declarator a)
  | Abstract_declarator_function (ad, params) ->
    optional (node direct_abstract_declarator) ad
    ^^ parameter_type_list params
  | Abstract_declarator_pointer _ as ad ->
    parens (abstract_declarator ad)

and parameter_type_list = function
  | Parameters_fixed xs ->
    paren_list (node parameter_declaration) xs
  | Parameters_variadic (xs, _) ->
    paren_list Fun.id (List.map (node parameter_declaration) xs @ [!^"..."])

and parameter_declaration = function
  | Parameter_named (specs, d) ->
    declaration_specifiers ~before_paren:(declarator_starts_with_paren d) specs
    ^?^ declarator d
  | Parameter_abstract (specs, ad) ->
    let before_paren = match ad with
      | Some ad -> abstract_declarator_starts_with_paren ad.t
      | None -> false
    in
    declaration_specifiers ~before_paren specs
    ^?^ optional (node abstract_declarator) ad

and type_name (Type_name (specs, ad)) =
  let before_paren = match ad with
    | Some ad -> abstract_declarator_starts_with_paren ad.t
    | None -> false
  in
  specifier_qualifier_list ~before_paren specs
  ^?^ optional (node abstract_declarator) ad

(* Expressions, by decreasing precedence *)

and primary_expression = function
  | Expression_var v ->
    identifier v
  | Expression_constant c ->
    constant c.t
  | Expression_string s ->
    string_literals s
  | Expression_generic_selection (e, cases) ->
    !^"_Generic"
    ^^ paren_list Fun.id
      (assignment_expression e.t :: List.map (node generic_association) cases)
  | Expression_statement_extension stmt ->
    !^"__extension__" ^^ parens (statement stmt.t)
  | Expression_va_arg (e, t) ->
    !^"__builtin_va_arg"
    ^^ paren_list Fun.id [assignment_expression e.t; type_name t.t]
  | Expression_types_compatible (t1, t2) ->
    !^"__builtin_types_compatible_p" ^^ paren_list Fun.id [type_name t1.t; type_name t2.t]
  | Expression_choose_expr (c, e1, e2) ->
    !^"__builtin_choose_expr"
    ^^ paren_list Fun.id [assignment_expression c.t; assignment_expression e1.t;
                          assignment_expression e2.t]
  | Expression_offsetof (t, member, ds) ->
    !^"__builtin_offsetof"
    ^^ paren_list Fun.id [type_name t.t;
                          identifier member ^^ concat_map (node designator) ds]
  | e ->
    parens (expression e)

and generic_association = function
  | Generic_association_type (t, e) ->
    group (type_name t.t ^^ colon ^^ nest 2 (break 1 ^^ assignment_expression e.t))
  | Generic_association_default (_, e) ->
    group (!^"default" ^^ colon ^^ nest 2 (break 1 ^^ assignment_expression e.t))

(* A numeric constant followed by [.], [++], [--] or [->] could lex as a
   single preprocessing number: [1.5.m], [0x1e++] *)
and postfix_operand = function
  | Expression_constant {t = Cst_integer _ | Cst_decimal_float _
                             | Cst_hexadecimal_float _; _} as e ->
    parens (expression e)
  | e -> postfix_expression e

and postfix_expression = function
  | Expression_index (e, i) ->
    postfix_expression e.t ^^ group (brackets (nest 2 (break 0 ^^ expression i.t) ^^ break 0))
  | Expression_call (e, es) ->
    postfix_expression e.t ^^ paren_list (node assignment_expression) es
  | Expression_dot (e, id) ->
    postfix_operand e.t ^^ dot ^^ identifier id
  | Expression_arrow (e, id) ->
    postfix_operand e.t ^^ !^"->" ^^ identifier id
  | Expression_unary_op ({t = `U_post_inc; _}, e) ->
    postfix_operand e.t ^^ !^"++"
  | Expression_unary_op ({t = `U_post_dec; _}, e) ->
    postfix_operand e.t ^^ !^"--"
  | Expression_initializer (typ, inits) ->
    parens (type_name typ.t) ^^ brace_list (node initializer_) inits
  | e -> primary_expression e

and unary_expression = function
  | Expression_unary_op ({t = `U_pre_inc; _}, e) ->
    prefix_operator "++" e.t ^^ unary_expression e.t
  | Expression_unary_op ({t = `U_pre_dec; _}, e) ->
    prefix_operator "--" e.t ^^ unary_expression e.t
  | Expression_unary_op ({t = #other_unary_op as op; _}, e) ->
    prefix_operator (other_unary_operator op) e.t ^^ cast_expression e.t
  | Expression_sizeof_expr e ->
    !^"sizeof" ^^ space ^^ unary_expression e.t
  | Expression_sizeof_type typ ->
    !^"sizeof" ^^ parens (type_name typ.t)
  | Expression_alignof_type typ ->
    !^"_Alignof" ^^ parens (type_name typ.t)
  | Expression_label_address l ->
    !^"&&" ^^ identifier l
  | e -> postfix_expression e

and cast_expression = function
  | Expression_cast (typ, e) ->
    parens (type_name typ.t) ^^ cast_expression e.t
  | e -> unary_expression e

(* Binary operators of [level] and above; the right operand of a binary
   operator is at the level just above the operator. *)
and binary_expression level e =
  match e with
  | Expression_binary_op ({t = op; _}, lhs, rhs) when level_of op <= level ->
    let op_level = level_of op in
    break_before (has_block rhs.t)
      (binary_expression op_level lhs.t ^^ space ^^ !^(binary_operator op))
      (binary_operand op_level rhs.t)
  | e -> cast_expression e

and binary_operand op_level e =
  match op_level with
  | Multiplicative -> cast_expression e
  | Additive -> binary_expression Multiplicative e
  | Shift -> binary_expression Additive e
  | Relational -> binary_expression Shift e
  | Equality -> binary_expression Relational e
  | Bitwise_and -> binary_expression Equality e
  | Bitwise_xor -> binary_expression Bitwise_and e
  | Bitwise_or -> binary_expression Bitwise_xor e
  | Logical_and -> binary_expression Bitwise_or e
  | Logical_or -> binary_expression Logical_and e

and logical_or_expression e = binary_expression Logical_or e

and conditional_expression = function
  | Expression_conditional {cond; then_; else_} ->
    group (logical_or_expression cond.t
           ^^ nest 2 (break 1 ^^ !^"? " ^^ assignment_expression then_.t
                      ^^ break 1 ^^ !^": " ^^ conditional_expression else_.t))
  | e -> logical_or_expression e

and assignment_expression = function
  | Expression_assignment (lhs, op, rhs) ->
    break_before (has_block rhs.t)
      (unary_expression lhs.t ^^ space ^^ !^(assignment_operator op.t))
      (assignment_expression rhs.t)
  | e -> conditional_expression e

and expression = function
  | Expression_comma (lhs, rhs) ->
    group (expression lhs.t ^^ comma ^^ break 1 ^^ assignment_expression rhs.t)
  | e -> assignment_expression e

and constant_expression e = conditional_expression e

and initializer_ {init_designator; init_expr} =
  match init_designator with
  | [] -> c_initializer init_expr.t
  | ds ->
    group (concat_map (node designator) ds ^^ !^" ="
           ^^ nest 2 (break 1 ^^ c_initializer init_expr.t))

and c_initializer = function
  | Init_expr e -> assignment_expression e.t
  | Init_list es -> brace_list (node initializer_) es

and designator = function
  | Design_index e -> brackets (constant_expression e.t)
  | Design_range (lo, hi) ->
    brackets (constant_expression lo.t ^^ !^" ... " ^^ constant_expression hi.t)
  | Design_dot i -> dot ^^ identifier i

(* Declarations *)

and declaration = function
  | Declaration_var (specs, items) ->
    group (declaration_specifiers ~before_paren:(first_item_paren items) specs
           ^?^ init_declarator_list items) ^^ semi
  | Declaration_typedef (specs, items) ->
    (* [__extension__] must come first, the other specifiers can follow
       [typedef] *)
    let is_ext s = match s.t with `Gnu_Extension -> true | _ -> false in
    let exts, before = List.partition is_ext specs.sp_before in
    group (words (node declaration_specifier) exts
           ^?^ !^"typedef"
           ^?^ declaration_specifiers ~before_paren:(first_item_paren items)
             {specs with sp_before = before}
           ^?^ init_declarator_list items) ^^ semi
  | Declaration_static_assert sad ->
    static_assert_declaration sad

and first_item_paren = function
  | {t = (d, _); _} :: _ -> declarator_starts_with_paren d
  | [] -> false

(* Declarators after the first one are indented, but not their contents *)
and init_declarator_list xs =
  separate_map (comma ^^ nest 2 (break 1)) (node init_declarator) xs

and init_declarator (d, i) =
  match i with
  | None -> declarator d
  | Some i ->
    let block = match i.t with
      | Init_expr e -> has_block e.t
      | Init_list _ -> false
    in
    break_before block (declarator d ^^ !^" =") (c_initializer i.t)

(* Statements *)

(* Does the statement end with an [if] without [else]? It would capture the
   [else] of an enclosing [if]. *)
and ends_with_if_without_else = function
  | Statement_if {else_ = None; _} -> true
  | Statement_if {else_ = Some s; _}
  | Statement_while {body = s; _}
  | Statement_for {body = s; _}
  | Statement_for_decl {body = s; _}
  | Statement_switch {body = s; _}
  | Statement_label {body = s; _}
  | Statement_case {body = s; _}
  | Statement_case_range {body = s; _}
  | Statement_default {body = s; _} -> ends_with_if_without_else s.t
  | _ -> false

and braced s = Statement_compound [{t = s; p = dummy_range}]

(* A statement nested in another one. [before_else] is set when the
   statement is followed by an [else]. *)
and sub_statement ?(before_else=false) s =
  match s with
  | Statement_declaration _ | Statement_attribute _ -> braced s
  | s when before_else && ends_with_if_without_else s -> braced s
  | s -> s

(* The body of a control statement, after its header *)
and body ?before_else s =
  match sub_statement ?before_else s with
  | Statement_skip -> semi
  | Statement_compound _ as s -> hardline ^^ statement s
  | s -> nest 2 (break 1 ^^ statement s)

and header keyword doc =
  group (!^keyword ^^ space ^^ parens (nest 2 doc))

and labeled label s =
  label ^^ hardline ^^ statement (sub_statement s)

and statement stmt =
  match stmt with
  | Statement_label {name; attrs; body} ->
    labeled (identifier name ^^ colon ^?^ attribute_specifiers attrs) body.t
  | Statement_case {case; body} ->
    labeled (group (!^"case " ^^ constant_expression case.t ^^ colon)) body.t
  | Statement_case_range {low; high; body} ->
    labeled (group (!^"case " ^^ constant_expression low.t ^^ !^" ... "
                    ^^ constant_expression high.t ^^ colon)) body.t
  | Statement_default {default=_; body} ->
    labeled (!^"default" ^^ colon) body.t
  | Statement_skip -> semi
  | Statement_expression e ->
    expression e.t ^^ semi
  | Statement_goto id ->
    !^"goto " ^^ identifier id ^^ semi
  | Statement_goto_computed e ->
    !^"goto *" ^^ expression e.t ^^ semi
  | Statement_asm a -> asm_statement a
  | Statement_continue -> !^"continue" ^^ semi
  | Statement_break -> !^"break" ^^ semi
  | Statement_return None -> !^"return" ^^ semi
  | Statement_return (Some e) ->
    !^"return " ^^ expression e.t ^^ semi
  | Statement_while {cond; body = b} ->
    group (header "while" (expression cond.t) ^^ body b.t)
  | Statement_do_while {body = b; cond} ->
    let b = sub_statement b.t in
    let sep = match b with
      | Statement_compound _ -> hardline
      | _ -> break 1
    in
    group (!^"do" ^^ body b ^^ sep ^^ header "while" (expression cond.t) ^^ semi)
  | Statement_for {pre; cond; post; body = b} ->
    group (header "for" (for_clauses (optional (node expression) pre ^^ semi) cond post)
           ^^ body b.t)
  | Statement_for_decl {decl; cond; post; body = b} ->
    group (header "for" (for_clauses (declaration decl.t) cond post) ^^ body b.t)
  | Statement_if {cond; then_; else_ = Some else_} ->
    let then_ = sub_statement ~before_else:true then_.t in
    let else_part = match sub_statement else_.t with
      | Statement_if _ as s -> !^"else " ^^ statement s
      | s -> !^"else" ^^ body s
    in
    let sep = match then_ with
      | Statement_compound _ -> hardline
      | _ -> break 1
    in
    group (header "if" (expression cond.t) ^^ body then_ ^^ sep ^^ else_part)
  | Statement_if {cond; then_; else_ = None} ->
    group (header "if" (expression cond.t) ^^ body then_.t)
  | Statement_switch {scrutinee; body = b} ->
    group (header "switch" (expression scrutinee.t) ^^ body b.t)
  | Statement_compound items ->
    brace_block (List.map (node block_item) items)
  | Statement_declaration _ | Statement_attribute _ ->
    statement (braced stmt)

and asm_statement a =
  let section f = Option.map (comma_list f) in
  let rec trim = function
    | None :: rest -> trim rest
    | l -> l
  in
  (* sections are printed up to the last present one; colons are separated
     by spaces, [::] is a token in C23 *)
  let sections =
    List.rev (trim (List.rev [section (node asm_operand) a.asm_outputs;
                              section (node asm_operand) a.asm_inputs;
                              section string_literals a.asm_clobbers;
                              section identifier a.asm_labels]))
  in
  let section s =
    break 1 ^^ colon ^^ match s with
    | Some d when not (is_empty d) -> space ^^ d
    | _ -> empty
  in
  group (!^"__asm__" ^?^ words (node asm_qualifier) a.asm_qualifiers)
  ^^ group (parens (nest 2 (string_literals a.asm_template
                            ^^ concat_map section sections)))
  ^^ semi

and asm_qualifier = function
  | `volatile -> !^"volatile"
  | `inline -> !^"inline"
  | `goto -> !^"goto"

and asm_operand {asm_name; asm_constraint; asm_expr} =
  optional (fun n -> brackets (identifier n) ^^ space) asm_name
  ^^ string_literals asm_constraint ^^ parens (expression asm_expr.t)

and for_clauses init cond post =
  let clause = optional (fun e -> break 1 ^^ expression e.t) in
  init ^^ clause cond ^^ semi ^^ clause post

and block_item = function
  | Statement_declaration d -> declaration d.t
  | Statement_attribute attrs -> attribute_specifiers attrs ^^ semi
  | s -> statement s

(* Translation unit *)

let function_definition (Function_definition (specs, d, decls, body)) =
  let body = match body.t with
    | Statement_compound _ -> body.t
    | s -> braced s
  in
  group (declaration_specifiers ~before_paren:(declarator_starts_with_paren d) specs
         ^?^ declarator d)
  ^^ concat_map (fun d -> hardline ^^ declaration d.t) decls
  ^^ hardline ^^ statement body

let external_declaration = function
  | Top_function_definition tf -> function_definition tf
  | Top_declaration td -> declaration td.t
  | Top_asm ss -> !^"__asm__" ^^ parens (string_literals ss) ^^ semi

let translation_unit_file tu =
  separate_map hardline (node external_declaration) tu
