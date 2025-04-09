open Defs
open Preast
open PPrint

let node f e = f e.t

let sep lhs sep rhs =
  group lhs ^^ sep ^/^ group rhs

let (^?^) lhs rhs =
  match is_empty lhs, is_empty rhs with
  | true, _ -> rhs
  | _, true -> lhs
  | false, false -> lhs ^/^ rhs

let (^!^) lhs rhs =
  lhs ^^ hardline ^^ rhs

let (^!>>^) lhs rhs =
  lhs ^^ nest 2 (hardline ^^ rhs)

let grouped f x = group (f x)
let spaced_list f = separate_map (break 1) (grouped f)
let comma_list f = separate_map (comma ^^ break 1) (grouped f)

let optional ?(default=empty) f = function
  | None -> default
  | Some x -> f x

let name = string

let typedef_name = name
let typedef_name_spec = typedef_name
let var_name = name
let general_identifier = name

let constant ( Cst_char s | Cst_decimal_float s
             | Cst_hexadecimal_float s | Cst_integer s ) =
  string s

let struct_or_union = function
  | `Struct -> !^"struct"
  | `Union  -> !^"union"

let string_literal (Str_literal s) =
  string s

let string_literals = spaced_list (node string_literal)

let brace_block doc =
  braces (nest 2 (hardline ^^ doc) ^^ hardline)

let type_qualifier = function
  | `const    -> !^"const"
  | `restrict -> !^"restrict"
  | `volatile -> !^"volatile"
  | `_Atomic  -> !^"_Atomic"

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

(* Types and expressions *)

let rec atomic_type_specifier t =
  !^"_Atomic" ^^ parens (type_name t)

and static_assert_declaration (Static_assert (e, ss)) =
  !^"_Static_assert"
  ^^ parens (constant_expression e.t ^^ !^"," ^/^ string_literals ss)
  ^^ !^";"

and alignment_specifier = function
  | `Align_as_type t -> !^"_Alignas" ^^ parens (type_name t.t)
  | `Align_as_expr e -> !^"_Alignas" ^^ parens (constant_expression e.t)

and attribute_specifier : _ attribute_specifier -> _ = function
  | `Gnu_Attribute ls ->
    !^"__attribute__" ^^ parens (parens (comma_list attribute ls))
  | `Gnu_Extension -> string "__extension__"
  | `Gnu_Asm es ->
    !^"__attribute__" ^^ parens (comma_list (node assignment_expression) es)

and attribute = function
  | (id, None) -> name id.t
  | (id, Some es) ->
    name id.t ^^ parens (comma_list (node assignment_expression) es)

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
  | Tsu_typedef t -> typedef_name_spec         t.t

and type_specifier = function
  | Ts_unique tsu -> type_specifier_unique tsu.t
  | Ts_nonunique tsnu -> spaced_list (node type_specifier_nonunique) tsnu

and declaration_specifier = function
  | #storage_class_specifier as scs -> storage_class_specifier scs
  | #type_qualifier as tq -> type_qualifier tq
  | #function_specifier as fs -> function_specifier fs
  | #alignment_specifier as as_ -> alignment_specifier as_
  | #attribute_specifier as as_ -> attribute_specifier as_

and declaration_specifiers (ts, ds) =
  type_specifier ts ^?^ spaced_list (node declaration_specifier) ds

and specifier_qualifier_list spec quals =
  type_specifier spec ^?^ spaced_list (node specifier_qualifier) quals

and pointer (Pointer (_, quals, ptr')) =
  !^"*"
  ^^ spaced_list (node type_qualifier) quals
  ^^ optional pointer ptr'

and declarator = function
  | Declarator_pointer (ptr, dd) ->
    pointer ptr ^/^ direct_declarator dd
  | d -> direct_declarator d

and direct_declarator = function
  | Declarator_identifier id -> general_identifier id.t
  | Declarator_array (dd, ad) ->
    direct_declarator dd ^^ brackets (array_declarator ad)
  | Declarator_function (dd, params) ->
    direct_declarator dd ^^ parens (parameter_type_list params)
  | Declarator_other (dd, names) ->
    direct_declarator dd ^^ parens (comma_list (node name) names)
  | d -> parens (declarator d)

and array_declarator = function
  | Array_simple tqs ->
    spaced_list (node type_qualifier) tqs
  | Array_expr (tqs, e) ->
    spaced_list (node type_qualifier) tqs
    ^?^ assignment_expression e.t
  | Array_static_expr (_, tqs, e) ->
    !^"static"
    ^?^ spaced_list (node type_qualifier) tqs
    ^?^ assignment_expression e.t
  | Array_star (tqs, _) ->
    spaced_list (node type_qualifier) tqs ^^ !^"*"

and struct_declarator = function
  | Field_declarator d -> declarator d
  | Field_width (None, e) ->
    !^":" ^/^ constant_expression e.t
  | Field_width (Some d, e) ->
    declarator d ^/^ !^":" ^/^ constant_expression e.t

and struct_declaration = function
  | Struct_declaration (a, b, c) ->
    (specifier_qualifier_list a b ^?^ comma_list struct_declarator c) ^^ !^";"
  | Struct_assert e ->
    static_assert_declaration e

and struct_declaration_list xs =
  spaced_list struct_declaration xs

and struct_or_union_specifier = function
  | Struct_def (su, None, sd) ->
    struct_or_union su.t
    ^/^ braces (struct_declaration_list sd)
  | Struct_def (su, Some gi, sd) ->
    struct_or_union su.t ^/^ general_identifier gi.t
    ^/^ braces (struct_declaration_list sd)
  | Struct_ref (su, gi) ->
    struct_or_union su.t ^/^ general_identifier gi.t

and enumerator (gi, value) =
  let gi = general_identifier gi.t in
  match value with
  | None -> gi
  | Some e ->
    gi ^/^ !^"=" ^/^ constant_expression e.t

and enum_specifier = function
  | Enum_definition {name = None; members} ->
    !^"enum"
    ^/^ braces (comma_list (node enumerator) members)
  | Enum_definition {name = Some gi; members} ->
    !^"enum" ^/^ general_identifier gi.t
    ^/^ braces (comma_list (node enumerator) members)
  | Enum_name gi ->
    !^"enum" ^/^ general_identifier gi.t

and abstract_declarator = function
  | Abstract_declarator_pointer (ptr, rest) ->
    pointer ptr ^?^ optional (node abstract_declarator) rest
  | ad -> direct_abstract_declarator ad

and direct_abstract_declarator = function
  | Abstract_declarator_array (dad, ad) ->
    optional (node direct_abstract_declarator) dad
    ^^ brackets (array_declarator ad)
  | Abstract_declarator_function (dad, params) ->
    optional (node direct_abstract_declarator) dad
    ^^ parens (parameter_type_list params)
  | ad -> parens (abstract_declarator ad)

and parameter_type_list = function
  | Parameters_fixed xs ->
    comma_list (node parameter_declaration) xs
  | Parameters_variadic (xs, _) ->
    comma_list (node parameter_declaration) xs ^^ !^"," ^/^ !^"..."

and parameter_declaration = function
  | Parameter_named (specs, vn) ->
    declaration_specifiers specs
    ^/^ declarator vn
  | Parameter_abstract (specs, ad) ->
    declaration_specifiers specs
    ^?^ optional (node abstract_declarator) ad

and type_name (Type_name (spec, quals, decl)) =
  specifier_qualifier_list spec quals
  ^?^ optional (node abstract_declarator) decl

and primary_expression = function
  | Expression_var v ->
    string v.t
  | Expression_constant c ->
    constant c.t
  | Expression_string s ->
    string_literals s
  | Expression_generic_selection (e, cases) ->
    generic_selection e cases
  | Expression_statement_extension stmt ->
    string "__extension__" ^^
    parens (statement ~followed_by_else:false stmt.t)
  | e ->
    parens (expression e)

and generic_selection e cases =
  string "_Generic" ^^
  parens (sep
            (assignment_expression e.t)
            !^","
            (comma_list (node generic_association) cases))

and generic_association = function
  | Generic_association_type (t, e) ->
    sep (type_name t.t) !^":" (assignment_expression e.t)
  | Generic_association_default (_, e) ->
    sep !^"default" !^":" (assignment_expression e.t)

and postfix_expression = function
  | Expression_index (e, i) ->
    postfix_expression e.t ^^ brackets (expression i.t)
  | Expression_call (e, es) ->
    postfix_expression e.t ^^ parens (comma_list (node assignment_expression) es)
  | Expression_dot (e, id) ->
    postfix_expression e.t ^^ !^"." ^^ general_identifier id.t
  | Expression_arrow (e, id) ->
    postfix_expression e.t ^^ !^"->" ^^ general_identifier id.t
  | Expression_unary_op ({t = `U_post_inc; _}, e) ->
    postfix_expression e.t ^^ !^"++"
  | Expression_unary_op ({t = `U_post_dec; _}, e) ->
    postfix_expression e.t ^^ !^"--"
  | Expression_initializer (typ, inits) ->
    parens (type_name typ.t) ^^ braces (comma_list (node initializer_) inits)
  | e -> primary_expression e

and unary_expression = function
  | Expression_unary_op ({t = `U_pre_inc; _}, e) ->
    !^"++" ^^ unary_expression e.t
  | Expression_unary_op ({t = `U_pre_dec; _}, e) ->
    !^"--" ^^ unary_expression e.t
  | Expression_unary_op ({t = #other_unary_op as op; _}, e) ->
    other_unary_operator op ^^ cast_expression e.t
  | Expression_sizeof_expr e ->
    !^"sizeof" ^/^ unary_expression e.t
  | Expression_sizeof_type typ ->
    !^"sizeof" ^^ parens (type_name typ.t)
  | Expression_alignof_type typ ->
    !^"_Alignof" ^^ parens (type_name typ.t)
  | e -> postfix_expression e

and other_unary_operator : other_unary_op -> document = function
  | `U_address_of       -> !^"&"
  | `U_dereference      -> !^"*"
  | `U_plus             -> !^"+"
  | `U_minus            -> !^"-"
  | `U_bitwise_negation -> !^"~"
  | `U_logical_negation -> !^"!"

and cast_expression = function
  | Expression_cast (typ, e) ->
    parens (type_name typ.t) ^^ cast_expression e.t
  | e -> unary_expression e

and multiplicative_operator : multiplicative_op -> document = function
  | `B_multiply -> !^"*"
  | `B_divise   -> !^"/"
  | `B_modulus  -> !^"%"

and multiplicative_expression = function
  | Expression_binary_op ({t = #multiplicative_op as op; _}, lhs, rhs) ->
    multiplicative_expression lhs.t
    ^/^ multiplicative_operator op
    ^/^ cast_expression rhs.t
  | e -> cast_expression e

and additive_operator : additive_op -> document = function
  | `B_add      -> !^"+"
  | `B_subtract -> !^"-"

and additive_expression = function
  | Expression_binary_op ({t = #additive_op as op; _}, lhs, rhs) ->
    additive_expression lhs.t
    ^/^ additive_operator op
    ^/^ multiplicative_expression rhs.t
  | e -> multiplicative_expression e

and shift_operator : shift_op -> document = function
  | `B_shift_left  -> !^"<<"
  | `B_shift_right -> !^">>"

and shift_expression = function
  | Expression_binary_op ({t = #shift_op as op; _}, lhs, rhs) ->
    shift_expression lhs.t
    ^/^ shift_operator op
    ^/^ additive_expression rhs.t
  | e -> additive_expression e

and relational_operator : order_op -> document = function
  | `R_less             -> !^"<"
  | `R_greater          -> !^">"
  | `R_less_or_equal    -> !^"<="
  | `R_greater_or_equal -> !^">="

and relational_expression = function
  | Expression_relation_op ({t = #order_op as op; _}, lhs, rhs) ->
    relational_expression lhs.t
    ^/^ relational_operator op
    ^/^ shift_expression rhs.t
  | e -> shift_expression e

and equality_operator = function
  | `R_equal     -> !^"=="
  | `R_not_equal -> !^"!="

and equality_expression = function
  | Expression_relation_op ({t = #equality_op as op; _}, lhs, rhs) ->
    equality_expression lhs.t
    ^/^ equality_operator op
    ^/^ relational_expression rhs.t
  | e -> relational_expression e

and and_expression = function
  | Expression_binary_op ({t = `B_bitwise_and; _}, lhs, rhs) ->
    and_expression lhs.t
    ^/^ !^"&"
    ^/^ equality_expression rhs.t
  | e -> equality_expression e

and exclusive_or_expression = function
  | Expression_binary_op ({t = `B_bitwise_xor; _}, lhs, rhs) ->
    exclusive_or_expression lhs.t
    ^/^ !^"^"
    ^/^ and_expression rhs.t
  | e -> and_expression e

and inclusive_or_expression = function
  | Expression_binary_op ({t = `B_bitwise_or; _}, lhs, rhs) ->
    inclusive_or_expression lhs.t
    ^/^ !^"|"
    ^/^ exclusive_or_expression rhs.t
  | e -> exclusive_or_expression e

and logical_and_expression = function
  | Expression_relation_op ({t = `R_logical_and; _}, lhs, rhs) ->
    logical_and_expression lhs.t
    ^/^ !^"&&"
    ^/^ inclusive_or_expression rhs.t
  | e -> inclusive_or_expression e

and logical_or_expression = function
  | Expression_relation_op ({t = `R_logical_or; _}, lhs, rhs)  ->
    logical_or_expression lhs.t
    ^/^ !^"||"
    ^/^ logical_and_expression rhs.t
  | e -> logical_and_expression e

and conditional_expression = function
  | Expression_conditional {cond; then_; else_} ->
    logical_or_expression cond.t
    ^/^ !^"?"
    ^/^ expression then_.t
    ^/^ !^":"
    ^/^ conditional_expression else_.t
  | e -> logical_or_expression e

and assignment_expression = function
  | Expression_assignment (lhs, op, rhs) ->
    unary_expression lhs.t
    ^/^ assignment_operator op.t
    ^/^ assignment_expression rhs.t
  | e -> conditional_expression e

and assignment_operator = function
  | None               -> !^"="
  | Some `B_multiply    -> !^"*="
  | Some `B_divise      -> !^"/="
  | Some `B_modulus     -> !^"%="
  | Some `B_add         -> !^"+="
  | Some `B_subtract    -> !^"-="
  | Some `B_shift_left  -> !^"<<="
  | Some `B_shift_right -> !^">>="
  | Some `B_bitwise_and -> !^"&="
  | Some `B_bitwise_xor -> !^"^="
  | Some `B_bitwise_or  -> !^"|="

and expression = function
  | Expression_comma (lhs, rhs) ->
    sep (expression lhs.t) !^"," (assignment_expression rhs.t)
  | e -> group (assignment_expression e)

and constant_expression e = conditional_expression e

and initializer_ {init_designator; init_expr} =
  designation init_designator ^?^ c_initializer init_expr.t

and designation = function
  | [] -> empty
  | xs -> concat_map (node designator) xs ^/^ !^"="

and c_initializer = function
  | Init_expr e -> assignment_expression e.t
  | Init_list es -> braces (comma_list (node initializer_) es)

and designator = function
  | Design_index e -> brackets (constant_expression e.t)
  | Design_dot i -> !^"." ^^ general_identifier i.t

(* Declarations *)

and declaration = function
  | Declaration_var (specs, init) ->
    (declaration_specifiers specs
    ^?^ init_declarator_list init)
    ^^ !^";"
  | Declaration_typedef (specs, init) ->
    (!^"typedef" ^/^ declaration_specifiers specs
    ^?^ init_declarator_list init)
    ^^ !^";"
  | Declaration_static_assert sad ->
    static_assert_declaration sad

and init_declarator_list xs =
  comma_list (node init_declarator) xs

and init_declarator (d, i) =
  let d = declarator d in
  match i with
  | None -> d
  | Some i -> d ^/^ !^"=" ^/^ c_initializer i.t

(* Statements *)

and nest_statement ~followed_by_else = function
  | Statement_skip as stmt ->
    statement ~followed_by_else stmt
  | Statement_compound _ as stmt ->
    empty ^/^ statement ~followed_by_else stmt
  | stmt -> nest 2 (empty ^/^ statement ~followed_by_else stmt)

and statement ~followed_by_else stmt =
  group @@
  match stmt with
  (* labeled_statement *)
  | Statement_label {name; body} ->
    general_identifier name.t ^^ !^":"
    ^!^ statement ~followed_by_else body.t
  | Statement_case {case; body} ->
    group (!^"case" ^/^ constant_expression case.t ^^ !^":")
    ^!^ statement ~followed_by_else body.t
  | Statement_default {default=_; body} ->
    !^"default" ^^ !^":"
    ^!^ statement ~followed_by_else body.t
  (* expression_statement *)
  | Statement_skip -> !^";"
  | Statement_expression e ->
    expression e.t ^^ !^";"
  (*jump_statement *)
  | Statement_goto id ->
    !^"goto" ^/^ general_identifier id.t ^^ !^";"
  | Statement_continue->
    !^"continue" ^^ !^";"
  | Statement_break->
    !^"break" ^^ !^";"
  | Statement_return None ->
    !^"return" ^^ !^";"
  | Statement_return (Some e) ->
    !^"return" ^/^ expression e.t ^^ !^";"
  (* iteration_statement *)
  | Statement_while {cond; body} ->
    group (!^"while" ^/^ parens (expression cond.t)) ^^ nest_statement ~followed_by_else body.t
  | Statement_do_while {body; cond} ->
    !^"do" ^^ nest_statement ~followed_by_else:false body.t ^/^
    group (!^"while" ^/^ parens (expression cond.t) ^^ !^";")
  | Statement_for {pre; cond; post; body} ->
    !^"for" ^/^ parens (
      (optional (node expression) pre ^^ !^";" ^?^ optional (node expression) cond) ^^ !^";" ^?^
      optional (node expression) post
    ) ^^ nest_statement ~followed_by_else body.t
  | Statement_for_decl {decl; cond; post; body} ->
    !^"for" ^/^ parens (
      declaration decl.t ^?^
      optional (node expression) cond ^^ !^";" ^?^
      optional (node expression) post
    ) ^^ nest_statement ~followed_by_else body.t
  (* selection_statement *)
  | Statement_if {cond; then_; else_ = Some else_} ->
    (group (!^"if" ^/^ parens (expression cond.t))
    ^^ nest_statement ~followed_by_else:true then_.t)
    ^/^ group (!^"else" ^^ nest_statement ~followed_by_else else_.t)
  | Statement_if {cond; then_; else_ = None } ->
    let doc =
      group (!^"if" ^/^ parens (expression cond.t))
      ^^ group (nest_statement ~followed_by_else:false then_.t)
    in
    if followed_by_else
    then braces doc
    else doc
  | Statement_switch {scrutinee; body} ->
    group (!^"switch" ^/^ parens (expression scrutinee.t))
    ^^ nest_statement ~followed_by_else body.t
  (* compound_statement *)
  | Statement_compound bis -> compound_statement bis
  | Statement_declaration _ -> invalid_arg "declaration allowed only in compound statement"

and compound_statement bis =
  brace_block (spaced_list (node block_item) bis)

and block_item = function
  | Statement_declaration d -> declaration d.t
  | s -> statement ~followed_by_else:false s

(* Translation unit *)

let function_definition (Function_definition (spec, decl, decls, stmt)) =
  group (
    declaration_specifiers spec
    ^/^ declarator decl
    ^?^ spaced_list (node declaration) decls
  ) ^/^
  let stmts = match stmt.t with
    | Statement_compound stmts -> stmts
    | _ -> [stmt]
  in
  compound_statement stmts

let external_declaration = function
  | Top_function_definition tf -> function_definition tf
  | Top_declaration td -> declaration td.t

let translation_unit_file tu =
  spaced_list (node external_declaration) tu
