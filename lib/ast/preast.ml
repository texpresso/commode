open Utils
open Defs

type statement = statement_ node
[@@deriving show { with_path = false }, eq]

and statement_ =
  | Statement_label of { name: identifier; attrs: attribute_specifiers;
                         body: statement }
  | Statement_case of { case: expression; body: statement }
  (* GNU case range: case low ... high: *)
  | Statement_case_range of { low: expression; high: expression; body: statement }
  | Statement_default of { default: range; body: statement }
  | Statement_if of { cond: expression; then_: statement; else_: statement option }
  | Statement_switch of { scrutinee: expression; body: statement }
  | Statement_skip
  | Statement_expression of expression
  | Statement_while of { cond: expression; body: statement }
  | Statement_do_while of { body: statement; cond: expression }
  | Statement_for of { pre: expression option;
                       cond: expression option;
                       post: expression option;
                       body: statement;
                     }
  | Statement_for_decl of { decl: declaration;
                            cond: expression option;
                            post: expression option;
                            body: statement;
                          }
  | Statement_compound of statement list
  | Statement_goto of identifier
  (* GNU computed goto: goto *expr; *)
  | Statement_goto_computed of expression
  | Statement_continue
  | Statement_break
  | Statement_return of expression option
  | Statement_declaration of declaration
  (* GNU null statement with attributes, as in __attribute__((fallthrough));
     like declarations, only allowed as a block item *)
  | Statement_attribute of attribute_specifiers
  | Statement_asm of asm_statement

(* GNU asm statement. The operand sections are present up to the last one
   written: [Some []] is an empty section, [None] an omitted one. *)
and asm_statement = {
  asm_qualifiers: asm_qualifier node list;
  asm_template: string_literal node list;
  asm_outputs: asm_operand list option;
  asm_inputs: asm_operand list option;
  asm_clobbers: string_literal node list list option;
  asm_labels: identifier list option;
}

and asm_operand = asm_operand_ node
and asm_operand_ = {
  asm_name: identifier option;
  asm_constraint: string_literal node list;
  asm_expr: expression;
}

and expression = expression_ node
and expression_ =
  | Expression_var of identifier
  | Expression_constant of constant node
  | Expression_string of string_literal node list
  | Expression_generic_selection of expression * generic_association list
  | Expression_index of expression * expression
  | Expression_call of expression * expression list
  | Expression_dot of expression * identifier
  | Expression_arrow of expression * identifier
  | Expression_unary_op of unary_op node * expression
  | Expression_binary_op of [binary_op | relation_op] node * expression * expression
  | Expression_conditional of { cond: expression; then_: expression; else_: expression}
  | Expression_cast of type_name * expression
  | Expression_initializer of type_name * initializer_ list
  | Expression_comma of expression * expression
  | Expression_assignment of expression * binary_op option node * expression
  | Expression_sizeof_expr of expression
  | Expression_sizeof_type of type_name
  | Expression_alignof_type of type_name
  | Expression_statement_extension of statement
  (* GNU extensions *)
  | Expression_label_address of identifier
  | Expression_va_arg of expression * type_name
  | Expression_offsetof of type_name * identifier * designator list
  | Expression_types_compatible of type_name * type_name
  | Expression_choose_expr of expression * expression * expression

and generic_association = generic_association_ node
and generic_association_ =
  | Generic_association_type of type_name * expression
  | Generic_association_default of range * expression

and initializer_ = initializer__ node
and initializer__ = {
  init_designator: designator list;
  init_expr: init_expr;
}

and init_expr = init_expr_ node
and init_expr_ =
  | Init_expr of expression
  | Init_list of initializer_ list

and designator = designator_ node
and designator_ =
  | Design_dot of identifier
  | Design_index of expression
  (* GNU range designator: [low ... high] *)
  | Design_range of expression * expression

and identifier = identifier_ node
and identifier_ = string

and type_name = type_name_ node
and type_name_ =
  Type_name of specifier_qualifier specifiers * abstract_declarator option

and declaration = declaration_ node
and declaration_ =
  | Declaration_static_assert of static_assert
  | Declaration_var of declaration_specifiers * declaration_item list
  | Declaration_typedef of declaration_specifiers * declaration_item list

and declaration_item = declaration_item_ node
and declaration_item_ = declarator * init_expr option

and static_assert =
  Static_assert of expression * string_literal node list

and translation_unit = top_declaration list
and top_declaration = top_declaration_ node
and top_declaration_ =
  | Top_function_definition of function_definition
  | Top_declaration of declaration
  (* GNU basic asm at file scope *)
  | Top_asm of string_literal node list

and enum_specifier = enum_specifier_ node
and enum_specifier_ =
  | Enum_name of attribute_specifiers * identifier
  | Enum_definition of {
      attrs: attribute_specifiers;
      name: identifier option;
      members: enumerator list;
    }

and enumerator = enumerator_ node
and enumerator_ = identifier * attribute_specifiers * expression option

and struct_specifier = struct_specifier_ node
and struct_specifier_ =
  | Struct_ref of struct_or_union * attribute_specifiers * identifier
  | Struct_def of struct_or_union * attribute_specifiers * identifier option *
                  struct_declaration list

and struct_or_union = [ `Struct | `Union ] node

and struct_declaration =
  | Struct_assert of static_assert
  | Struct_declaration of specifier_qualifier specifiers *
                          struct_declarator list

and struct_declarator =
  | Field_declarator of declarator
  | Field_width of declarator option * expression

and specifier_qualifier =
  [ type_qualifier
  | (expression, type_name) alignment_specifier
  | expression attribute_specifier
  | `Gnu_Extension ] node

and attribute_specifiers = expression attribute_specifier node list

and parameter_type_list =
  | Parameters_fixed of parameter_declaration list
  | Parameters_variadic of parameter_declaration list * range

and parameter_declaration = parameter_declaration_ node
and parameter_declaration_ =
  | Parameter_named of declaration_specifiers * declarator
  | Parameter_abstract of declaration_specifiers * abstract_declarator option

and abstract_declarator = abstract_declarator_ node
and abstract_declarator_ =
  | Abstract_declarator_array of abstract_declarator option * array_declarator
  | Abstract_declarator_function of abstract_declarator option * parameter_type_list
  | Abstract_declarator_pointer of pointer * abstract_declarator option

and atomic_type_specifier = atomic_type_specifier_ node
and atomic_type_specifier_ =
  | Atomic_type of type_name

and type_qualifiers = type_qualifier node list

and pointer =
  Pointer of range * type_qualifiers * pointer option

and declarator =
  | Declarator_identifier of identifier
  | Declarator_array of declarator * array_declarator
  | Declarator_function of declarator * parameter_type_list
  | Declarator_other of declarator * identifier list
  | Declarator_pointer of pointer * declarator
  (* GNU attributes and asm labels following a declarator, never empty *)
  | Declarator_attributes of declarator * attribute_specifiers

and array_declarator =
  | Array_simple of type_qualifiers
  | Array_expr of type_qualifiers * expression
  | Array_static_expr of range * type_qualifiers * expression
  | Array_star of type_qualifiers * range

(* The type specifiers of a declaration, with the other specifiers that
   appear before and after them, in source order. The position matters for
   GNU attributes: before the type they apply to the declaration, right
   after a struct definition they apply to the type. *)
and 'a specifiers = {
  sp_before: 'a list;
  sp_type: type_specifier;
  sp_after: 'a list;
}

and declaration_specifiers = declaration_specifier specifiers

and declaration_specifier = [
  | storage_class_specifier
  | type_qualifier
  | function_specifier
  | (expression, type_name) alignment_specifier
  | expression attribute_specifier
  | `Gnu_Extension
] node

and type_specifier =
  | Ts_unique of type_specifier_unique
  | Ts_nonunique of type_specifier_nonunique list

and type_specifier_unique = type_specifier_unique_ node
and type_specifier_unique_ =
  | Tsu_void
  | Tsu__Bool
  | Tsu__Atomic of type_name
  | Tsu_struct of struct_specifier
  | Tsu_enum of enum_specifier
  | Tsu_typedef of identifier
  | Tsu_typeof_expr of expression
  | Tsu_typeof_type of type_name

and type_specifier_nonunique = type_specifier_nonunique_ node
and type_specifier_nonunique_ =
  | Tsnu_char
  | Tsnu_short
  | Tsnu_int
  | Tsnu_long
  | Tsnu_float
  | Tsnu_double
  | Tsnu_signed
  | Tsnu_unsigned
  | Tsnu__Complex
  | Tsnu__int128

and function_definition =
    Function_definition of
      declaration_specifiers * declarator * declaration list * statement

(* The specifiers other than the type specifiers, ignoring their position *)
let specifier_list s = s.sp_before @ s.sp_after
