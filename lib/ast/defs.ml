open Utils

(* Equality on syntax trees ignores source positions: two trees are equal
   when they denote the same program text, up to layout. *)
let equal_range (_ : range) (_ : range) = true

type 'a node = {
  p: range;
  t: 'a;
}
[@@deriving show { with_path = false }, eq]

type other_unary_op = [
  | `U_address_of
  | `U_dereference
  | `U_plus
  | `U_minus
  | `U_bitwise_negation
  | `U_logical_negation
] [@@deriving show { with_path = false }, eq]

type unary_op = [
  | `U_pre_inc
  | `U_pre_dec
  | `U_post_inc
  | `U_post_dec
  | other_unary_op
] [@@deriving show { with_path = false }, eq]

type additive_op = [
  | `B_add
  | `B_subtract
] [@@deriving show { with_path = false }, eq]

type multiplicative_op = [
  | `B_multiply
  | `B_divise
  | `B_modulus
] [@@deriving show { with_path = false }, eq]

type shift_op = [
  | `B_shift_left
  | `B_shift_right
] [@@deriving show { with_path = false }, eq]

type binary_op = [
  | `B_bitwise_and
  | `B_bitwise_xor
  | `B_bitwise_or
  | additive_op
  | multiplicative_op
  | shift_op
] [@@deriving show { with_path = false }, eq]

type order_op = [
  | `R_less
  | `R_less_or_equal
  | `R_greater
  | `R_greater_or_equal
] [@@deriving show { with_path = false }, eq]

type equality_op = [
  | `R_equal
  | `R_not_equal
] [@@deriving show { with_path = false }, eq]

type relation_op = [
  | `R_logical_and
  | `R_logical_or
  | order_op
  | equality_op
] [@@deriving show { with_path = false }, eq]

type function_specifier = [
  | `inline
  | `_Noreturn
] [@@deriving show { with_path = false }, eq]

type storage_class_specifier = [
  | `extern
  | `static
  | `_Thread_local
  | `auto
  | `register
] [@@deriving show { with_path = false }, eq]

type ('exp, 'typ) alignment_specifier = [
  | `Align_as_expr of 'exp
  | `Align_as_type of 'typ
] [@@deriving show { with_path = false }, eq]

type 'exp attribute_specifier = [
  | `Gnu_Attribute of (string node * 'exp list option) list
  | `Gnu_Extension
  | `Gnu_Asm of 'exp list
] [@@deriving show { with_path = false }, eq]

type asm_qualifier = [
  | `volatile
  | `inline
  | `goto
] [@@deriving show { with_path = false }, eq]

type type_spec = [
  | `char
  | `short
  | `int
  | `long
  | `float
  | `double
  | `signed
  | `unsigned
  | `_Complex
] [@@deriving show { with_path = false }, eq]

type type_qualifier = [
  | `const
  | `restrict
  | `volatile
  | `_Atomic
] [@@deriving show { with_path = false }, eq]

type constant =
  | Cst_char of string
  | Cst_integer of string
  | Cst_decimal_float of string
  | Cst_hexadecimal_float of string
[@@deriving show { with_path = false }, eq]

type string_literal =
  | Str_literal of string
[@@deriving show { with_path = false }, eq]

type int_size = [`short | `default | `long | `long_long]
[@@deriving show { with_path = false }, eq]

type float_size = [`single | `double | `long_double]
[@@deriving show { with_path = false }, eq]

type signedness = [`signed | `unsigned]
[@@deriving show { with_path = false }, eq]

type line_directive = {
  ld_linenum: int;
  ld_filename: string;
  ld_flags: string list;
}
