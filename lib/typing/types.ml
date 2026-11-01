(* Typed intermediate representation produced by the elaborator.

   Sizes and alignments depend on the target, see [Target.current]. *)

[@@@ocaml.warning "-30"]

type int_kind = Target.int_kind =
  | Char | Schar | Uchar
  | Short | Ushort
  | Int | Uint
  | Long | Ulong
  | Llong | Ullong

type float_kind = Target.float_kind =
  | Float
  | Double
  | Ldouble

(* Encoding prefix of a string literal *)
type string_kind =
  | Narrow   (* "" and u8"" *)
  | Wide     (* L"" *)
  | Utf16    (* u"" *)
  | Utf32    (* U"" *)

type struct_or_union =
  | Struct
  | Union

(* A GNU attribute as written between the parentheses of
   __attribute__((...)), e.g. "format(printf, 1, 2)". The arguments are not
   elaborated. *)
type attribute = string

type quals = {
  const: bool;
  volatile: bool;
  restrict: bool;
  atomic: bool;
}

type ty = {
  desc: ty_desc;
  quals: quals;
  (* typedef name this type was written with, and the qualifiers of the
     typedef itself; only used for printing *)
  alias: (string * quals) option;
}

and ty_desc =
  | Void
  | Bool
  | Int of int_kind
  | Real of float_kind
  | Complex of float_kind
  | Enum of enum_tag
  | Ptr of ty
  | Func of func_ty
  (* [None] for an incomplete array (or a flexible array member) *)
  | Array of ty * int option
  (* variable length array, [None] for [*] *)
  | Vla of ty * expr option
  | Compound of compound

and func_ty = {
  ret: ty;
  params: param list;
  (* [false] for an old-style declaration such as [int f()] *)
  proto: bool;
  variadic: bool;
}

and param = {
  pname: string option;
  pty: ty;
}

and enum_tag = {
  e_tag: string option;
  e_id: int;
  mutable e_consts: (string * int64) list option;
}

and compound = {
  c_kind: struct_or_union;
  c_tag: string option;
  c_id: int;
  mutable c_layout: layout option;
  (* GNU attributes of the definition *)
  mutable c_attrs: attribute list;
}

and layout = {
  members: member list;
  size: int;
  align: int;
}

and member = {
  m_name: string option;
  m_ty: ty;
  m_offset: int;
  m_bitfield: bitfield option;
  (* _Alignas as written *)
  m_align: int option;
  m_attrs: attribute list;
}

and bitfield = {
  bit_offset: int;
  bit_width: int;
}

and expr = {
  e: expr_desc;
  ty: ty;
}

and binop =
  | Add | Sub | Mul | Div | Mod
  | Shl | Shr
  | Band | Bor | Bxor
  | Lt | Gt | Le | Ge | Eq | Ne
  | Land | Lor

and unop =
  | Neg
  | Plus
  | Bitnot
  | Lognot

and incdec =
  | Pre_inc | Pre_dec | Post_inc | Post_dec

and expr_desc =
  | Const_int of int64
  (* the value, and for a long double constant its spelling in the
     source: the value is only a double *)
  | Const_float of float * string option
  | Enum_const of string * int64
  (* code units, excluding the terminating zero *)
  | String of string_kind * int list
  | Var of var
  | Unop of unop * expr
  | Binop of binop * expr * expr
  | Assign of binop option * expr * expr
  | Incdec of incdec * expr
  | Cast of { implicit: bool; arg: expr }
  (* array-to-pointer or function-to-pointer conversion *)
  | Decay of expr
  | Cond of expr * expr * expr
  | Comma of expr * expr
  | Member of expr * member
  | Addr of expr
  | Deref of expr
  | Index of expr * expr
  | Call of expr * expr list
  | Sizeof_vla of ty
  | Compound_literal of init
  | Stmt_expr of stmt list
  (* GNU extensions *)
  | Label_addr of string
  | Va_arg of expr

and init =
  | I_expr of expr
  | I_array of (int * init) list
  | I_struct of (member * init) list

and storage =
  | Auto
  | Register
  | Static
  | Extern

and var = {
  v_name: string;
  v_id: int;
  mutable v_ty: ty;
  v_storage: storage;
  v_global: bool;
  v_align: int option;
  mutable v_defined: bool;
}

(* Specifiers of a declaration that do not contribute to its type *)
and decl_spec = {
  inline: bool;
  noreturn: bool;
  thread_local: bool;
  (* _Alignas as written *)
  alignas: int option;
  (* attributes in the declaration specifiers *)
  attrs: attribute list;
  (* attributes following the declarator *)
  decl_attrs: attribute list;
  (* GNU asm label, string literals as written *)
  asm_label: string list option;
}

and decl =
  (* the storage class and type as written in this declaration *)
  | D_var of { var: var; storage: storage; spec: decl_spec; ty: ty; init: init option }
  | D_func of { var: var; storage: storage; spec: decl_spec; ty: ty;
                params: var list; body: stmt }
  | D_typedef of { name: string; ty: ty; attrs: attribute list }
  (* definition of a struct, union or enum *)
  | D_tag of ty
  (* forward declaration of a struct or union *)
  | D_tag_decl of ty
  | D_static_assert
  (* file-scope asm, string literals as written *)
  | D_asm of string list

and stmt =
  | S_skip
  | S_expr of expr
  | S_decl of decl list
  | S_block of stmt list
  | S_if of expr * stmt * stmt option
  | S_while of expr * stmt
  | S_do of stmt * expr
  | S_for of { init: stmt; cond: expr option; step: expr option; body: stmt }
  | S_switch of expr * stmt
  | S_case of expr * stmt
  | S_default of stmt
  | S_label of string * stmt
  | S_goto of string
  | S_break
  | S_continue
  | S_return of expr option
  | S_case_range of expr * expr * stmt
  | S_goto_computed of expr
  | S_asm of asm

(* String literals are kept as written *)
and asm = {
  a_qualifiers: string list;
  a_template: string list;
  a_outputs: asm_operand list option;
  a_inputs: asm_operand list option;
  a_clobbers: string list list option;
  a_labels: string list option;
}

and asm_operand = {
  a_name: string option;
  a_constraint: string list;
  a_expr: expr;
}

type program = decl list

let no_quals = { const = false; volatile = false; restrict = false; atomic = false }

let no_spec = { inline = false; noreturn = false; thread_local = false;
                alignas = None; attrs = []; decl_attrs = []; asm_label = None }

let union_quals q1 q2 = {
  const = q1.const || q2.const;
  volatile = q1.volatile || q2.volatile;
  restrict = q1.restrict || q2.restrict;
  atomic = q1.atomic || q2.atomic;
}

let quals_included q1 q2 =
  (not q1.const || q2.const) &&
  (not q1.volatile || q2.volatile) &&
  (not q1.restrict || q2.restrict) &&
  (not q1.atomic || q2.atomic)

let gensym = ref 0
let fresh_id () = incr gensym; !gensym

module Ty = struct
  let mk desc = { desc; quals = no_quals; alias = None }

  let void    = mk Void
  let bool    = mk Bool
  let char    = mk (Int Char)
  let schar   = mk (Int Schar)
  let uchar   = mk (Int Uchar)
  let short   = mk (Int Short)
  let ushort  = mk (Int Ushort)
  let int     = mk (Int Int)
  let uint    = mk (Int Uint)
  let long    = mk (Int Long)
  let ulong   = mk (Int Ulong)
  let llong   = mk (Int Llong)
  let ullong  = mk (Int Ullong)
  let float   = mk (Real Float)
  let double  = mk (Real Double)
  let ldouble = mk (Real Ldouble)

  let target () = !Target.current

  let size_t () = mk (Int (target ()).size_t)
  let ptrdiff_t () = mk (Int (target ()).ptrdiff_t)

  let string_elt_kind = function
    | Narrow -> Char
    | Wide -> (target ()).wchar_t
    | Utf16 -> (target ()).char16_t
    | Utf32 -> (target ()).char32_t

  let ptr ty = mk (Ptr ty)
  let unqual ty = if ty.quals = no_quals then ty else { ty with quals = no_quals }
  let qualify quals ty = { ty with quals = union_quals ty.quals quals }
  let with_const ty = { ty with quals = { ty.quals with const = true } }

  let int_kind_size k = (Target.int_kind_scalar (target ()) k).size
  let int_kind_align k = (Target.int_kind_scalar (target ()) k).align

  let int_kind_bits k = 8 * int_kind_size k

  let int_kind_signed = function
    | Char -> (target ()).char_signed
    | Schar | Short | Int | Long | Llong -> true
    | Uchar | Ushort | Uint | Ulong | Ullong -> false

  let int_kind_rank = function
    | Char | Schar | Uchar -> 1
    | Short | Ushort -> 2
    | Int | Uint -> 3
    | Long | Ulong -> 4
    | Llong | Ullong -> 5

  let to_unsigned = function
    | Char | Schar | Uchar -> Uchar
    | Short | Ushort -> Ushort
    | Int | Uint -> Uint
    | Long | Ulong -> Ulong
    | Llong | Ullong -> Ullong

  let float_size k = (Target.float_scalar (target ()) k).size
  let float_align k = (Target.float_scalar (target ()) k).align

  (* Enums are compatible with unsigned int unless they have a negative
     constant. *)
  let enum_kind e : int_kind =
    match e.e_consts with
    | Some consts when List.exists (fun (_, v) -> v < 0L) consts -> Int
    | _ -> Uint

  let is_void ty = match ty.desc with Void -> true | _ -> false

  let is_integer ty = match ty.desc with
    | Bool | Int _ | Enum _ -> true
    | _ -> false

  let is_real_float ty = match ty.desc with
    | Real _ -> true
    | _ -> false

  let is_arithmetic ty = match ty.desc with
    | Bool | Int _ | Enum _ | Real _ | Complex _ -> true
    | _ -> false

  let is_pointer ty = match ty.desc with
    | Ptr _ -> true
    | _ -> false

  let is_scalar ty = is_arithmetic ty || is_pointer ty

  let is_compound ty = match ty.desc with
    | Compound _ -> true
    | _ -> false

  let is_array ty = match ty.desc with
    | Array _ | Vla _ -> true
    | _ -> false

  let is_function ty = match ty.desc with
    | Func _ -> true
    | _ -> false

  let is_aggregate ty = is_array ty || is_compound ty

  let is_char_kind = function
    | Char | Schar | Uchar -> true
    | _ -> false

  let is_variably_modified ty =
    let rec loop ty = match ty.desc with
      | Vla _ -> true
      | Array (ty, _) | Ptr ty -> loop ty
      | _ -> false
    in
    loop ty

  (* Integer kind used for arithmetic on an integer type. *)
  let arith_kind ty = match ty.desc with
    | Bool -> Some Uchar
    | Int k -> Some k
    | Enum e -> Some (enum_kind e)
    | _ -> None

  let is_signed ty = match arith_kind ty with
    | Some k -> int_kind_signed k
    | None -> false

  let rec is_complete ty = match ty.desc with
    | Void | Func _ -> false
    | Array (_, None) -> false
    | Array (elt, Some _) -> is_complete elt
    | Compound c -> Option.is_some c.c_layout
    | Enum e -> Option.is_some e.e_consts
    | Bool | Int _ | Real _ | Complex _ | Ptr _ | Vla _ -> true

  exception Incomplete

  let rec size ty = match ty.desc with
    | Void -> 1
    | Bool -> 1
    | Int k -> int_kind_size k
    | Real k -> float_size k
    | Complex k -> 2 * float_size k
    | Enum _ -> int_kind_size Int
    | Ptr _ -> (target ()).pointer.size
    | Func _ -> 1
    | Array (_, None) -> raise Incomplete
    | Array (elt, Some n) -> n * size elt
    | Vla _ -> raise Incomplete
    | Compound {c_layout = Some l; _} -> l.size
    | Compound {c_layout = None; _} -> raise Incomplete

  let rec align ty = match ty.desc with
    | Void | Func _ -> 1
    | Bool -> 1
    | Int k -> int_kind_align k
    | Real k -> float_align k
    | Complex k -> float_align k
    | Enum _ -> int_kind_align Int
    | Ptr _ -> (target ()).pointer.align
    | Array (elt, _) | Vla (elt, _) -> align elt
    | Compound {c_layout = Some l; _} -> l.align
    | Compound {c_layout = None; _} -> raise Incomplete

  let pointee ty = match ty.desc with
    | Ptr t -> Some t
    | _ -> None

  let element ty = match ty.desc with
    | Array (t, _) | Vla (t, _) -> Some t
    | _ -> None

  let rec compatible t1 t2 =
    t1 == t2 ||
    t1.quals = t2.quals && compatible_unqual t1 t2

  and compatible_unqual t1 t2 =
    match t1.desc, t2.desc with
    | Void, Void | Bool, Bool -> true
    | Int k1, Int k2 -> k1 = k2
    | Real k1, Real k2 | Complex k1, Complex k2 -> k1 = k2
    | Enum e1, Enum e2 -> e1.e_id = e2.e_id
    | Enum e, Int k | Int k, Enum e -> enum_kind e = k
    | Ptr t1, Ptr t2 -> compatible t1 t2
    | Compound c1, Compound c2 -> c1.c_id = c2.c_id
    | (Array (e1, n1)), (Array (e2, n2)) ->
      compatible e1 e2 &&
      (match n1, n2 with
       | Some n1, Some n2 -> n1 = n2
       | _ -> true)
    | (Array (e1, _) | Vla (e1, _)), (Array (e2, _) | Vla (e2, _)) ->
      compatible e1 e2
    | Func f1, Func f2 ->
      compatible f1.ret f2.ret &&
      begin match f1.proto, f2.proto with
        | true, true ->
          f1.variadic = f2.variadic &&
          List.equal
            (fun p1 p2 -> compatible_unqual p1.pty p2.pty)
            f1.params f2.params
        | _ -> true
      end
    | ( Void | Bool | Int _ | Real _ | Complex _ | Enum _ | Ptr _
      | Compound _ | Array _ | Vla _ | Func _ ), _ -> false

  (* Composite type of two compatible types (C11 6.2.7p3) *)
  let rec composite t1 t2 =
    match t1.desc, t2.desc with
    | Array (e1, n1), Array (e2, n2) ->
      let n = match n1 with Some _ -> n1 | None -> n2 in
      { t1 with desc = Array (composite e1 e2, n) }
    | Ptr p1, Ptr p2 ->
      { t1 with desc = Ptr (composite p1 p2) }
    | Func f1, Func f2 ->
      let ret = composite f1.ret f2.ret in
      begin match f1.proto, f2.proto with
        | true, true ->
          let params = List.map2 (fun p1 p2 ->
              let pname = match p2.pname with Some _ -> p2.pname | None -> p1.pname in
              { pname; pty = composite p1.pty p2.pty })
              f1.params f2.params
          in
          { t1 with desc = Func { f1 with ret; params } }
        | true, false -> { t1 with desc = Func { f1 with ret } }
        | false, _ -> { t1 with desc = Func { f2 with ret } }
      end
    | _ -> t1
end

module Expr = struct
  let mk ty e = { e; ty }

  let int_const ty v = mk ty (Const_int v)

  let rec is_lvalue e =
    match e.e with
    | Var _ | Deref _ | Index _ | String _ | Compound_literal _ -> true
    | Member (e', _) -> is_lvalue e'
    | _ -> false

  let rec bitfield_of e =
    match e.e with
    | Member (_, m) -> m.m_bitfield
    | Comma (_, e) -> bitfield_of e
    | _ -> None
end
