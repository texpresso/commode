[@@@ocaml.warning "-30"]

type int_ty =
  | BOOL
  | CHAR
  | SHORT
  | INT
  | LONG
  | UCHAR
  | USHORT
  | UINT
  | ULONG

type float_ty =
  | SINGLE
  | DOUBLE
  | LDOUBLE

type struct_or_union =
  | Struct
  | Union

type ty_ =
  | TY_VOID
  | TY_NUM of int_ty
  | TY_FLOAT of float_ty
  | TY_ENUM
  | TY_PTR of ty
  | TY_FUNC of func_ty
  | TY_ARRAY of {
      base: ty;
      (* the length of the array or [None] for a "flexible array member" *)
      length: int option;
    }
  | TY_VLA of { base: ty; len: expr; }
  | TY_COMPOUND of {
      kind: struct_or_union;
      members: member list;
      is_flexible: bool;
      is_packed: bool;
    }

and ty = {
  desc: ty_;
  align: int;
  size: int;
  is_atomic: bool;
  origin: ty option;
}

and func_ty = {
  return: ty;
  params: ty list;
  is_variadic: bool;
}

and member = {
  ty: ty;
  name: string;
  index: int;
  align: int;
  offset: int;
  bitfield: bitfield option;
}

and bitfield = {
  bit_offset: int;
  bit_width: int;
}

and expr = {
  desc: expr_;
  ty: ty;
}

and bin_op =
  | BIN_ADD
  | BIN_SUB
  | BIN_MUL
  | BIN_DIV
  | BIN_MOD
  | BIN_BITAND
  | BIN_BITOR
  | BIN_BITXOR
  | BIN_LOGOR
  | BIN_LOGAND
  | BIN_SHL
  | BIN_SHR

and rel_op =
  | REL_EQ
  | REL_NE
  | REL_LT
  | REL_LE

and un_op =
  | UN_NEG
  | UN_BITNOT

and expr_ =
  | Integer of int64
  | Float of float
  | Bin_op of bin_op * expr * expr
  | Rel_op of rel_op * expr * expr
  | Un_op of un_op * expr
  | Cast of ty * expr
  | Assign of expr * expr
  | Symbol of symbol
  | Vla_ptr of symbol
  | Cond of { cond_: expr; then_: expr; else_: expr }
  | Comma of expr * expr
  | Member of expr * member
  | Addr of expr
  | Deref of expr
  | Stmt of stmt list * expr
  | Label_val
  | Cas of {addr: expr; old_: expr; new_: expr}
  | Exch of expr * expr
  | Call of expr * expr list

and stmt = {
  desc: stmt_;
}

and stmt_ =
  | St_return of expr
  | St_if of { cond_: expr; then_: stmt; else_: stmt }
  | St_for
  | St_do
  | St_switch
  | St_case
  | St_block of stmt list
  | St_goto
  | St_goto_expr
  | St_label
  | St_label_val
  | St_expr
  | St_vla_ptr
  | St_memzero
  | St_asm

and symbol = {
  name: string;
  ty: ty;
  desc: symbol_;
  align: int;
}

and symbol_ =
  | Sym_local of int
  | Sym_global of {
      is_tls: bool;
      value: global_value;
    }
  | Sym_function of {
      is_inline: bool;
      is_static: bool;
      params: symbol list;
      body: stmt option;
    }

and global_value =
  | Global_extern
  | Global_tentative
  | Global_initialized of {
      data: string;
      relocations: relocation list;
    }

and relocation = {
  offset: int;
  label: string;
  added: int;
}

module Ty = struct
  let mk ?origin ?(is_atomic=false) ~align ~size desc =
    { desc; align; size; is_atomic; origin }

  let void    = mk TY_VOID       ~align:1 ~size:1
  let bool    = mk (TY_NUM BOOL) ~align:1 ~size:1

  let char    = mk (TY_NUM CHAR)  ~align:1 ~size:1
  let short   = mk (TY_NUM SHORT) ~align:2 ~size:2
  let int     = mk (TY_NUM INT)   ~align:4 ~size:4
  let long    = mk (TY_NUM LONG)  ~align:8 ~size:8

  let uchar   = mk (TY_NUM UCHAR)  ~align:1 ~size:1
  let ushort  = mk (TY_NUM USHORT) ~align:2 ~size:2
  let uint    = mk (TY_NUM UINT)   ~align:4 ~size:4
  let ulong   = mk (TY_NUM ULONG)  ~align:8 ~size:8

  let float   = mk (TY_FLOAT SINGLE)  ~align:4 ~size:4
  let double  = mk (TY_FLOAT DOUBLE)  ~align:8 ~size:8
  let ldouble = mk (TY_FLOAT LDOUBLE) ~align:16 ~size:16

  let is_integer (ty : ty) = match ty.desc with
    | TY_NUM _ -> true
    | _ -> false

  let is_unsigned ty = match ty.desc with
    | TY_NUM (UCHAR | USHORT | UINT | ULONG) | TY_PTR _ -> true
    | _ -> false

  let is_float (ty : ty) = match ty.desc with
    | TY_FLOAT _ -> true
    | _ -> false

  let is_numeric ty = is_integer ty || is_float ty

  let pointer_to ty = mk ~size:8 ~align:8 (TY_PTR ty)

  let pointer_base (ty : ty) = match ty.desc with
    | TY_PTR base | TY_ARRAY {base; _} -> Some base
    | _ -> None

  let common_type ty1 ty2 =
    match ty1.desc, ty2.desc with
    | (TY_PTR base | TY_ARRAY {base; _}), _ ->
      pointer_to base
    | TY_FUNC _, _ ->
      pointer_to ty1
    | _, TY_FUNC _ ->
      pointer_to ty2
    | TY_FLOAT LDOUBLE, _ | _, TY_FLOAT LDOUBLE ->
      ldouble
    | TY_FLOAT DOUBLE, _ | _, TY_FLOAT DOUBLE ->
      double
    | TY_FLOAT SINGLE, _ | _, TY_FLOAT SINGLE ->
      float
    | _ ->
      let ty1 = if ty1.size < 4 then int else ty1 in
      let ty2 = if ty2.size < 4 then int else ty2 in
      if ty1.size < ty2.size then
        ty2
      else if ty1.size > ty2.size then
        ty1
      else if is_unsigned ty2 then
        ty2
      else
        ty1

  let rec is_same ty1 ty2 =
    ty1 == ty2 ||
    let rec repr ty = match ty.origin with
      | Some ty -> repr ty
      | None -> ty
    in
    let ty1 = repr ty1 in
    let ty2 = repr ty2 in
    ty1 == ty2 ||
    ty1.align = ty2.align &&
    ty1.size = ty2.size &&
    ty1.is_atomic = ty2.is_atomic &&
    match ty1.desc, ty2.desc with
    | TY_VOID, TY_VOID -> true
    | TY_NUM n1, TY_NUM n2 -> n1 = n2
    | TY_FLOAT t1, TY_FLOAT t2 -> t1 = t2
    | TY_ENUM, TY_ENUM -> true
    | TY_PTR t1, TY_PTR t2 -> is_same t1 t2
    | TY_FUNC f1, TY_FUNC f2 ->
      is_same f1.return f2.return &&
      List.equal is_same f1.params f2.params &&
      f1.is_variadic = f2.is_variadic
    | TY_ARRAY b1, TY_ARRAY b2 ->
      Option.is_none b1.length && Option.is_none b2.length &&
      is_same b1.base b2.base
    | ( TY_VLA _ | TY_VOID | TY_NUM _ | TY_FLOAT _ | TY_PTR _
      | TY_COMPOUND _ | TY_ENUM | TY_FUNC _ | TY_ARRAY _ ), _ ->
      false

  let func_type func_ty =
    mk ~align:1 ~size:1 (TY_FUNC func_ty)

  let array_of base len =
    mk (TY_ARRAY {base; length = Some len})
      ~align:base.align ~size:(base.size * len)

  let vla_of base len =
    mk (TY_VLA {base; len}) ~align:8 ~size:8

  let enum_type () =
    mk TY_ENUM ~align:4 ~size:4
end

module Expr = struct
  let cast ty (expr : expr) : expr =
    if Ty.is_same ty expr.ty
    then expr
    else {ty; desc = Cast (ty, expr)}

  let arith_conv (lhs : expr) (rhs : expr) =
    let ty = Ty.common_type lhs.ty rhs.ty in
    (cast ty lhs, cast ty rhs, ty)

  let mk desc =
    let mk ty desc = {ty; desc} in
    match desc with
    | Integer _ -> mk Ty.int desc

    | Float _ -> mk Ty.double desc

    | Bin_op ((BIN_LOGOR | BIN_LOGAND), _, _) ->
      mk Ty.int desc

    | Bin_op ((BIN_SHL | BIN_SHR), lhs, _) ->
      mk lhs.ty desc

    | Bin_op (op, lhs, rhs) ->
      let lhs, rhs, ty = arith_conv lhs rhs in
      mk ty (Bin_op (op, lhs, rhs))

    | Un_op (UN_NEG, arg) ->
      let ty = Ty.common_type Ty.int arg.ty in
      mk ty (Un_op (UN_NEG, cast ty arg))

    | Un_op (UN_BITNOT, arg) ->
      mk arg.ty desc

    | Assign (lhs, rhs) ->
      let desc = match lhs.ty.desc with
        | TY_ARRAY _ -> failwith "not an lvalue"
        | TY_COMPOUND _ -> desc
        | _ -> Assign (lhs, cast lhs.ty rhs)
      in
      mk lhs.ty desc

    | Rel_op (op, lhs, rhs) ->
      let lhs, rhs, _ty = arith_conv lhs rhs in
      mk Ty.int (Rel_op (op, lhs, rhs))

    | Symbol s ->
      mk s.ty (Symbol s)

    | Vla_ptr s ->
      mk s.ty (Vla_ptr s)

    | Cast (t, _) ->
      mk t desc

    | Cond { cond_; then_; else_ } ->
      let then_, else_, ty =
        match then_.ty.desc, else_.ty.desc with
        | TY_VOID, _ | _, TY_VOID ->
          (then_, else_, Ty.void)
        | _ -> arith_conv then_ else_
      in
      mk ty (Cond {cond_; then_; else_})

    | Comma (_, rhs) ->
      mk rhs.ty desc

    | Member (lhs, member) ->
      mk member.ty (Member (lhs, member))

    | Addr arg ->
      let ty = match arg.ty.desc with
        | TY_ARRAY t -> t.base
        | _ -> arg.ty
      in
      mk (Ty.pointer_to ty) (Addr arg)

    | Deref arg ->
      let ty = match Ty.pointer_base arg.ty with
        | None ->
          failwith "invalid pointer dereference"
        | Some {desc = TY_VOID; _} ->
          failwith "dereferencing a void pointer"
        | Some ty -> ty
      in
      mk ty (Deref arg)

    | Stmt (stmts, expr) ->
      mk expr.ty (Stmt (stmts, expr))

    | Label_val ->
      mk (Ty.pointer_to Ty.void) Label_val

    | Cas {addr; old_; new_ = _} ->
      begin match addr.ty.desc with
        | TY_PTR _ -> ()
        | _ -> failwith "pointer expected"
      end;
      begin match old_.ty.desc with
        | TY_PTR _ -> ()
        | _ -> failwith "pointer expected"
      end;
      mk Ty.bool desc

    | Exch (lhs, rhs) ->
      let ty = match lhs.ty.desc with
        | TY_PTR base -> base
        | _ -> failwith "pointer expected"
      in
      mk ty (Exch (lhs, rhs))

    | Call (func, args) ->
      let fty =
        match func.ty.desc with
        | TY_FUNC func_ty | TY_PTR {desc = TY_FUNC func_ty; _} -> func_ty
        | _ -> failwith "not a function type"
      in
      let promote_variadic (arg : expr) =
        match arg.ty.desc with
        | TY_FLOAT SINGLE -> cast Ty.double arg
        | _ -> arg
      in
      let rec promote = function
        | [], [] -> []
        | param :: params, arg :: args ->
          let arg = match param.desc with
            | TY_COMPOUND _ -> arg
            | _ -> cast param arg
          in
          arg :: promote (params, args)
        | [], args ->
          if not fty.is_variadic then
            failwith "too many arguments";
          List.map promote_variadic args
        | (_ :: _), _ ->
          failwith "too few arguments"
      in
      let args = promote (fty.params, args) in
      mk fty.return (Call (func, args))
end

type translation_unit = {
  mutable globals: symbol list;
}

type env = {
  mutable locals: symbol list;
  translation_unit: translation_unit;
}
