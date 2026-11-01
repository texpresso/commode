(* Evaluation of integer constant expressions (C11 6.6).

   Integer values are represented as [int64], normalized to the width of
   their type: values of signed types are sign-extended, values of unsigned
   types narrower than 64 bits are zero-extended. *)

open Types

exception Not_constant of string

let not_constant msg = raise (Not_constant msg)

let normalize ty v =
  match ty.desc with
  | Bool -> if v = 0L then 0L else 1L
  | _ ->
    match Ty.arith_kind ty with
    | None -> v
    | Some k ->
      let bits = 8 * Ty.int_kind_size k in
      if bits = 64 then v
      else if Ty.int_kind_signed k then
        Int64.shift_right (Int64.shift_left v (64 - bits)) (64 - bits)
      else
        Int64.logand v (Int64.pred (Int64.shift_left 1L bits))

let round_float kind x =
  match kind with
  | Float -> Int32.float_of_bits (Int32.bits_of_float x)
  | Double | Ldouble -> x

(* Unsigned 64-bit integers to and from floats *)
let float_of_uint64 v =
  if v >= 0L then Int64.to_float v
  else
    (* split to keep the rounding right *)
    let half = Int64.shift_right_logical v 1 in
    let low = Int64.logand v 1L in
    2.0 *. Int64.to_float (Int64.logor half low)

let uint64_of_float f =
  if f < 9223372036854775808.0 then Int64.of_float f
  else Int64.add Int64.min_int (Int64.of_float (f -. 9223372036854775808.0))

let bool b = if b then 1L else 0L

let unsigned ty = not (Ty.is_signed ty) || Ty.is_pointer ty

let size_of ty =
  match Ty.size ty with
  | n -> Int64.of_int n
  | exception Ty.Incomplete -> not_constant "incomplete type"

let rec int (e : expr) : int64 =
  match e.e with
  | Const_int v | Enum_const (_, v) -> v
  | Const_float _ -> not_constant "floating constant"
  | Cast {arg; _} -> cast e.ty arg
  | Unop (op, arg) ->
    if Ty.is_real_float arg.ty then
      match op with
      | Lognot -> bool (float arg = 0.0)
      | _ -> not_constant "floating expression"
    else
      let v = int arg in
      normalize e.ty (match op with
          | Neg -> Int64.neg v
          | Plus -> v
          | Bitnot -> Int64.lognot v
          | Lognot -> bool (v = 0L))
  | Binop (Land, l, r) ->
    bool (truth l && truth r)
  | Binop (Lor, l, r) ->
    bool (truth l || truth r)
  | Binop ((Lt | Gt | Le | Ge | Eq | Ne) as op, l, r) ->
    let c =
      if Ty.is_real_float l.ty || Ty.is_real_float r.ty then
        compare (float l) (float r)
      else if unsigned l.ty then
        Int64.unsigned_compare (int l) (int r)
      else
        Int64.compare (int l) (int r)
    in
    bool (match op with
        | Lt -> c < 0 | Gt -> c > 0 | Le -> c <= 0 | Ge -> c >= 0
        | Eq -> c = 0 | Ne -> c <> 0
        | _ -> assert false)
  | Binop ((Add | Sub) as op, l, r) when Ty.is_pointer e.ty ->
    (* pointer arithmetic, used by the [offsetof] idiom *)
    let p, n = if Ty.is_pointer l.ty then l, r else r, l in
    let scale = match Ty.pointee p.ty with
      | Some {desc = Void; _} -> 1L
      | Some t -> size_of t
      | None -> assert false
    in
    let n = Int64.mul (int n) scale in
    if op = Add then Int64.add (int p) n else Int64.sub (int p) n
  | Binop (Sub, l, r) when Ty.is_pointer l.ty ->
    let scale = match Ty.pointee l.ty with
      | Some {desc = Void; _} -> 1L
      | Some t -> size_of t
      | None -> assert false
    in
    Int64.div (Int64.sub (int l) (int r)) scale
  | Binop (op, l, r) ->
    let a = int l and b = int r in
    let u = unsigned e.ty in
    let check_div () = if b = 0L then not_constant "division by zero" in
    normalize e.ty (match op with
        | Add -> Int64.add a b
        | Sub -> Int64.sub a b
        | Mul -> Int64.mul a b
        | Div -> check_div (); if u then Int64.unsigned_div a b else Int64.div a b
        | Mod -> check_div (); if u then Int64.unsigned_rem a b else Int64.rem a b
        | Band -> Int64.logand a b
        | Bor -> Int64.logor a b
        | Bxor -> Int64.logxor a b
        | Shl -> Int64.shift_left a (Int64.to_int b)
        | Shr ->
          if u then Int64.shift_right_logical a (Int64.to_int b)
          else Int64.shift_right a (Int64.to_int b)
        | Lt | Gt | Le | Ge | Eq | Ne | Land | Lor -> assert false)
  | Cond (c, t, f) ->
    if truth c then int t else int f
  | Addr lv -> address lv
  | Decay lv when Ty.is_array lv.ty -> address lv
  | Comma _ -> not_constant "comma operator"
  | Var v -> not_constant ("variable '" ^ v.v_name ^ "'")
  | Call _ -> not_constant "function call"
  | Assign _ | Incdec _ -> not_constant "assignment"
  | String _ | Decay _ | Member _ | Deref _ | Index _ | Sizeof_vla _
  | Compound_literal _ | Stmt_expr _ | Va_arg _ ->
    not_constant "expression"
  | Label_addr _ -> not_constant "label address"

and truth e =
  if Ty.is_real_float e.ty then float e <> 0.0 else int e <> 0L

and cast ty arg =
  match ty.desc with
  | Bool -> bool (truth arg)
  | _ when Ty.is_real_float arg.ty ->
    let f = float arg in
    let v = if Ty.is_signed ty then Int64.of_float f else uint64_of_float f in
    normalize ty v
  | _ -> normalize ty (int arg)

(* Address of an lvalue whose base is a constant pointer, e.g.
   [&((struct s * )0)->field]. *)
and address (lv : expr) =
  match lv.e with
  | Deref p -> int p
  | Member (base, m) -> Int64.add (address base) (Int64.of_int m.m_offset)
  | Index (a, i) ->
    let a, i = if Ty.is_pointer a.ty then a, i else i, a in
    let elt = match Ty.pointee a.ty with Some t -> t | None -> assert false in
    Int64.add (int a) (Int64.mul (int i) (size_of elt))
  | _ -> not_constant "address of an object"

and float (e : expr) : float =
  match e.ty.desc with
  | Real k ->
    round_float k (match e.e with
        | Const_float (f, _) -> f
        | Cast {arg; _} ->
          if Ty.is_real_float arg.ty then float arg
          else if unsigned arg.ty then float_of_uint64 (int arg)
          else Int64.to_float (int arg)
        | Unop (Neg, a) -> -. float a
        | Unop (Plus, a) -> float a
        | Binop (Add, l, r) -> float l +. float r
        | Binop (Sub, l, r) -> float l -. float r
        | Binop (Mul, l, r) -> float l *. float r
        | Binop (Div, l, r) -> float l /. float r
        | Cond (c, t, f) -> if truth c then float t else float f
        | _ -> not_constant "expression")
  | _ ->
    let v = int e in
    if unsigned e.ty then float_of_uint64 v else Int64.to_float v

let int_opt e =
  match int e with
  | v -> Some v
  | exception Not_constant _ -> None

let is_arith_constant e =
  match if Ty.is_real_float e.ty then ignore (float e) else ignore (int e) with
  | () -> true
  | exception Not_constant _ -> false
