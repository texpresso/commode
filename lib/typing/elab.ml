(* Elaboration of the parse tree ([Ast.Preast]) into the typed IR ([Types]).

   This resolves names and scopes, computes types and struct layouts,
   evaluates constant expressions, makes implicit conversions explicit and
   normalizes initializers. *)

open Utils
open Ast.Defs
open Types
module P = Ast.Preast

(* Diagnostics *)

exception Error of range * string

let error loc fmt = Format.kasprintf (fun msg -> raise (Error (loc, msg))) fmt

let had_errors = ref false

let report_error loc msg =
  had_errors := true;
  Format.eprintf "%s: error: %s\n%!" (gnu_range loc) msg

let warning loc fmt =
  Format.kasprintf (fun msg ->
      Format.eprintf "%s: warning: %s\n%!" (gnu_range loc) msg) fmt

(* Run [f], reporting errors and returning [default] on failure. *)
let recover default f =
  match f () with
  | x -> x
  | exception Error (loc, msg) -> report_error loc msg; default

let dummy_range = { startp = Lexing.dummy_pos; endp = Lexing.dummy_pos }

let show_ty t = "'" ^ Print.ty t ^ "'"

(* Environment *)

type ordinary =
  | O_var of var
  | O_typedef of ty
  | O_enum_const of string * int64

type scope = {
  ordinary: (string, ordinary) Hashtbl.t;
  tags: (string, ty) Hashtbl.t;
}

type switch_ctx = {
  sw_ty: ty;
  sw_cases: (int64, unit) Hashtbl.t;
  mutable sw_ranges: (int64 * int64) list;
  mutable sw_default: bool;
}

type func_ctx = {
  fn_ret: ty;
  fn_labels: (string, unit) Hashtbl.t;
  mutable fn_gotos: (string * range) list;
}

type specs = {
  base: ty;
  storage: storage option;
  align: int option;
  spec: decl_spec;
}

let new_scope () = { ordinary = Hashtbl.create 7; tags = Hashtbl.create 7 }

let scopes = ref [new_scope ()]
let current_func : func_ctx option ref = ref None
let current_switch : switch_ctx option ref = ref None
let in_loop = ref false

(* Tag definitions met while elaborating a declaration or a statement. They
   are emitted before it. *)
let pending_tags : decl list ref = ref []

let take_pending_tags () =
  let tags = List.rev !pending_tags in
  pending_tags := [];
  tags

let current_scope () = List.hd !scopes
let file_scope () = List.nth !scopes (List.length !scopes - 1)
let at_file_scope () = match !scopes with [_] -> true | _ -> false

let with_scope f =
  let saved = !scopes in
  scopes := new_scope () :: saved;
  Fun.protect ~finally:(fun () -> scopes := saved) f

let with_ref r v f =
  let saved = !r in
  r := v;
  Fun.protect ~finally:(fun () -> r := saved) f

let lookup_ordinary name =
  List.find_map (fun s -> Hashtbl.find_opt s.ordinary name) !scopes

let lookup_tag name =
  List.find_map (fun s -> Hashtbl.find_opt s.tags name) !scopes

let declare_ordinary loc name binding =
  let scope = current_scope () in
  begin match Hashtbl.find_opt scope.ordinary name, binding with
    | None, _ -> ()
    | Some (O_typedef t1), O_typedef t2 when Ty.compatible t1 t2 -> ()
    | Some (O_var v1), O_var v2 when v1 == v2 -> ()
    | Some _, _ -> error loc "redeclaration of '%s'" name
  end;
  Hashtbl.replace scope.ordinary name binding

let new_var ?(global=false) ?align ~storage name ty =
  { v_name = name; v_id = fresh_id (); v_ty = ty; v_storage = storage;
    v_global = global; v_align = align; v_defined = false }

(* Declare an identifier with linkage: it refers to the same object
   wherever it is declared. *)
let declare_linked loc name ty storage =
  let existing = match Hashtbl.find_opt (file_scope ()).ordinary name with
    | Some (O_var v) when v.v_global -> Some v
    | Some (O_var _ | O_typedef _ | O_enum_const _) ->
      error loc "'%s' redeclared as a different kind of symbol" name
    | None -> None
  in
  let v = match existing with
    | Some v ->
      if not (Ty.compatible v.v_ty ty) then
        error loc "conflicting types for '%s' (%s and %s)"
          name (show_ty v.v_ty) (show_ty ty);
      v.v_ty <- Ty.composite ty v.v_ty;
      v
    | None ->
      let v = new_var ~global:true ~storage name ty in
      Hashtbl.replace (file_scope ()).ordinary name (O_var v);
      v
  in
  if not (at_file_scope ()) then
    declare_ordinary loc name (O_var v);
  v

(* Types *)

let size_of loc t =
  match Ty.size t with
  | n -> n
  | exception Ty.Incomplete ->
    error loc "invalid use of incomplete type %s" (show_ty t)

let align_of loc t =
  match Ty.align t with
  | n -> n
  | exception Ty.Incomplete ->
    error loc "invalid use of incomplete type %s" (show_ty t)

let qualifier_of = function
  | `const -> { no_quals with const = true }
  | `volatile -> { no_quals with volatile = true }
  | `restrict -> { no_quals with restrict = true }
  | `_Atomic -> { no_quals with atomic = true }

let qualifiers (qs : P.type_qualifiers) =
  List.fold_left (fun q (x : _ Ast.Defs.node) -> union_quals q (qualifier_of x.t))
    no_quals qs

let check_restrict loc t =
  if t.quals.restrict && not (Ty.is_pointer t) then
    error loc "invalid use of 'restrict' on %s" (show_ty t)

let round_up n a = if a <= 1 then n else (n + a - 1) / a * a

(* Integer and floating types from a list of non-unique type specifiers *)
let arithmetic_type loc (specs : P.type_specifier_nonunique list) =
  let count s = List.length (List.filter (fun (x : P.type_specifier_nonunique) -> x.t = s) specs) in
  let chars = count Tsnu_char and shorts = count Tsnu_short
  and ints = count Tsnu_int and longs = count Tsnu_long
  and floats = count Tsnu_float and doubles = count Tsnu_double
  and signeds = count Tsnu_signed and unsigneds = count Tsnu_unsigned
  and complexes = count Tsnu__Complex in
  (* constants are evaluated on 64 bits *)
  if count Tsnu__int128 > 0 then error loc "'__int128' is not supported";
  let invalid () = error loc "invalid combination of type specifiers" in
  if signeds + unsigneds > 1 || chars > 1 || shorts > 1 || ints > 1
     || longs > 2 || floats > 1 || doubles > 1 || complexes > 1 then
    invalid ();
  let signed = unsigneds = 0 in
  let int_kind k = Ty.mk (Int (if signed then k else Ty.to_unsigned k)) in
  let float_kind k =
    if signeds + unsigneds + chars + shorts + ints > 0 then invalid ();
    Ty.mk (if complexes > 0 then Complex k else Real k)
  in
  if floats > 0 then
    (if doubles + longs > 0 then invalid (); float_kind Float)
  else if doubles > 0 then
    (if longs > 1 then invalid ();
     float_kind (if longs = 1 then Ldouble else Double))
  else if complexes > 0 then
    (warning loc "'_Complex' alone means '_Complex double'";
     float_kind (if longs = 1 then Ldouble else Double))
  else if chars > 0 then
    (if shorts + ints + longs > 0 then invalid ();
     Ty.mk (Int (if unsigneds > 0 then Uchar else if signeds > 0 then Schar else Char)))
  else if shorts > 0 then
    (if longs > 0 then invalid (); int_kind Short)
  else if longs = 2 then int_kind Llong
  else if longs = 1 then int_kind Long
  else int_kind Int

(* Members reachable by name in a struct or union, with the path through
   anonymous members. *)
let rec find_member name members =
  List.find_map (fun m ->
      match m.m_name, m.m_ty.desc with
      | Some n, _ when n = name -> Some [m]
      | None, Compound {c_layout = Some l; _} ->
        Option.map (fun path -> m :: path) (find_member name l.members)
      | _ -> None)
    members

(* GNU attributes are kept as written *)
let doc_to_string d =
  let b = Buffer.create 32 in
  PPrint.ToBuffer.pretty 1.0 max_int b d;
  Buffer.contents b

let attributes (a : P.expression Ast.Defs.attribute_specifier) =
  match a with
  | `Gnu_Attribute ls -> List.map (fun a -> doc_to_string (Ast.Pprinter.attribute a)) ls
  | `Gnu_Extension | `Gnu_Asm _ -> []

let asm_label (a : P.expression Ast.Defs.attribute_specifier) =
  match a with
  | `Gnu_Asm es ->
    Some (List.map (fun (e : P.expression) ->
        doc_to_string (Ast.Pprinter.assignment_expression e.t)) es)
  | `Gnu_Attribute _ | `Gnu_Extension -> None

let attribute_specifiers (attrs : P.attribute_specifiers) =
  List.concat_map (fun (a : _ Ast.Defs.node) -> attributes a.t) attrs

(* Attributes and asm label following a declarator *)
let rec declarator_attributes (d : P.declarator) =
  match d with
  | Declarator_identifier _ -> [], None
  | Declarator_pointer (_, d) | Declarator_array (d, _)
  | Declarator_function (d, _) | Declarator_other (d, _) ->
    declarator_attributes d
  | Declarator_attributes (d, attrs) ->
    let inner, label = declarator_attributes d in
    let label = List.fold_left (fun label (a : _ Ast.Defs.node) ->
        match asm_label a.t with Some l -> Some l | None -> label) label attrs in
    inner @ attribute_specifiers attrs, label

(* Struct and union layout. Offsets are tracked in bits. *)
let layout kind
    (fields : (string option * ty * int option * int option * attribute list * range) list) =
  let target = !Target.current in
  let align = ref 1 in
  let members = ref [] in
  let offset_bits = ref 0 in
  let size_bits = ref 0 in
  (* MSVC: size (in bits) of the storage unit of the previous bit-field and
     the bits still available in it, if the previous field is a non-zero
     width bit-field *)
  let ms_unit = ref None in
  let nfields = List.length fields in
  List.iteri (fun i (name, ty, width, alignas, attrs, floc) ->
      let add_member name ty offset bitfield =
        members := { m_name = name; m_ty = ty; m_offset = offset; m_bitfield = bitfield;
                     m_align = alignas; m_attrs = attrs }
                   :: !members
      in
      let is_last = i = nfields - 1 in
      let start = if kind = Union then 0 else !offset_bits in
      begin match width with
        | Some w ->
          let tsize = size_of floc ty * 8 and talign = align_of floc ty * 8 in
          if w > tsize then
            error floc "width of bit-field%s exceeds its type"
              (match name with Some n -> " '" ^ n ^ "'" | None -> "");
          begin match target.bitfields with
            | Bitfields_itanium {unnamed_bitfields_align} ->
              if name <> None || unnamed_bitfields_align then
                align := max !align (talign / 8);
              if w = 0 then
                offset_bits := round_up start talign
              else begin
                (* the bit-field must fit in a storage unit of its type,
                   starting at an offset aligned for its type *)
                let start =
                  if start + w > start / talign * talign + tsize
                  then round_up start talign
                  else start
                in
                let unit_offset = start / talign * talign in
                add_member name ty (unit_offset / 8)
                  (Some { bit_offset = start - unit_offset; bit_width = w });
                offset_bits := start + w
              end
            | Bitfields_ms ->
              begin match !ms_unit with
                | _ when w = 0 ->
                  (* only meaningful after a bit-field *)
                  if !ms_unit <> None then begin
                    ms_unit := None;
                    align := max !align (talign / 8);
                    if kind = Struct then offset_bits := round_up start talign
                  end
                | Some (unit_size, remaining)
                  when kind = Struct && unit_size = tsize && w <= remaining ->
                  let unit_offset = !offset_bits - unit_size in
                  add_member name ty (unit_offset / 8)
                    (Some { bit_offset = unit_size - remaining; bit_width = w });
                  ms_unit := Some (unit_size, remaining - w)
                | _ ->
                  let unit_offset = round_up start talign in
                  add_member name ty (unit_offset / 8)
                    (Some { bit_offset = 0; bit_width = w });
                  (* MSVC ignores the alignment of bit-fields in unions *)
                  if kind = Struct then align := max !align (talign / 8);
                  ms_unit := Some (tsize, tsize - w);
                  offset_bits := unit_offset + tsize
              end
          end
        | None ->
          ms_unit := None;
          let is_flexible = match ty.desc with Array (_, None) -> true | _ -> false in
          if is_flexible && not (is_last && kind = Struct && nfields > 1) then
            error floc "flexible array member not at end of struct";
          let a = match alignas with Some a -> a | None -> align_of floc ty in
          let start = round_up start (a * 8) in
          let size = if is_flexible then 0 else size_of floc ty in
          add_member name ty (start / 8) None;
          align := max !align a;
          offset_bits := start + size * 8
      end;
      size_bits := max !size_bits !offset_bits)
    fields;
  let size = round_up ((!size_bits + 7) / 8) !align in
  { members = List.rev !members; size; align = !align }

(* Constant expressions and conversions *)

let const_int loc what e =
  if not (Ty.is_integer e.ty) then
    error loc "%s is not an integer" what;
  match Const.int e with
  | v -> v
  | exception Const.Not_constant reason ->
    error loc "%s is not an integer constant expression (%s)" what reason

let rec is_null_pointer_constant e =
  (Ty.is_integer e.ty && Const.int_opt e = Some 0L) ||
  match e.e, e.ty.desc with
  | Cast {arg; implicit = false}, Ptr {desc = Void; quals; _} when quals = no_quals ->
    is_null_pointer_constant arg
  | _ -> false

let mk = Expr.mk

let cast ty e =
  if Ty.compatible (Ty.unqual ty) (Ty.unqual e.ty)
  then { e with ty }
  else mk ty (Cast {implicit = true; arg = e})

(* Lvalue conversion, array and function decay *)
let decay e =
  match e.ty.desc with
  | Array (elt, _) | Vla (elt, _) -> mk (Ty.ptr elt) (Decay e)
  | Func _ -> mk (Ty.ptr e.ty) (Decay e)
  | _ -> if e.ty.quals = no_quals then e else { e with ty = Ty.unqual e.ty }

let promote e =
  match Expr.bitfield_of e with
  | Some bf when bf.bit_width < Ty.int_kind_bits Int && Ty.is_integer e.ty ->
    cast Ty.int e
  | Some bf when bf.bit_width = Ty.int_kind_bits Int && Ty.is_integer e.ty ->
    cast (if Ty.is_signed e.ty then Ty.int else Ty.uint) e
  | _ ->
    match e.ty.desc with
    | Bool | Int (Char | Schar | Uchar | Short | Ushort) -> cast Ty.int e
    | Enum en -> cast (Ty.mk (Int (Ty.enum_kind en))) e
    | _ -> e

let float_rank = function Float -> 0 | Double -> 1 | Ldouble -> 2

let common_type t1 t2 =
  let float_kind t = match t.desc with
    | Real k | Complex k -> Some k
    | _ -> None
  in
  let is_complex t = match t.desc with Complex _ -> true | _ -> false in
  match float_kind t1, float_kind t2 with
  | Some _, _ | _, Some _ ->
    let k = match float_kind t1, float_kind t2 with
      | Some k1, Some k2 -> if float_rank k1 >= float_rank k2 then k1 else k2
      | Some k, None | None, Some k -> k
      | None, None -> assert false
    in
    Ty.mk (if is_complex t1 || is_complex t2 then Complex k else Real k)
  | None, None ->
    let k1 = Option.get (Ty.arith_kind t1) and k2 = Option.get (Ty.arith_kind t2) in
    let s1 = Ty.int_kind_signed k1 and s2 = Ty.int_kind_signed k2 in
    let r1 = Ty.int_kind_rank k1 and r2 = Ty.int_kind_rank k2 in
    let k =
      if k1 = k2 then k1
      else if s1 = s2 then (if r1 >= r2 then k1 else k2)
      else
        let u, s = if s1 then k2, k1 else k1, k2 in
        if Ty.int_kind_rank u >= Ty.int_kind_rank s then u
        else if Ty.int_kind_size s > Ty.int_kind_size u then s
        else Ty.to_unsigned s
    in
    Ty.mk (Int k)

(* Usual arithmetic conversions *)
let arith_conv l r =
  let l = promote l and r = promote r in
  let t = common_type l.ty r.ty in
  cast t l, cast t r, t

let default_argument_promotion e =
  match e.ty.desc with
  | Real Float -> cast Ty.double e
  | _ -> promote e

(* Conversion as if by assignment (C11 6.5.16.1) *)
let assign_conv loc ~what target e =
  let target' = Ty.unqual target in
  match target'.desc, e.ty.desc with
  | _ when Ty.is_arithmetic target' && Ty.is_arithmetic e.ty -> cast target' e
  | Bool, Ptr _ -> cast target' e
  | Compound c1, Compound c2 when c1.c_id = c2.c_id -> e
  | Ptr _, _ when is_null_pointer_constant e -> cast target' e
  | Ptr p1, Ptr p2 ->
    let void_or_obj t = Ty.is_void t || not (Ty.is_function t) in
    if not (Ty.compatible_unqual p1 p2
            || (Ty.is_void p1 && void_or_obj p2)
            || (Ty.is_void p2 && void_or_obj p1)) then
      warning loc "incompatible pointer types %s %s from %s"
        what (show_ty target') (show_ty e.ty)
    else if not (quals_included p2.quals p1.quals) then
      warning loc "%s discards qualifiers from pointer target type" what;
    cast target' e
  | Ptr _, _ when Ty.is_integer e.ty ->
    warning loc "%s makes pointer from integer without a cast" what;
    cast target' e
  | _, Ptr _ when Ty.is_integer target' ->
    warning loc "%s makes integer from pointer without a cast" what;
    cast target' e
  | _ ->
    error loc "incompatible types %s %s from %s"
      what (show_ty target') (show_ty e.ty)

let check_scalar loc what e =
  if not (Ty.is_scalar e.ty) then
    error loc "%s has type %s where a scalar is required" what (show_ty e.ty)

let check_modifiable loc e =
  if not (Expr.is_lvalue e) then
    error loc "expression is not assignable";
  if Ty.is_array e.ty then
    error loc "assignment to expression with array type %s" (show_ty e.ty);
  if e.ty.quals.const then
    error loc "assignment of read-only location";
  if not (Ty.is_complete e.ty) then
    error loc "assignment to an object of incomplete type %s" (show_ty e.ty);
  match e.ty.desc with
  | Compound {c_layout = Some l; _}
    when List.exists (fun m -> m.m_ty.quals.const) l.members ->
    error loc "assignment of read-only members"
  | _ -> ()

let pointer_arith_check loc ptr =
  match Ty.pointee ptr.ty with
  | Some {desc = Void; _} -> ()
  | Some t when Ty.is_function t ->
    error loc "pointer arithmetic on a function pointer"
  | Some t when Ty.is_complete t || Ty.is_array t -> ()
  | Some t -> error loc "arithmetic on pointer to incomplete type %s" (show_ty t)
  | None -> assert false

(* Typing of binary operators, operands are rvalues *)
let binary loc (op : [Ast.Defs.binary_op | Ast.Defs.relation_op]) l r =
  let invalid () =
    error loc "invalid operands to binary operator (%s and %s)"
      (show_ty l.ty) (show_ty r.ty)
  in
  let arith op =
    if not (Ty.is_arithmetic l.ty && Ty.is_arithmetic r.ty) then invalid ();
    let l, r, t = arith_conv l r in
    mk t (Binop (op, l, r))
  in
  let integer op =
    if not (Ty.is_integer l.ty && Ty.is_integer r.ty) then invalid ();
    let l, r, t = arith_conv l r in
    mk t (Binop (op, l, r))
  in
  let compare op ~equality =
    match l.ty.desc, r.ty.desc with
    | _ when Ty.is_arithmetic l.ty && Ty.is_arithmetic r.ty ->
      let l, r, _ = arith_conv l r in
      mk Ty.int (Binop (op, l, r))
    | Ptr p1, Ptr p2 ->
      if not (Ty.compatible_unqual p1 p2
              || (equality && (Ty.is_void p1 || Ty.is_void p2))) then
        warning loc "comparison of distinct pointer types (%s and %s)"
          (show_ty l.ty) (show_ty r.ty);
      mk Ty.int (Binop (op, l, r))
    | Ptr _, _ when Ty.is_integer r.ty ->
      if not (equality && is_null_pointer_constant r) then
        warning loc "comparison between pointer and integer";
      mk Ty.int (Binop (op, l, cast l.ty r))
    | _, Ptr _ when Ty.is_integer l.ty ->
      if not (equality && is_null_pointer_constant l) then
        warning loc "comparison between pointer and integer";
      mk Ty.int (Binop (op, cast r.ty l, r))
    | _ -> invalid ()
  in
  match op with
  | `B_multiply -> arith Mul
  | `B_divise -> arith Div
  | `B_modulus -> integer Mod
  | `B_bitwise_and -> integer Band
  | `B_bitwise_or -> integer Bor
  | `B_bitwise_xor -> integer Bxor
  | `B_shift_left | `B_shift_right as op ->
    if not (Ty.is_integer l.ty && Ty.is_integer r.ty) then invalid ();
    let l = promote l and r = promote r in
    mk l.ty (Binop ((if op = `B_shift_left then Shl else Shr), l, r))
  | `B_add ->
    begin match l.ty.desc, r.ty.desc with
      | Ptr _, _ when Ty.is_integer r.ty ->
        pointer_arith_check loc l; mk l.ty (Binop (Add, l, promote r))
      | _, Ptr _ when Ty.is_integer l.ty ->
        pointer_arith_check loc r; mk r.ty (Binop (Add, promote l, r))
      | _ -> arith Add
    end
  | `B_subtract ->
    begin match l.ty.desc, r.ty.desc with
      | Ptr _, _ when Ty.is_integer r.ty ->
        pointer_arith_check loc l; mk l.ty (Binop (Sub, l, promote r))
      | Ptr p1, Ptr p2 ->
        if not (Ty.compatible_unqual p1 p2) then invalid ();
        pointer_arith_check loc l;
        mk (Ty.ptrdiff_t ()) (Binop (Sub, l, r))
      | _ -> arith Sub
    end
  | `R_less -> compare Lt ~equality:false
  | `R_greater -> compare Gt ~equality:false
  | `R_less_or_equal -> compare Le ~equality:false
  | `R_greater_or_equal -> compare Ge ~equality:false
  | `R_equal -> compare Eq ~equality:true
  | `R_not_equal -> compare Ne ~equality:true
  | `R_logical_and | `R_logical_or as op ->
    check_scalar loc "operand" l;
    check_scalar loc "operand" r;
    mk Ty.int (Binop ((if op = `R_logical_and then Land else Lor), l, r))

(* Literals *)

let integer_constant loc s =
  let len = String.length s in
  let rec suffix_start i =
    if i > 0 && String.contains "uUlL" s.[i - 1] then suffix_start (i - 1) else i
  in
  let k = suffix_start len in
  let digits = String.sub s 0 k and suffix = String.lowercase_ascii (String.sub s k (len - k)) in
  let is_decimal = not (String.length digits > 1 && digits.[0] = '0') in
  let ocaml_repr =
    if not is_decimal && (digits.[1] = 'x' || digits.[1] = 'X') then digits
    else if not is_decimal then "0o" ^ String.sub digits 1 (String.length digits - 1)
    else "0u" ^ digits
  in
  let v = match Int64.of_string ocaml_repr with
    | v -> v
    | exception Failure _ -> error loc "integer constant is too large"
  in
  let candidates : int_kind list = match suffix, is_decimal with
    | "", true -> [Int; Long; Llong]
    | "", false -> [Int; Uint; Long; Ulong; Llong; Ullong]
    | ("u"), _ -> [Uint; Ulong; Ullong]
    | ("l"), true -> [Long; Llong]
    | ("l"), false -> [Long; Ulong; Llong; Ullong]
    | ("ul" | "lu"), _ -> [Ulong; Ullong]
    | ("ll"), true -> [Llong]
    | ("ll"), false -> [Llong; Ullong]
    | ("ull" | "llu"), _ -> [Ullong]
    | _ -> error loc "invalid suffix on integer constant"
  in
  let fits k =
    let bits = Ty.int_kind_bits k - (if Ty.int_kind_signed k then 1 else 0) in
    bits >= 64 || Int64.unsigned_compare v (Int64.pred (Int64.shift_left 1L bits)) <= 0
  in
  let kind = match List.find_opt fits candidates with
    | Some k -> k
    | None ->
      warning loc "integer constant is so large that it is unsigned";
      Ullong
  in
  Expr.int_const (Ty.mk (Int kind)) v

let float_constant s =
  let len = String.length s in
  let kind, body = match s.[len - 1] with
    | 'f' | 'F' -> Float, String.sub s 0 (len - 1)
    | 'l' | 'L' -> Ldouble, String.sub s 0 (len - 1)
    | _ -> Double, s
  in
  mk (Ty.mk (Real kind)) (Const_float (Const.round_float kind (float_of_string body),
                                       if kind = Ldouble then Some s else None))

let encode_utf8 buf c =
  let add i = Buffer.add_char buf (Char.chr i) in
  if c < 0x80 then add c
  else if c < 0x800 then (add (0xC0 lor (c lsr 6)); add (0x80 lor (c land 0x3F)))
  else if c < 0x10000 then
    (add (0xE0 lor (c lsr 12)); add (0x80 lor ((c lsr 6) land 0x3F));
     add (0x80 lor (c land 0x3F)))
  else
    (add (0xF0 lor (c lsr 18)); add (0x80 lor ((c lsr 12) land 0x3F));
     add (0x80 lor ((c lsr 6) land 0x3F)); add (0x80 lor (c land 0x3F)))

(* Decode the body of a character or string literal into code units *)
let decode_literal loc ~wide body =
  let units = ref [] in
  let push u = units := u :: !units in
  let push_code_point c =
    if wide then push c
    else begin
      let buf = Buffer.create 4 in
      encode_utf8 buf c;
      String.iter (fun ch -> push (Char.code ch)) (Buffer.contents buf)
    end
  in
  let len = String.length body in
  let is_hex c = match c with '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false in
  let rec scan_while p i = if i < len && p body.[i] then scan_while p (i + 1) else i in
  let i = ref 0 in
  while !i < len do
    let c = body.[!i] in
    if c = '\\' then begin
      if !i + 1 >= len then error loc "invalid escape sequence";
      let e = body.[!i + 1] in
      i := !i + 2;
      match e with
      | 'n' -> push 10 | 't' -> push 9 | 'r' -> push 13 | 'a' -> push 7
      | 'b' -> push 8 | 'f' -> push 12 | 'v' -> push 11 | 'e' | 'E' -> push 27
      | '\\' | '\'' | '"' | '?' -> push (Char.code e)
      | '0'..'7' ->
        let start = !i - 1 in
        let stop = min (scan_while (function '0'..'7' -> true | _ -> false) start) (start + 3) in
        push (int_of_string ("0o" ^ String.sub body start (stop - start)));
        i := stop
      | 'x' ->
        let stop = scan_while is_hex !i in
        if stop = !i then error loc "\\x used with no following hex digits";
        let v = int_of_string ("0x" ^ String.sub body !i (stop - !i)) in
        push (if wide then v else v land 0xFF);
        i := stop
      | 'u' | 'U' ->
        let n = if e = 'u' then 4 else 8 in
        if !i + n > len then error loc "incomplete universal character name";
        push_code_point (int_of_string ("0x" ^ String.sub body !i n));
        i := !i + n
      | _ ->
        warning loc "unknown escape sequence '\\%c'" e;
        push (Char.code e)
    end else if wide && Char.code c >= 0x80 then begin
      (* decode UTF-8 *)
      let b = Char.code c in
      let n, init =
        if b land 0xE0 = 0xC0 then 1, b land 0x1F
        else if b land 0xF0 = 0xE0 then 2, b land 0x0F
        else 3, b land 0x07
      in
      let v = ref init in
      for j = 1 to n do
        if !i + j < len then
          v := (!v lsl 6) lor (Char.code body.[!i + j] land 0x3F)
      done;
      push !v;
      i := !i + n + 1
    end else begin
      push (Char.code c);
      incr i
    end
  done;
  List.rev !units

(* Split a literal into its prefix and its body, without the quotes *)
let split_literal s quote =
  let start = String.index s quote in
  String.sub s 0 start, String.sub s (start + 1) (String.length s - start - 2)

let string_kind loc = function
  | "" | "u8" -> Narrow
  | "L" -> Wide
  | "u" -> Utf16
  | "U" -> Utf32
  | _ -> error loc "invalid literal prefix"

(* Code points to code units: UTF-16 surrogate pairs for 16-bit units,
   truncation to the width of the unit otherwise *)
let encode_units kind code_points =
  let bits = Ty.int_kind_bits (Ty.string_elt_kind kind) in
  if kind <> Narrow && bits = 16 then
    List.concat_map (fun c ->
        if c >= 0x10000 && c <= 0x10FFFF then
          let c = c - 0x10000 in
          [0xD800 lor (c lsr 10); 0xDC00 lor (c land 0x3FF)]
        else [c land 0xFFFF])
      code_points
  else if bits >= 63 then code_points
  else List.map (fun c -> c land ((1 lsl bits) - 1)) code_points

let char_constant loc s =
  let prefix, body = split_literal s '\'' in
  let skind = string_kind loc prefix in
  let kind : int_kind = if skind = Narrow then Int else Ty.string_elt_kind skind in
  let units = encode_units skind (decode_literal loc ~wide:(prefix <> "") body) in
  let ty = Ty.mk (Int kind) in
  let v = match units, prefix with
    | [], _ -> error loc "empty character constant"
    | [c], "" -> Const.normalize Ty.char (Int64.of_int c)
    | cs, "" ->
      warning loc "multi-character character constant";
      Const.normalize Ty.int
        (List.fold_left (fun acc c -> Int64.logor (Int64.shift_left acc 8) (Int64.of_int c)) 0L cs)
    | c :: rest, _ ->
      if rest <> [] then warning loc "character constant too long for its type";
      Const.normalize ty (Int64.of_int c)
  in
  Expr.int_const ty v

let string_literal (lits : Ast.Defs.string_literal Ast.Defs.node list) =
  let parts = List.map (fun (lit : _ Ast.Defs.node) ->
      let Ast.Defs.Str_literal s = lit.t in
      let prefix, body = split_literal s '"' in
      lit.p, prefix, body)
      lits
  in
  let prefix = List.fold_left (fun acc (loc, p, _) ->
      match acc, p with
      | _, ("" | "u8") -> acc
      | "", p -> p
      | acc, p when acc = p -> acc
      | _ -> error loc "unsupported non-standard concatenation of string literals")
      "" parts
  in
  let kind = string_kind dummy_range prefix in
  let units = List.concat_map (fun (loc, _, body) ->
      encode_units kind (decode_literal loc ~wide:(prefix <> "") body)) parts in
  let elt = Ty.mk (Int (Ty.string_elt_kind kind)) in
  mk (Ty.mk (Array (elt, Some (List.length units + 1)))) (String (kind, units))

(* Initializers

   An object being initialized is represented as a tree of slots, which
   makes designators and brace elision easy to handle: the current position
   is a path in that tree. *)

type slot = {
  sty: ty;
  mutable sv: sval;
}

and sval =
  | Empty
  | Value of expr
  | Agg of (int, slot) Hashtbl.t

(* Sub-objects that can be initialized: unnamed bit-fields are skipped *)
let init_members c =
  match c.c_layout with
  | None -> [||]
  | Some l ->
    Array.of_list (List.filter (fun m ->
        not (m.m_name = None && m.m_bitfield <> None)) l.members)

let is_union t = match t.desc with Compound {c_kind = Union; _} -> true | _ -> false

let child_type loc t i =
  match t.desc with
  | Array (elt, _) -> elt
  | Compound c -> (init_members c).(i).m_ty
  | Vla _ -> error loc "variable-sized object may not be initialized"
  | _ -> assert false

let valid_index t i =
  match t.desc with
  | Array (_, Some n) -> i < n
  | Array (_, None) -> true
  | Compound c -> i < Array.length (init_members c)
  | _ -> false

let child loc slot i =
  let tbl = match slot.sv with
    | Agg tbl -> tbl
    | Empty | Value _ ->
      let tbl = Hashtbl.create 7 in
      slot.sv <- Agg tbl;
      tbl
  in
  match Hashtbl.find_opt tbl i with
  | Some s -> s
  | None ->
    if is_union slot.sty then Hashtbl.reset tbl;
    let s = { sty = child_type loc slot.sty i; sv = Empty } in
    Hashtbl.replace tbl i s;
    s

let is_char_array t =
  match t.desc with
  | Array ({desc = Int k; _}, _) -> Some k
  | _ -> None

(* Can [e] initialize an aggregate of type [t] directly? *)
let direct_init t e =
  match t.desc, e.ty.desc, e.e with
  | Compound c1, Compound c2, _ -> c1.c_id = c2.c_id
  | Array _, _, String (sk, _) ->
    let k = Ty.string_elt_kind sk in
    begin match is_char_array t with
      | Some k' -> Ty.int_kind_size k = Ty.int_kind_size k'
                   && (Ty.is_char_kind k = Ty.is_char_kind k')
      | None -> false
    end
  | _ -> false

let assign_slot loc slot e =
  if Ty.is_aggregate slot.sty then
    begin match slot.sty.desc, e.e with
      | Array (_, Some n), String (_, units) when List.length units > n ->
        warning loc "initializer-string for array is too long"
      | _ -> ()
    end
  else
    ignore (Ty.size slot.sty);
  let e = if Ty.is_aggregate slot.sty then e
    else assign_conv loc ~what:"initializing" slot.sty (decay e) in
  slot.sv <- Value e

let rec finalize slot =
  match slot.sv with
  | Empty -> I_struct []
  | Value e -> I_expr e
  | Agg tbl ->
    let items = List.sort compare (List.of_seq (Hashtbl.to_seq_keys tbl)) in
    match slot.sty.desc with
    | Compound c ->
      let ms = init_members c in
      I_struct (List.map (fun i -> ms.(i), finalize (Hashtbl.find tbl i)) items)
    | _ ->
      I_array (List.map (fun i -> i, finalize (Hashtbl.find tbl i)) items)

(* Length of an array of unknown size, once initialized *)
let initialized_length slot =
  match slot.sv with
  | Empty -> 0
  | Value {e = String (_, units); _} -> List.length units + 1
  | Value _ -> 0
  | Agg tbl -> Hashtbl.fold (fun i _ acc -> max acc (i + 1)) tbl 0

(* Expressions *)

let rec expr (e : P.expression) : Types.expr =
  let loc = e.p in
  match e.t with
  | Expression_var id -> variable id
  | Expression_constant {t = Cst_integer s; p} -> integer_constant p s
  | Expression_constant {t = (Cst_decimal_float s | Cst_hexadecimal_float s); _} ->
    float_constant s
  | Expression_constant {t = Cst_char s; p} -> char_constant p s
  | Expression_string lits -> string_literal lits
  | Expression_generic_selection (ctrl, assocs) ->
    let t = Ty.unqual (rvalue ctrl).ty in
    let selected = List.find_map (fun (a : P.generic_association) ->
        match a.t with
        | Generic_association_type (tn, e) ->
          if Ty.compatible t (type_name tn) then Some e else None
        | Generic_association_default _ -> None)
        assocs
    in
    let selected = match selected with
      | Some e -> e
      | None ->
        match List.find_map (fun (a : P.generic_association) ->
            match a.t with
            | Generic_association_default (_, e) -> Some e
            | Generic_association_type _ -> None) assocs
        with
        | Some e -> e
        | None ->
          error loc "'_Generic' selector of type %s is not compatible with any association"
            (show_ty t)
    in
    expr selected
  | Expression_index (a, i) ->
    let a = rvalue a in
    let i = rvalue i in
    let elt = match a.ty.desc, i.ty.desc with
      | Ptr t, _ when Ty.is_integer i.ty -> t
      | _, Ptr t when Ty.is_integer a.ty -> t
      | _ -> error loc "subscripted value is neither array nor pointer"
    in
    if not (Ty.is_complete elt || Ty.is_array elt) then
      error loc "subscript of pointer to incomplete type %s" (show_ty elt);
    let a = if Ty.is_integer a.ty then promote a else a in
    let i = if Ty.is_integer i.ty then promote i else i in
    mk elt (Index (a, i))
  | Expression_call (f, args) -> call loc f args
  | Expression_dot (base, field) -> member loc (expr base) field
  | Expression_arrow (base, field) ->
    let p = rvalue base in
    begin match p.ty.desc with
      | Ptr t -> member loc (mk t (Deref p)) field
      | _ -> error loc "invalid type argument of '->' (have %s)" (show_ty p.ty)
    end
  | Expression_unary_op (op, arg) -> unary loc op.t arg
  | Expression_binary_op (op, l, r) ->
    let l = rvalue l in
    let r = rvalue r in
    binary loc op.t l r
  | Expression_conditional {cond; then_; else_} ->
    let c = rvalue cond in
    let t = rvalue then_ in
    let f = rvalue else_ in
    conditional loc c t f
  | Expression_cast (tn, arg) ->
    let t = type_name tn in
    let arg = rvalue arg in
    let ok = match t.desc, arg.ty.desc with
      | Void, _ -> true
      | _, (Real _ | Complex _) when Ty.is_pointer t -> false
      | (Real _ | Complex _), Ptr _ -> false
      | _ -> Ty.is_scalar t && Ty.is_scalar arg.ty
    in
    if not ok then
      error loc "invalid cast from %s to %s" (show_ty arg.ty) (show_ty t);
    mk t (Cast {implicit = false; arg})
  | Expression_initializer (tn, items) ->
    let t = type_name tn in
    if Ty.is_variably_modified t then
      error loc "compound literal has variable size";
    let t, init = initializer_ t {p = loc; t = Init_list items} in
    mk t (Compound_literal init)
  | Expression_comma (l, r) ->
    let l = decay (expr l) in
    let r = rvalue r in
    mk r.ty (Comma (l, r))
  | Expression_assignment (lhs, op, rhs) ->
    let lhs' = expr lhs in
    check_modifiable lhs.p lhs';
    let rhs' = rvalue rhs in
    begin match op.t with
      | None ->
        let rhs' = assign_conv loc ~what:"assigning to" lhs'.ty rhs' in
        mk (Ty.unqual lhs'.ty) (Assign (None, lhs', rhs'))
      | Some bop ->
        let result = binary loc (bop :> [Ast.Defs.binary_op | Ast.Defs.relation_op])
            (decay lhs') rhs' in
        ignore (assign_conv loc ~what:"assigning to" lhs'.ty result);
        let op = match result.e with
          | Binop (op, _, _) -> op
          | _ -> assert false
        in
        mk (Ty.unqual lhs'.ty) (Assign (Some op, lhs', rhs'))
    end
  | Expression_sizeof_expr arg ->
    let arg = expr arg in
    if Expr.bitfield_of arg <> None then
      error loc "'sizeof' applied to a bit-field";
    sizeof loc arg.ty
  | Expression_sizeof_type tn -> sizeof loc (type_name tn)
  | Expression_alignof_type tn ->
    let t = type_name tn in
    if Ty.is_function t then error loc "'_Alignof' applied to a function type";
    Expr.int_const (Ty.size_t ()) (Int64.of_int (align_of loc t))
  | Expression_statement_extension body ->
    begin match body.t with
      | Statement_compound items ->
        if Option.is_none !current_func then
          error loc "statement expression outside of a function";
        with_scope @@ fun () ->
        let stmts = block_items items in
        let rec last = function
          | [] -> Ty.void
          | [S_expr e] -> e.ty
          | _ :: rest -> last rest
        in
        mk (last stmts) (Stmt_expr stmts)
      | _ -> error loc "statement expression must be a compound statement"
    end
  | Expression_label_address l ->
    begin match !current_func with
      | Some fn -> fn.fn_gotos <- (l.t, l.p) :: fn.fn_gotos
      | None -> error loc "label address outside of a function"
    end;
    mk (Ty.ptr Ty.void) (Label_addr l.t)
  | Expression_va_arg (ap, tn) ->
    let ap = rvalue ap in
    let t = type_name tn in
    if not (Ty.is_complete t) then
      error tn.p "'__builtin_va_arg' of incomplete type %s" (show_ty t);
    mk t (Va_arg ap)
  | Expression_offsetof (tn, m, ds) -> offsetof (type_name tn) m ds
  (* GNU: folded, the types being known (top-level qualifiers ignored) *)
  | Expression_types_compatible (t1, t2) ->
    let t1 = type_name t1 and t2 = type_name t2 in
    Expr.int_const Ty.int (if Ty.compatible_unqual t1 t2 then 1L else 0L)
  (* GNU: the expression chosen by the constant, the other not elaborated
     (it may name what does not exist, as the calls of MinGW's math.h for
     the other types) *)
  | Expression_choose_expr (c, e1, e2) ->
    if const_int c.p "first argument of '__builtin_choose_expr'" (rvalue c) <> 0L
    then expr e1 else expr e2

and rvalue e = decay (expr e)

(* __builtin_offsetof, with constant array indices *)
and offsetof t (m : P.identifier) (ds : P.designator list) =
  let field t (id : P.identifier) =
    match t.desc with
    | Compound {c_layout = Some l; _} ->
      begin match find_member id.t l.members with
        | Some path ->
          let last = List.nth path (List.length path - 1) in
          if last.m_bitfield <> None then
            error id.p "cannot apply 'offsetof' to a bit-field";
          List.fold_left (fun o m -> o + m.m_offset) 0 path, last.m_ty
        | None -> error id.p "no member named '%s' in %s" id.t (show_ty t)
      end
    | Compound _ -> error id.p "'offsetof' of incomplete type %s" (show_ty t)
    | _ -> error id.p "'offsetof' of non-structure type %s" (show_ty t)
  in
  let offset, t = field t m in
  let offset, _ = List.fold_left (fun (o, t) (d : P.designator) ->
      match d.t, t.desc with
      | Design_dot id, _ -> let o', t = field t id in o + o', t
      | Design_index e, Array (elt, _) ->
        let i = const_int e.p "array index in 'offsetof'" (rvalue e) in
        o + Int64.to_int i * size_of d.p elt, elt
      | Design_index _, _ -> error d.p "subscripted value is not an array"
      | Design_range _, _ -> error d.p "range designator in 'offsetof'")
      (offset, t) ds
  in
  Expr.int_const (Ty.size_t ()) (Int64.of_int offset)

and variable (id : P.identifier) =
  match lookup_ordinary id.t with
  | Some (O_var v) -> mk v.v_ty (Var v)
  | Some (O_enum_const (name, v)) -> mk Ty.int (Enum_const (name, v))
  | Some (O_typedef _) -> error id.p "unexpected type name '%s'" id.t
  | None -> error id.p "'%s' undeclared" id.t

and sizeof loc t =
  match t.desc with
  | Func _ ->
    warning loc "invalid application of 'sizeof' to a function type";
    Expr.int_const (Ty.size_t ()) 1L
  | _ when Ty.is_variably_modified t && Ty.is_array t ->
    mk (Ty.size_t ()) (Sizeof_vla t)
  | _ ->
    if not (Ty.is_complete t || Ty.is_void t) then
      error loc "invalid application of 'sizeof' to incomplete type %s" (show_ty t);
    Expr.int_const (Ty.size_t ()) (Int64.of_int (size_of loc t))

and call loc (f : P.expression) args =
  let f' = match f.t with
    | Expression_var id when lookup_ordinary id.t = None ->
      warning id.p "implicit declaration of function '%s'" id.t;
      let fty = Ty.mk (Func { ret = Ty.int; params = []; proto = false; variadic = false }) in
      let v = with_ref scopes [file_scope ()] (fun () ->
          declare_linked id.p id.t fty Auto) in
      decay (mk v.v_ty (Var v))
    | _ -> rvalue f
  in
  let fty = match f'.ty.desc with
    | Ptr {desc = Func fty; _} -> fty
    | _ -> error loc "called object is not a function (%s)" (show_ty f'.ty)
  in
  let args = List.map (fun a -> a.Ast.Defs.p, rvalue a) args in
  let rec convert params args =
    match params, args with
    | [], [] -> []
    | p :: params, (aloc, a) :: args ->
      assign_conv aloc ~what:"passing argument to parameter of type" p.pty a
      :: convert params args
    | [], args ->
      if fty.proto && not fty.variadic then
        error loc "too many arguments to function";
      List.map (fun (_, a) -> default_argument_promotion a) args
    | _ :: _, [] ->
      if fty.proto then error loc "too few arguments to function";
      []
  in
  let args =
    if fty.proto then convert fty.params args
    else List.map (fun (_, a) -> default_argument_promotion a) args
  in
  if not (Ty.is_void fty.ret || Ty.is_complete fty.ret) then
    error loc "calling function with incomplete return type %s" (show_ty fty.ret);
  mk fty.ret (Call (f', args))

and member loc base (field : P.identifier) =
  let c = match base.ty.desc with
    | Compound c -> c
    | _ ->
      error loc "request for member '%s' in something not a structure or union (%s)"
        field.t (show_ty base.ty)
  in
  let members = match c.c_layout with
    | Some l -> l.members
    | None -> error loc "invalid use of incomplete type %s" (show_ty base.ty)
  in
  match find_member field.t members with
  | None -> error field.p "%s has no member named '%s'" (show_ty base.ty) field.t
  | Some path ->
    List.fold_left (fun base m ->
        mk (Ty.qualify base.ty.quals m.m_ty) (Member (base, m)))
      base path

and unary loc op (arg : P.expression) =
  match op with
  | `U_address_of ->
    let arg' = expr arg in
    if Ty.is_function arg'.ty then mk (Ty.ptr arg'.ty) (Addr arg')
    else begin
      if not (Expr.is_lvalue arg') then
        error loc "lvalue required as unary '&' operand";
      if Expr.bitfield_of arg' <> None then
        error loc "cannot take address of bit-field";
      begin match arg'.e with
        | Var {v_storage = Register; v_name; _} ->
          error loc "address of register variable '%s' requested" v_name
        | _ -> ()
      end;
      mk (Ty.ptr arg'.ty) (Addr arg')
    end
  | `U_dereference ->
    let arg = rvalue arg in
    begin match arg.ty.desc with
      | Ptr t -> mk t (Deref arg)
      | _ -> error loc "invalid type argument of unary '*' (have %s)" (show_ty arg.ty)
    end
  | `U_plus | `U_minus as op ->
    let arg = rvalue arg in
    if not (Ty.is_arithmetic arg.ty) then
      error loc "wrong type argument to unary %s" (if op = `U_plus then "plus" else "minus");
    let arg = promote arg in
    mk arg.ty (Unop ((if op = `U_plus then Plus else Neg), arg))
  | `U_bitwise_negation ->
    let arg = rvalue arg in
    if not (Ty.is_integer arg.ty) then
      error loc "wrong type argument to bit-complement";
    let arg = promote arg in
    mk arg.ty (Unop (Bitnot, arg))
  | `U_logical_negation ->
    let arg = rvalue arg in
    check_scalar loc "operand of '!'" arg;
    mk Ty.int (Unop (Lognot, arg))
  | `U_pre_inc | `U_pre_dec | `U_post_inc | `U_post_dec as op ->
    let arg' = expr arg in
    check_modifiable arg.p arg';
    if Ty.is_pointer arg'.ty then pointer_arith_check loc arg'
    else if not (Ty.is_arithmetic arg'.ty) then
      error loc "wrong type argument to increment or decrement";
    let op = match op with
      | `U_pre_inc -> Pre_inc | `U_pre_dec -> Pre_dec
      | `U_post_inc -> Post_inc | `U_post_dec -> Post_dec
    in
    mk (Ty.unqual arg'.ty) (Incdec (op, arg'))

and conditional loc c t f =
  check_scalar loc "condition" c;
  let result ty t f = mk ty (Cond (c, cast ty t, cast ty f)) in
  match t.ty.desc, f.ty.desc with
  | _ when Ty.is_arithmetic t.ty && Ty.is_arithmetic f.ty ->
    let t, f, ty = arith_conv t f in
    mk ty (Cond (c, t, f))
  | Compound c1, Compound c2 when c1.c_id = c2.c_id -> mk t.ty (Cond (c, t, f))
  | Void, Void -> mk Ty.void (Cond (c, t, f))
  | Ptr _, _ when is_null_pointer_constant f -> result t.ty t f
  | _, Ptr _ when is_null_pointer_constant t -> result f.ty t f
  | Ptr p1, Ptr p2 ->
    let quals = union_quals p1.quals p2.quals in
    let pointee =
      if Ty.compatible_unqual p1 p2 then Ty.composite (Ty.unqual p1) (Ty.unqual p2)
      else if Ty.is_void p1 || Ty.is_void p2 then Ty.void
      else begin
        warning loc "pointer type mismatch in conditional expression";
        Ty.void
      end
    in
    result (Ty.ptr {pointee with quals}) t f
  | Ptr _, _ when Ty.is_integer f.ty ->
    warning loc "pointer/integer type mismatch in conditional expression";
    result t.ty t f
  | _, Ptr _ when Ty.is_integer t.ty ->
    warning loc "pointer/integer type mismatch in conditional expression";
    result f.ty t f
  | _ ->
    error loc "type mismatch in conditional expression (%s and %s)"
      (show_ty t.ty) (show_ty f.ty)

(* Initializers *)

and initializer_ t (ie : P.init_expr) : ty * init =
  let slot = { sty = t; sv = Empty } in
  begin match ie.t with
    | Init_list items -> init_list ie.p slot items
    | Init_expr e ->
      let e' = expr e in
      if Ty.is_aggregate t && not (direct_init t e') then
        error e.p "invalid initializer for an object of type %s" (show_ty t);
      assign_slot e.p slot e'
  end;
  let t = match t.desc with
    | Array (elt, None) ->
      { t with desc = Array (elt, Some (initialized_length slot)); alias = None }
    | _ -> t
  in
  t, finalize slot

and init_list loc slot (items : P.initializer_ list) =
  let braced_string = match items with
    | [{t = {init_designator = []; init_expr = {t = Init_expr ({t = Expression_string _; _} as e); _}}; _}] ->
      let e' = expr e in
      if direct_init slot.sty e' then Some (e.p, e') else None
    | _ -> None
  in
  match braced_string with
  | Some (p, e) -> assign_slot p slot e
  | None ->
  if not (Ty.is_aggregate slot.sty) then begin
    (* braces around a scalar initializer *)
    match items with
    | [] -> error loc "empty scalar initializer"
    | {t = {init_designator = []; init_expr}; _} :: rest ->
      if rest <> [] then warning loc "excess elements in scalar initializer";
      begin match init_expr.t with
        | Init_expr e -> assign_slot e.p slot (expr e)
        | Init_list items -> init_list init_expr.p slot items
      end
    | {p; _} :: _ -> error p "designator in a scalar initializer"
  end else begin
    let rec normalize = function
      | [] -> None
      | (s, i) :: rest as stack ->
        if valid_index s.sty i then Some stack
        else match rest with
          | [] -> None
          | (p, j) :: rest -> normalize (advance ((p, j) :: rest))
    and advance = function
      | (s, i) :: rest -> (s, if is_union s.sty then max_int else i + 1) :: rest
      | [] -> []
    in
    let pos = ref (normalize [(slot, 0)]) in
    let items = List.concat_map expand_ranges items in
    List.iter (fun (item : P.initializer_) ->
        let {P.init_designator; init_expr} = item.t in
        let stack =
          if init_designator = [] then !pos
          else Some (designate slot init_designator)
        in
        match stack with
        | None -> warning item.p "excess elements in initializer"
        | Some [] -> assert false
        | Some ((s, i) :: rest) ->
          let target = child item.p s i in
          let stack = (s, i) :: rest in
          let stack = match init_expr.t with
            | Init_list items -> init_list init_expr.p target items; stack
            | Init_expr e ->
              let e' = expr e in
              (* brace elision: descend until [e'] fits *)
              let rec place stack target =
                if Ty.is_aggregate target.sty && not (direct_init target.sty e') then begin
                  if not (valid_index target.sty 0) then
                    error e.p "invalid initializer for an object of type %s"
                      (show_ty target.sty);
                  place ((target, 0) :: stack) (child e.p target 0)
                end else begin
                  assign_slot e.p target e';
                  stack
                end
              in
              place stack target
          in
          pos := normalize (advance stack))
      items
  end

(* A GNU range designator [lo ... hi] = x stands for the designators [lo] = x
   to [hi] = x. As with GCC, the elaborated program repeats [x]. *)
and expand_ranges (item : P.initializer_) =
  let rec split before = function
    | [] -> None
    | ({t = Design_range (lo, hi); p} : P.designator) :: after ->
      Some (List.rev before, lo, hi, p, after)
    | d :: after -> split (d :: before) after
  in
  match split [] item.t.init_designator with
  | None -> [item]
  | Some (before, lo, hi, p, after) ->
    let bound (e : P.expression) =
      const_int e.p "array index in initializer" (rvalue e) in
    let lo' = bound lo and hi' = bound hi in
    if hi' < lo' then error p "empty index range in initializer";
    List.concat_map (fun i ->
        let index : P.expression =
          { p; t = P.Expression_constant { p; t = Ast.Defs.Cst_integer (Int64.to_string i) } } in
        expand_ranges
          { item with t = { item.t with init_designator =
                                          before @ [{ p; t = P.Design_index index }] @ after } })
      (List.init (Int64.to_int (Int64.sub hi' lo') + 1)
         (fun k -> Int64.add lo' (Int64.of_int k)))

(* Follow designators from [root], returning the position as a stack *)
and designate root designators =
  let rec go stack cur = function
    | [] -> stack
    | (d : P.designator) :: ds ->
      let indices = match d.t, cur.sty.desc with
        | Design_index e, Array (_, n) ->
          let i = Int64.to_int (const_int e.p "array index in initializer" (rvalue e)) in
          if i < 0 || (match n with Some n -> i >= n | None -> false) then
            error d.p "array index in initializer exceeds array bounds";
          [i]
        | Design_dot id, Compound c ->
          let ms = init_members c in
          let rec find_path ms =
            let rec loop i =
              if i >= Array.length ms then None
              else match ms.(i) with
                | {m_name = Some n; _} when n = id.t -> Some [i]
                | {m_name = None; m_ty = {desc = Compound c'; _}; _} ->
                  begin match find_path (init_members c') with
                    | Some path -> Some (i :: path)
                    | None -> loop (i + 1)
                  end
                | _ -> loop (i + 1)
            in
            loop 0
          in
          begin match find_path ms with
            | Some path -> path
            | None -> error d.p "unknown field '%s' specified in initializer" id.t
          end
        | Design_range _, _ -> assert false (* see [expand_ranges] *)
        | Design_index _, _ -> error d.p "array index in non-array initializer"
        | Design_dot _, _ -> error d.p "field name not in record or union initializer"
      in
      let rec descend stack cur = function
        | [] -> assert false
        | [i] -> (cur, i) :: stack, cur, i
        | i :: is -> descend ((cur, i) :: stack) (child d.p cur i) is
      in
      let stack, parent, i = descend stack cur indices in
      match ds with
      | [] -> stack
      | _ -> go stack (child d.p parent i) ds
  in
  go [] root designators

(* Types *)

and type_name (tn : P.type_name) =
  let Type_name (specs, absd) = tn.t in
  let ts = specs.sp_type and sqs = P.specifier_list specs in
  let quals = List.fold_left (fun q (sq : P.specifier_qualifier) ->
      match sq.t with
      | #Ast.Defs.type_qualifier as x -> union_quals q (qualifier_of x)
      | `Align_as_expr _ | `Align_as_type _ ->
        error sq.p "'_Alignas' in a type name"
      | `Gnu_Attribute _ | `Gnu_Extension | `Gnu_Asm _ -> q)
      no_quals sqs
  in
  let base = Ty.qualify quals (type_specifier tn.p ts) in
  match absd with
  | None -> base
  | Some d -> abstract_declarator base d

and type_specifier loc (ts : P.type_specifier) : ty =
  match ts with
  | Ts_nonunique specs -> arithmetic_type loc specs
  | Ts_unique {t; p} ->
    match t with
    | Tsu_void -> Ty.void
    | Tsu__Bool -> Ty.bool
    | Tsu__Atomic tn ->
      let t = type_name tn in
      if Ty.is_array t || Ty.is_function t then
        error p "'_Atomic' applied to %s" (show_ty t);
      Ty.qualify { no_quals with atomic = true } t
    | Tsu_struct s -> struct_specifier s
    | Tsu_enum e -> enum_specifier e
    | Tsu_typeof_expr e ->
      let e' = expr e in
      if Expr.bitfield_of e' <> None then
        error e.p "'typeof' applied to a bit-field";
      e'.ty
    | Tsu_typeof_type tn -> type_name tn
    | Tsu_typedef id ->
      match lookup_ordinary id.t with
      | Some (O_typedef t) -> t
      | _ -> error id.p "unknown type name '%s'" id.t

and struct_specifier (s : P.struct_specifier) =
  let kind (k : P.struct_or_union) = if k.t = `Struct then Struct else Union in
  match s.t with
  | Struct_ref (k, _, id) ->
    let kind = kind k in
    begin match lookup_tag id.t with
      | Some ({desc = Compound c; _} as t) when c.c_kind = kind -> t
      | Some _ -> error id.p "'%s' defined as wrong kind of tag" id.t
      | None -> declare_compound kind id
    end
  | Struct_def (k, attrs, name, body) ->
    let kind = kind k in
    let t = match name with
      | None ->
        Ty.mk (Compound { c_kind = kind; c_tag = None; c_id = fresh_id ();
                          c_layout = None; c_attrs = [] })
      | Some id ->
        match Hashtbl.find_opt (current_scope ()).tags id.t with
        | Some ({desc = Compound c; _} as t) when c.c_kind = kind ->
          if c.c_layout <> None then
            error id.p "redefinition of '%s %s'" (Print.struct_or_union kind) id.t;
          t
        | Some _ -> error id.p "'%s' defined as wrong kind of tag" id.t
        | None -> declare_compound kind id
    in
    let c = match t.desc with Compound c -> c | _ -> assert false in
    let fields = List.concat_map struct_declaration body in
    let named = List.filter_map (fun (n, _, _, _, _, _) -> n) fields in
    let rec check_dups = function
      | [] -> ()
      | n :: rest ->
        if List.mem n rest then error s.p "duplicate member '%s'" n;
        check_dups rest
    in
    check_dups named;
    c.c_attrs <- attribute_specifiers attrs;
    c.c_layout <- Some (layout kind fields);
    pending_tags := D_tag t :: !pending_tags;
    t

and declare_compound kind (id : P.identifier) =
  let t = Ty.mk (Compound { c_kind = kind; c_tag = Some id.t; c_id = fresh_id ();
                            c_layout = None; c_attrs = [] }) in
  Hashtbl.replace (current_scope ()).tags id.t t;
  t

and struct_declaration (d : P.struct_declaration) =
  match d with
  | Struct_assert sa -> static_assert sa; []
  | Struct_declaration (specs, declarators) ->
    let ts = specs.sp_type and sqs = P.specifier_list specs in
    let loc = match ts with
      | Ts_unique {p; _} -> p
      | Ts_nonunique ({p; _} :: _) -> p
      | Ts_nonunique [] -> assert false
    in
    let quals, alignas = List.fold_left (fun (q, a) (sq : P.specifier_qualifier) ->
        match sq.t with
        | #Ast.Defs.type_qualifier as x -> union_quals q (qualifier_of x), a
        | (`Align_as_expr _ | `Align_as_type _) as al ->
          q, Some (max (Option.value a ~default:0) (alignment sq.p al))
        | `Gnu_Attribute _ | `Gnu_Extension | `Gnu_Asm _ -> q, a)
        (no_quals, None) sqs
    in
    let spec_attrs = List.concat_map (fun (sq : P.specifier_qualifier) ->
        match sq.t with
        | #Ast.Defs.attribute_specifier as a -> attributes a
        | _ -> []) sqs
    in
    let base = Ty.qualify quals (type_specifier loc ts) in
    let field ?(attrs=[]) name ty width floc =
      if Ty.is_function ty then error floc "field declared as a function";
      begin match ty.desc with
        | Array (_, None) -> ()
        | _ when not (Ty.is_complete ty) ->
          error floc "field has incomplete type %s" (show_ty ty)
        | _ -> ()
      end;
      if Ty.is_variably_modified ty then
        error floc "field has variably modified type";
      (name, ty, width, alignas, spec_attrs @ attrs, floc)
    in
    match declarators with
    | [] ->
      begin match base.desc with
        | Compound {c_tag = None; _} -> [field None base None loc]
        | _ -> warning loc "declaration does not declare anything"; []
      end
    | declarators ->
      List.map (function
          | P.Field_declarator d ->
            let id, ty, _ = declarator base d in
            field ~attrs:(fst (declarator_attributes d)) (Some id.t) ty None id.p
          | P.Field_width (d, width) ->
            let name, ty, floc, attrs = match d with
              | Some d ->
                let id, ty, _ = declarator base d in
                Some id.t, ty, id.p, fst (declarator_attributes d)
              | None -> None, base, width.p, []
            in
            if not (Ty.is_integer ty) then
              error floc "bit-field has invalid type %s" (show_ty ty);
            let w = const_int width.p "bit-field width" (rvalue width) in
            if w < 0L then error width.p "negative width in bit-field";
            if w = 0L && name <> None then
              error width.p "zero width for bit-field '%s'" (Option.get name);
            field ~attrs name ty (Some (Int64.to_int w)) floc)
        declarators

and enum_specifier (e : P.enum_specifier) =
  match e.t with
  | Enum_name (_, id) ->
    begin match lookup_tag id.t with
      | Some ({desc = Enum _; _} as t) -> t
      | Some _ -> error id.p "'%s' defined as wrong kind of tag" id.t
      | None ->
        let t = Ty.mk (Enum { e_tag = Some id.t; e_id = fresh_id (); e_consts = None }) in
        Hashtbl.replace (current_scope ()).tags id.t t;
        t
    end
  | Enum_definition {name; members; _} ->
    let t = match name with
      | None -> Ty.mk (Enum { e_tag = None; e_id = fresh_id (); e_consts = None })
      | Some id ->
        match Hashtbl.find_opt (current_scope ()).tags id.t with
        | Some ({desc = Enum en; _} as t) ->
          if en.e_consts <> None then error id.p "redefinition of 'enum %s'" id.t;
          t
        | Some _ -> error id.p "'%s' defined as wrong kind of tag" id.t
        | None ->
          let t = Ty.mk (Enum { e_tag = Some id.t; e_id = fresh_id (); e_consts = None }) in
          Hashtbl.replace (current_scope ()).tags id.t t;
          t
    in
    let en = match t.desc with Enum en -> en | _ -> assert false in
    let next = ref 0L in
    let consts = List.map (fun (m : _ Ast.Defs.node) ->
        let (id : P.identifier), _, value = m.t in
        let v = match value with
          | None -> !next
          | Some e -> const_int e.p "enumerator value" (rvalue e)
        in
        let bits = Ty.int_kind_bits Int in
        if v < Int64.neg (Int64.shift_left 1L (bits - 1))
        || v > Int64.pred (Int64.shift_left 1L bits) then
          error m.p "enumerator value for '%s' is not an integer constant expression of type int" id.t;
        declare_ordinary id.p id.t (O_enum_const (id.t, v));
        next := Int64.succ v;
        (id.t, v))
        members
    in
    en.e_consts <- Some consts;
    pending_tags := D_tag t :: !pending_tags;
    t

and alignment loc = function
  | `Align_as_expr e ->
    let a = const_int loc "requested alignment" (rvalue e) in
    if a < 0L || (a <> 0L && Int64.logand a (Int64.pred a) <> 0L) then
      error loc "requested alignment is not a positive power of 2";
    Int64.to_int a
  | `Align_as_type tn -> align_of loc (type_name tn)

and pointer base (Pointer (loc, qs, next) : P.pointer) =
  let t = { (Ty.ptr base) with quals = qualifiers qs } in
  check_restrict loc t;
  match next with
  | None -> t
  | Some p -> pointer t p

and array_of loc base (a : P.array_declarator) =
  if Ty.is_function base then error loc "declaration of array of functions";
  if not (Ty.is_complete base) then
    error loc "array type has incomplete element type %s" (show_ty base);
  let quals, len = match a with
    | Array_simple qs -> qualifiers qs, `None
    | Array_expr (qs, e) | Array_static_expr (_, qs, e) -> qualifiers qs, `Expr e
    | Array_star (qs, _) -> qualifiers qs, `Star
  in
  let desc = match len with
    | `None -> Array (base, None)
    | `Star -> Vla (base, None)
    | `Expr e ->
      let e' = rvalue e in
      if not (Ty.is_integer e'.ty) then
        error e.p "size of array has non-integer type %s" (show_ty e'.ty);
      match Const.int_opt e' with
      | Some n ->
        if n < 0L || (Ty.is_signed e'.ty && n < 0L) then
          error e.p "size of array is negative";
        Array (base, Some (Int64.to_int n))
      | None -> Vla (base, Some e')
  in
  { (Ty.mk desc) with quals }

(* Parameter declarations are elaborated in their own scope; the
   variables are returned for function definitions. *)
and parameters (ptl : P.parameter_type_list) : func_ty -> func_ty * (var list * scope) =
  let decls, variadic = match ptl with
    | Parameters_fixed ps -> ps, false
    | Parameters_variadic (ps, _) -> ps, true
  in
  let unprototyped = decls = [] && not variadic in
  let is_void_list = match decls with
    | [{t = Parameter_abstract ({sp_type = Ts_unique {t = Tsu_void; _};
                                     sp_before = []; sp_after = []}, None); _}] -> true
    | _ -> false
  in
  let scope = new_scope () in
  let vars =
    if is_void_list then []
    else with_ref scopes (scope :: !scopes) @@ fun () ->
      List.map (fun (pd : P.parameter_declaration) ->
          let specs, (id, ty) = match pd.t with
            | Parameter_named (specs, d) ->
              let s = declaration_specifiers pd.p specs in
              let id, ty, _ = declarator s.base d in
              s, (Some id, ty)
            | Parameter_abstract (specs, d) ->
              let s = declaration_specifiers pd.p specs in
              s, (None, Option.fold ~none:s.base ~some:(abstract_declarator s.base) d)
          in
          begin match specs.storage with
            | None | Some Register -> ()
            | Some _ -> error pd.p "storage class specified for parameter"
          end;
          let ty = adjust_parameter ty in
          if Ty.is_void ty then error pd.p "parameter has void type";
          let name = Option.map (fun (id : P.identifier) -> id.t) id in
          let v = new_var ~storage:(Option.value specs.storage ~default:Auto)
              (Option.value name ~default:"") ty in
          Option.iter (fun (id : P.identifier) ->
              declare_ordinary id.p id.t (O_var v)) id;
          v)
        decls
  in
  fun f ->
    let params = List.map (fun v ->
        { pname = (if v.v_name = "" then None else Some v.v_name); pty = v.v_ty }) vars in
    { f with params; proto = not unprototyped; variadic }, (vars, scope)

and adjust_parameter ty =
  match ty.desc with
  | Array (elt, _) | Vla (elt, _) -> { (Ty.ptr elt) with quals = ty.quals }
  | Func _ -> Ty.ptr ty
  | _ -> ty

and function_of loc base =
  if Ty.is_function base then error loc "function returning a function";
  if Ty.is_array base then error loc "function returning an array";
  { ret = base; params = []; proto = false; variadic = false }

(* Returns the declared identifier, its type and, if the declarator
   directly declares a function, the variables of its parameters. *)
and declarator base (d : P.declarator) : P.identifier * ty * (var list * scope) option =
  let rec loop base params (d : P.declarator) =
    match d with
    | Declarator_identifier id -> id, base, params
    | Declarator_pointer (p, d) -> loop (pointer base p) None d
    | Declarator_array (d, a) ->
      loop (array_of (declarator_loc d) base a) None d
    | Declarator_function (d, ptl) ->
      let loc = declarator_loc d in
      let f, vars = parameters ptl (function_of loc base) in
      loop (Ty.mk (Func f)) (Some vars) d
    | Declarator_attributes (d, _) -> loop base params d
    | Declarator_other (d, ids) ->
      let loc = declarator_loc d in
      let scope = new_scope () in
      let vars = List.map (fun (id : P.identifier) ->
          let v = new_var ~storage:Auto id.t Ty.int in
          Hashtbl.replace scope.ordinary id.t (O_var v);
          v) ids in
      let f = { (function_of loc base) with
                params = List.map (fun v -> { pname = Some v.v_name; pty = v.v_ty }) vars } in
      loop (Ty.mk (Func f)) (Some (vars, scope)) d
  in
  loop base None d

and declarator_loc (d : P.declarator) =
  match d with
  | Declarator_identifier id -> id.p
  | Declarator_pointer (_, d) | Declarator_array (d, _)
  | Declarator_function (d, _) | Declarator_other (d, _)
  | Declarator_attributes (d, _) -> declarator_loc d

and abstract_declarator base (d : P.abstract_declarator) =
  let opt inner t = match inner with
    | None -> t
    | Some d -> abstract_declarator t d
  in
  match d.t with
  | Abstract_declarator_pointer (p, inner) -> opt inner (pointer base p)
  | Abstract_declarator_array (inner, a) -> opt inner (array_of d.p base a)
  | Abstract_declarator_function (inner, ptl) ->
    let f, _ = parameters ptl (function_of d.p base) in
    opt inner (Ty.mk (Func f))

(* Declarations *)

and declaration_specifiers loc (specs : P.declaration_specifiers) =
  let ts = specs.sp_type and ds = P.specifier_list specs in
  let storage = ref None and quals = ref no_quals and align = ref None in
  let thread_local = ref false and inline = ref false and noreturn = ref false in
  List.iter (fun (d : P.declaration_specifier) ->
      match d.t with
      | #Ast.Defs.type_qualifier as q -> quals := union_quals !quals (qualifier_of q)
      | #Ast.Defs.storage_class_specifier as s ->
        let s = match s with
          | `extern -> Some Extern
          | `static -> Some Static
          | `auto -> Some Auto
          | `register -> Some Register
          | `_Thread_local -> thread_local := true; None
        in
        Option.iter (fun s ->
            if !storage <> None then
              error d.p "multiple storage classes in declaration specifiers";
            storage := Some s) s
      | `inline -> inline := true
      | `_Noreturn -> noreturn := true
      | (`Align_as_expr _ | `Align_as_type _) as al ->
        align := Some (max (Option.value !align ~default:0) (alignment d.p al))
      | `Gnu_Attribute _ | `Gnu_Extension | `Gnu_Asm _ -> ())
    ds;
  let base = Ty.qualify !quals (type_specifier loc ts) in
  (* attributes right after a struct or union definition apply to its type *)
  let attrs_of l = List.concat_map (fun (d : P.declaration_specifier) ->
      match d.t with
      | #Ast.Defs.attribute_specifier as a -> attributes a
      | _ -> []) l
  in
  let decl_attrs = match ts, base.desc with
    | Ts_unique {t = Tsu_struct {t = Struct_def _; _}; _}, Compound c ->
      c.c_attrs <- c.c_attrs @ attrs_of specs.sp_after;
      attrs_of specs.sp_before
    | _ -> attrs_of specs.sp_before @ attrs_of specs.sp_after
  in
  let spec = { no_spec with inline = !inline; noreturn = !noreturn;
                            thread_local = !thread_local; alignas = !align;
                            attrs = decl_attrs } in
  { base; storage = !storage; align = !align; spec }

and static_assert (Static_assert (e, msg) : P.static_assert) =
  let v = const_int e.p "static assertion" (rvalue e) in
  if v = 0L then
    let msg = match string_literal msg with
      | {e = String (_, units); _} ->
        String.of_seq (List.to_seq (List.map (fun c -> Char.chr (c land 0xFF)) units))
      | _ -> assert false
    in
    error e.p "static assertion failed: \"%s\"" msg

and declaration (d : P.declaration) : decl list =
  match d.t with
  | Declaration_static_assert sa -> static_assert sa; []
  | Declaration_typedef (specs, items) ->
    let s = declaration_specifiers d.p specs in
    if s.storage <> None then
      error d.p "multiple storage classes in declaration specifiers";
    List.map (fun (item : P.declaration_item) ->
        let dcl, init = item.t in
        if init <> None then error item.p "typedef is initialized";
        let id, ty, _ = declarator s.base dcl in
        if at_file_scope () && Ty.is_variably_modified ty then
          error id.p "typedef '%s' has variably modified type at file scope" id.t;
        let alias = { ty with alias = Some (id.t, ty.quals) } in
        declare_ordinary id.p id.t (O_typedef alias);
        D_typedef {name = id.t; ty; attrs = s.spec.attrs @ fst (declarator_attributes dcl)})
      items
  | Declaration_var (specs, []) ->
    (* struct S; declares a new incomplete type in the current scope *)
    begin match specs with
      | {sp_type = Ts_unique {t = Tsu_struct {t = Struct_ref (k, _, id); _}; _};
         sp_before = []; sp_after = []} ->
        let kind = if k.t = `Struct then Struct else Union in
        begin match Hashtbl.find_opt (current_scope ()).tags id.t with
          | Some {desc = Compound c; _} when c.c_kind = kind -> []
          | Some _ -> error id.p "'%s' defined as wrong kind of tag" id.t
          | None -> [D_tag_decl (declare_compound kind id)]
        end
      | _ ->
        let s = declaration_specifiers d.p specs in
        begin match s.base.desc with
          | Compound _ | Enum _ -> ()
          | _ -> warning d.p "declaration does not declare anything"
        end;
        []
    end
  | Declaration_var (specs, items) ->
    let s = declaration_specifiers d.p specs in
    List.map (fun (item : P.declaration_item) ->
        let dcl, init = item.t in
        let id, ty, _ = declarator s.base dcl in
        check_restrict id.p ty;
        variable_declaration (declarator_spec s dcl) id ty init)
      items

and declarator_spec s dcl =
  let decl_attrs, asm_label = declarator_attributes dcl in
  { s with spec = { s.spec with decl_attrs; asm_label } }

and variable_declaration s (id : P.identifier) ty init =
  let loc = id.p in
  let file = at_file_scope () in
  if Ty.is_function ty then begin
    if init <> None then error loc "function '%s' is initialized like a variable" id.t;
    begin match s.storage with
      | None | Some Extern -> ()
      | Some Static when file -> ()
      | Some _ -> error loc "invalid storage class for function '%s'" id.t
    end;
    let storage = Option.value s.storage ~default:Auto in
    let v = declare_linked loc id.t ty storage in
    D_var {var = v; storage = Option.value s.storage ~default:Auto; spec = s.spec;
           ty; init = None}
  end else begin
    if Ty.is_void ty then error loc "variable '%s' declared void" id.t;
    let linked = file || s.storage = Some Extern in
    if file && (s.storage = Some Auto || s.storage = Some Register) then
      error loc "file-scope declaration of '%s' specifies '%s'" id.t
        (if s.storage = Some Auto then "auto" else "register");
    let v =
      if linked then
        declare_linked loc id.t ty (Option.value s.storage ~default:Auto)
      else begin
        let storage = Option.value s.storage ~default:Auto in
        let v = new_var ~global:(storage = Static) ?align:s.align ~storage id.t ty in
        declare_ordinary loc id.t (O_var v);
        v
      end
    in
    let declared = if linked then v.v_ty else ty in
    let static_storage = file || s.storage = Some Static || s.storage = Some Extern in
    if static_storage && Ty.is_variably_modified ty then
      error loc "object '%s' with variably modified type must have automatic storage" id.t;
    let init = match init with
      | None ->
        if not file && not linked && not (Ty.is_complete ty) then
          error loc "storage size of '%s' isn't known" id.t;
        None
      | Some ie ->
        if not file && s.storage = Some Extern then
          error loc "'%s' has both 'extern' and initializer" id.t;
        if v.v_defined then error loc "redefinition of '%s'" id.t;
        v.v_defined <- true;
        let ty', init = initializer_ ty ie in
        if ty' != ty then v.v_ty <- ty';
        if static_storage then check_constant_init loc init;
        if not (Ty.is_complete v.v_ty) then
          error loc "storage size of '%s' isn't known" id.t;
        Some init
    in
    D_var {var = v; storage = Option.value s.storage ~default:Auto; spec = s.spec;
           ty = (match init with Some _ -> v.v_ty | None -> declared); init}
  end

and check_constant_init loc init =
  let rec address_constant e =
    match e.e with
    | Var v -> v.v_global
    | String _ | Compound_literal _ -> true
    | Member (e, _) -> address_constant e
    | Index (a, i) ->
      (pointer_constant a && Const.int_opt i <> None)
      || (pointer_constant i && Const.int_opt a <> None)
    | Deref p -> pointer_constant p
    | _ -> false
  and pointer_constant e =
    match e.e with
    | Addr lv | Decay lv -> address_constant lv
    | Label_addr _ -> true
    | Cast {arg; _} -> pointer_constant arg || Const.is_arith_constant arg
    | Binop ((Add | Sub), p, n) when Ty.is_pointer p.ty ->
      pointer_constant p && Const.int_opt n <> None
    | Binop (Add, n, p) when Ty.is_pointer p.ty ->
      pointer_constant p && Const.int_opt n <> None
    | _ -> Const.is_arith_constant e
  in
  let rec check = function
    | I_expr e ->
      let ok = match e.e with
        | String _ -> true
        | _ when Ty.is_compound e.ty -> false
        | _ -> Const.is_arith_constant e || pointer_constant e
      in
      if not ok then error loc "initializer element is not constant"
    | I_array items -> List.iter (fun (_, i) -> check i) items
    | I_struct items -> List.iter (fun (_, i) -> check i) items
  in
  check init

(* Statements *)

and block_items (items : P.statement list) : stmt list =
  List.concat_map (fun (s : P.statement) ->
      let result = recover [] (fun () ->
          match s.t with
          | Statement_declaration d -> [S_decl (declaration d)]
          | _ -> [statement s])
      in
      match take_pending_tags (), result with
      | [], result -> result
      | tags, [S_decl ds] -> [S_decl (tags @ ds)]
      | tags, result -> S_decl tags :: result)
    items

and sub_statement s =
  with_scope @@ fun () ->
  let saved = !pending_tags in
  pending_tags := [];
  let result = statement s in
  let tags = take_pending_tags () in
  pending_tags := saved;
  match tags with
  | [] -> result
  | tags -> S_block [S_decl tags; result]

and condition (e : P.expression) =
  let c = rvalue e in
  check_scalar e.p "condition" c;
  c

(* Selection and iteration statements are blocks (C11 6.8.4p3, 6.8.5p5):
   the tags they define, in their controlling expressions for instance, are
   kept in a block around them. *)
and statement (s : P.statement) : stmt =
  match s.t with
  | Statement_if _ | Statement_switch _ | Statement_while _
  | Statement_do_while _ | Statement_for _ | Statement_for_decl _ ->
    with_scope @@ fun () ->
    let saved = !pending_tags in
    pending_tags := [];
    let result = statement_ s in
    let tags = take_pending_tags () in
    pending_tags := saved;
    begin match tags with
      | [] -> result
      | tags -> S_block [S_decl tags; result]
    end
  | _ -> statement_ s

(* The body of a labeled statement is not a block: the tags it defines are
   declared in the enclosing block *)
and labeled_body s = statement s

and statement_ (s : P.statement) : stmt =
  let loc = s.p in
  match s.t with
  | Statement_label {name; body; _} ->
    begin match !current_func with
      | Some fn ->
        if Hashtbl.mem fn.fn_labels name.t then
          error name.p "duplicate label '%s'" name.t;
        Hashtbl.add fn.fn_labels name.t ()
      | None -> assert false
    end;
    S_label (name.t, labeled_body body)
  | Statement_case {case; body} ->
    let sw = match !current_switch with
      | Some sw -> sw
      | None -> error loc "case label not within a switch statement"
    in
    let e = rvalue case in
    let v = const_int case.p "case label" e in
    let e = cast sw.sw_ty e in
    let v' = Const.normalize sw.sw_ty v in
    if Hashtbl.mem sw.sw_cases v' || in_case_range sw v' then
      error case.p "duplicate case value";
    Hashtbl.add sw.sw_cases v' ();
    S_case (e, labeled_body body)
  | Statement_case_range {low; high; body} ->
    let sw = match !current_switch with
      | Some sw -> sw
      | None -> error loc "case label not within a switch statement"
    in
    let bound (b : P.expression) =
      let e = rvalue b in
      let v = Const.normalize sw.sw_ty (const_int b.p "case label" e) in
      cast sw.sw_ty e, v
    in
    let lo, lo' = bound low and hi, hi' = bound high in
    let cmp = if Ty.is_signed sw.sw_ty then Int64.compare else Int64.unsigned_compare in
    if cmp lo' hi' > 0 then warning loc "empty range specified";
    let overlaps (a, b) = cmp a hi' <= 0 && cmp lo' b <= 0 in
    if List.exists overlaps sw.sw_ranges
    || Hashtbl.fold (fun v () acc -> acc || overlaps (v, v)) sw.sw_cases false then
      error loc "duplicate (or overlapping) case value";
    sw.sw_ranges <- (lo', hi') :: sw.sw_ranges;
    S_case_range (lo, hi, labeled_body body)
  | Statement_default {body; _} ->
    begin match !current_switch with
      | None -> error loc "'default' label not within a switch statement"
      | Some sw ->
        if sw.sw_default then error loc "multiple default labels in one switch";
        sw.sw_default <- true
    end;
    S_default (labeled_body body)
  | Statement_if {cond; then_; else_} ->
    let c = condition cond in
    S_if (c, sub_statement then_, Option.map sub_statement else_)
  | Statement_switch {scrutinee; body} ->
    let e = rvalue scrutinee in
    if not (Ty.is_integer e.ty) then
      error scrutinee.p "switch quantity not an integer";
    let e = promote e in
    let sw = { sw_ty = e.ty; sw_cases = Hashtbl.create 7; sw_ranges = [];
               sw_default = false } in
    let body = with_ref current_switch (Some sw) (fun () -> sub_statement body) in
    S_switch (e, body)
  | Statement_skip -> S_skip
  | Statement_expression e -> S_expr (decay (expr e))
  | Statement_while {cond; body} ->
    let c = condition cond in
    S_while (c, loop_body body)
  | Statement_do_while {body; cond} ->
    let body = loop_body body in
    S_do (body, condition cond)
  | Statement_for {pre; cond; post; body} ->
    let init = match pre with
      | None -> S_skip
      | Some e -> S_expr (decay (expr e))
    in
    let cond = Option.map condition cond in
    let step = Option.map rvalue post in
    S_for {init; cond; step; body = loop_body body}
  | Statement_for_decl {decl; cond; post; body} ->
    with_scope @@ fun () ->
    let decls = declaration decl in
    List.iter (function
        | D_var {var = {v_storage = (Auto | Register); v_global = false; _}; _} -> ()
        | D_tag _ -> ()
        | _ -> error decl.p "declaration of non-variable in 'for' loop initial declaration")
      decls;
    let init = S_decl (take_pending_tags () @ decls) in
    let cond = Option.map condition cond in
    let step = Option.map rvalue post in
    S_for {init; cond; step; body = loop_body body}
  | Statement_compound items ->
    with_scope (fun () -> S_block (block_items items))
  | Statement_goto label ->
    begin match !current_func with
      | Some fn -> fn.fn_gotos <- (label.t, label.p) :: fn.fn_gotos
      | None -> assert false
    end;
    S_goto label.t
  | Statement_goto_computed e ->
    let e' = rvalue e in
    if not (Ty.is_pointer e'.ty) then
      error e.p "computed goto must be a pointer, not %s" (show_ty e'.ty);
    S_goto_computed e'
  | Statement_attribute _ -> S_skip
  | Statement_asm a -> S_asm (asm_statement a)
  | Statement_continue ->
    if not !in_loop then error loc "continue statement not within a loop";
    S_continue
  | Statement_break ->
    if not !in_loop && !current_switch = None then
      error loc "break statement not within loop or switch";
    S_break
  | Statement_return e ->
    let ret = match !current_func with
      | Some fn -> fn.fn_ret
      | None -> assert false
    in
    begin match e with
      | None ->
        if not (Ty.is_void ret) then
          warning loc "'return' with no value, in function returning non-void";
        S_return None
      | Some e ->
        let e' = rvalue e in
        if Ty.is_void ret then begin
          if not (Ty.is_void e'.ty) then
            error loc "'return' with a value, in function returning void";
          S_return (Some e')
        end else
          S_return (Some (assign_conv e.p ~what:"returning" ret e'))
    end
  | Statement_declaration d -> S_decl (declaration d)

and asm_statement (a : P.asm_statement) =
  let literals = List.map (fun (s : Ast.Defs.string_literal Ast.Defs.node) ->
      let Str_literal s = s.t in s) in
  let operand ~output (o : P.asm_operand) =
    let e = if output then expr o.t.asm_expr else rvalue o.t.asm_expr in
    if output then check_modifiable o.t.asm_expr.p e;
    { a_name = Option.map (fun (n : P.identifier) -> n.t) o.t.asm_name;
      a_constraint = literals o.t.asm_constraint; a_expr = e }
  in
  let labels = Option.map (List.map (fun (l : P.identifier) ->
      begin match !current_func with
        | Some fn -> fn.fn_gotos <- (l.t, l.p) :: fn.fn_gotos
        | None -> assert false
      end;
      l.t)) a.asm_labels
  in
  { a_qualifiers = List.map (fun (q : Ast.Defs.asm_qualifier Ast.Defs.node) ->
        match q.t with `volatile -> "volatile" | `inline -> "inline" | `goto -> "goto")
        a.asm_qualifiers;
    a_template = literals a.asm_template;
    a_outputs = Option.map (List.map (operand ~output:true)) a.asm_outputs;
    a_inputs = Option.map (List.map (operand ~output:false)) a.asm_inputs;
    a_clobbers = Option.map (List.map literals) a.asm_clobbers;
    a_labels = labels }

and in_case_range sw v =
  let cmp = if Ty.is_signed sw.sw_ty then Int64.compare else Int64.unsigned_compare in
  List.exists (fun (a, b) -> cmp a v <= 0 && cmp v b <= 0) sw.sw_ranges

and loop_body body =
  with_ref in_loop true @@ fun () ->
  with_ref current_switch None @@ fun () ->
  sub_statement body

and function_definition loc (P.Function_definition (specs, dcl, _, body)) =
  let s = declarator_spec (declaration_specifiers loc specs) dcl in
  let id, ty, vars = declarator s.base dcl in
  let fty, vars, scope = match ty.desc, vars with
    | Func f, Some (vars, scope) -> f, vars, scope
    | _ -> error id.p "'%s' is not a function declarator" id.t
  in
  begin match s.storage with
    | None | Some Extern | Some Static -> ()
    | Some _ -> error loc "invalid storage class for function '%s'" id.t
  end;
  if not (Ty.is_void fty.ret || Ty.is_complete fty.ret) then
    error id.p "return type is an incomplete type";
  let v = declare_linked id.p id.t ty (Option.value s.storage ~default:Auto) in
  if v.v_defined then error id.p "redefinition of '%s'" id.t;
  v.v_defined <- true;
  let fn = { fn_ret = fty.ret; fn_labels = Hashtbl.create 7; fn_gotos = [] } in
  let body = with_ref current_func (Some fn) @@ fun () ->
    (* the scope of parameters extends to the function body *)
    with_ref scopes (scope :: !scopes) @@ fun () ->
    List.iter (fun p ->
        if p.v_name = "" then
          error id.p "parameter name omitted"
        else if not (Ty.is_complete p.v_ty) then
          error id.p "parameter '%s' has incomplete type" p.v_name)
      vars;
    let func_name = new_var ~global:true ~storage:Static "__func__"
        (Ty.mk (Array (Ty.with_const Ty.char, Some (String.length id.t + 1)))) in
    declare_ordinary id.p "__func__" (O_var func_name);
    match body.t with
    | Statement_compound items -> S_block (block_items items)
    | _ -> assert false
  in
  List.iter (fun (label, loc) ->
      if not (Hashtbl.mem fn.fn_labels label) then
        report_error loc (Printf.sprintf "label '%s' used but not defined" label))
    (List.rev fn.fn_gotos);
  D_func {var = v; storage = Option.value s.storage ~default:Auto; spec = s.spec;
          ty; params = vars; body}

(* Builtin declarations *)

(* GNU floating types, approximated by the standard ones *)
let builtin_float_types = [
  "_Float32", Ty.float; "_Float64", Ty.double; "_Float32x", Ty.double;
  "_Float64x", Ty.ldouble; "_Float128", Ty.ldouble;
]

let builtin_typedef_names =
  "__builtin_va_list" :: List.map fst builtin_float_types

let builtins () =
  let scope = file_scope () in
  let typedef name ty =
    Hashtbl.replace scope.ordinary name (O_typedef { ty with alias = Some (name, ty.quals) })
  in
  let builtin_struct tag members =
    let t = Ty.mk (Compound { c_kind = Struct; c_tag = Some tag; c_id = fresh_id ();
                              c_layout = None; c_attrs = [] }) in
    begin match t.desc with
      | Compound c ->
        c.c_layout <- Some (layout Struct (List.map (fun (n, t) ->
            Some n, t, None, None, [], dummy_range) members))
      | _ -> assert false
    end;
    t
  in
  let void_ptr = Ty.ptr Ty.void in
  let va_list = match (!Target.current).va_list with
    | Va_char_ptr -> Ty.ptr Ty.char
    | Va_void_ptr -> void_ptr
    | Va_x86_64 ->
      let tag = builtin_struct "__va_list_tag" [
          "gp_offset", Ty.uint; "fp_offset", Ty.uint;
          "overflow_arg_area", void_ptr; "reg_save_area", void_ptr;
        ] in
      Ty.mk (Array (tag, Some 1))
    | Va_aarch64 ->
      builtin_struct "__va_list" [
        "__stack", void_ptr; "__gr_top", void_ptr; "__vr_top", void_ptr;
        "__gr_offs", Ty.int; "__vr_offs", Ty.int;
      ]
    | Va_arm -> builtin_struct "__va_list" ["__ap", void_ptr]
  in
  typedef "__builtin_va_list" va_list;
  List.iter (fun (name, ty) -> typedef name ty) builtin_float_types;
  let func name ret params variadic =
    let params = List.map (fun pty -> { pname = None; pty }) params in
    let ty = Ty.mk (Func { ret; params; proto = true; variadic }) in
    let v = new_var ~global:true ~storage:Extern name ty in
    Hashtbl.replace scope.ordinary name (O_var v)
  in
  (* va_list arguments, after adjustment *)
  let va_list = match va_list.desc with
    | Array (elt, _) -> Ty.ptr elt
    | _ -> va_list
  in
  func "__builtin_va_start" Ty.void [va_list] true;
  func "__builtin_va_end" Ty.void [va_list] false;
  func "__builtin_va_copy" Ty.void [va_list; va_list] false;
  func "__builtin_expect" Ty.long [Ty.long; Ty.long] false;
  func "__builtin_unreachable" Ty.void [] false;
  func "__builtin_trap" Ty.void [] false;
  func "__builtin_abort" Ty.void [] false

let translation_unit ?(target = Target.default) (tu : P.translation_unit)
  : program * bool =
  Target.current := target;
  scopes := [new_scope ()];
  current_func := None;
  current_switch := None;
  in_loop := false;
  pending_tags := [];
  had_errors := false;
  builtins ();
  let decls = List.concat_map (fun (d : P.top_declaration) ->
      let result = recover [] (fun () ->
          match d.t with
          | Top_declaration decl -> declaration decl
          | Top_function_definition def -> [function_definition d.p def]
          | Top_asm ss -> [D_asm (List.map (fun (s : _ Ast.Defs.node) ->
              let Ast.Defs.Str_literal s = s.t in s) ss)])
      in
      let tags = take_pending_tags () in
      tags @ result)
      tu
  in
  decls, not !had_errors
