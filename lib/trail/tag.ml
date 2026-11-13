(* Tags: a 32-bit tag carried by the values of a compartment along its data flow,
   such as the place of the source each token of TeX comes from.

   The tags are stored next to the values, in ordinary memory of the compartment
   (which the trail then backtracks like the rest):
   - a tagged variable [v] (global, static or local, or a parameter) has a
     companion [v__tag], declared next to each of its declarations;
   - a tagged parameter of a function of the compartment is followed, at the end
     of the parameters, by its tag;
   - a function whose result is tagged sets [retcon_tag_ret] before it
     returns, read right after the call;
   - a tagged field of the elements of an array of the compartment, pointed to
     by a variable [VAR] ([VAR[i].f]), has its tags in a plane,
     [retcon_tags__VAR], of the tags of the fields of each element, in
     order: the plane is reallocated wherever [VAR] is assigned, from the
     size of the allocation.
   What is tagged comes from the annotations: the variables given, the
   fields of arrays, and what receives their values through copies and
   arithmetic, found by a fixpoint over all the units of the compartment: a
   variable assigned (or initialized with) a tagged value, the parameters
   receiving tagged arguments in a direct call, the results of the
   functions returning tagged values. Only integer variables are tagged,
   and only parameters and results of the functions that are not used
   outside, nor through pointers, nor variadic.

   A store into a tagged place stores the tag of the value: the tag of the
   variable or field read, of the first tagged operand of an arithmetic
   operation, of the result of a call; or else the ambient tag, a variable
   given by the annotations (the place in the input being read, for TeX).
   [retcon_tag_of(x)], a function of the compartment, is the tag of [x]
   (outside of this pass, the ambient tag); [retcon_tag_with(x, t)] is
   [x] with the tag [t] (outside of this pass, [x]). A compound assignment or an
   increment keeps the tag. A store into a part of an element overlapping
   a tagged field gives the field the ambient tag; a copy of a whole
   element copies the tags of its fields.

   In check mode, a value that is not a copy (a result of arithmetic, a
   narrowing conversion, a value without a tag) gets a hash of its value as
   tag instead of the ambient one, and each read of a tagged place checks
   that its tag is the hash of its value (counted by the runtime): a store
   that the pass does not see (through a pointer, by a primitive) leaves a
   stale tag, a missed site.

   Annotations, one per line, # starts a comment:
   - [ambient VAR]: the ambient tag, a variable of the compartment;
   - [tagged VAR...]: integer variables of the compartment that are tagged;
   - [field VAR PATH]: the field PATH (members separated by dots) of the
     elements of the array that VAR, a pointer variable, points to is
     tagged; without PATH, the elements themselves (integers);
   - [place VAR PATH]: as [field], but the tag stored is that of the index
     of the element, where it is named (the place of a definition, for
     the table of equivalents of TeX), and reading the field gives no tag;
     [retcon_tag_at(lvalue)] is the tag of a place (or of a tagged
     variable or field);
   - [outside FUNC...]: functions of the compartment called by code that the
     pass does not see (objects linked as they are): their parameters
     and results are not tagged, to keep their types.

   A tagged variable whose address is given to a call (written through
   it, as the variables read from a format) gets a fresh tag after the
   call. *)

open Typing.Types

type annotations = {
  ambient : string;
  tagged : string list;
  (* the fields, with whether they are places *)
  fields : (string * string list * bool) list;
  outside : string list;
  (* the arrays whose planes are sparse *)
  sparse : string list;
}

let parse_annotations path =
  let ambient = ref None and tagged = ref [] and fields = ref [] and outside = ref []
  and sparse = ref [] in
  In_channel.with_open_text path In_channel.input_lines
  |> List.iteri (fun i line ->
      let line = match String.index_opt line '#' with
        | Some j -> String.sub line 0 j
        | None -> line in
      match String.split_on_char ' ' line |> List.filter (( <> ) "") with
      | [] -> ()
      | ["ambient"; v] -> ambient := Some v
      | "tagged" :: (_ :: _ as vs) -> tagged := List.rev_append vs !tagged
      | ["field"; v; p] -> fields := (v, String.split_on_char '.' p, false) :: !fields
      | ["field"; v] -> fields := (v, [], false) :: !fields
      | ["place"; v; p] -> fields := (v, String.split_on_char '.' p, true) :: !fields
      | "outside" :: (_ :: _ as fs) -> outside := List.rev_append fs !outside
      | "sparse" :: (_ :: _ as vs) -> sparse := List.rev_append vs !sparse
      | _ -> failwith (Printf.sprintf "%s:%d: invalid annotation" path (i + 1)));
  match !ambient with
  | None -> failwith (path ^ ": no ambient tag")
  | Some ambient -> { ambient; tagged = List.rev !tagged; fields = List.rev !fields;
                      outside = !outside; sparse = !sparse }

(* Helpers *)

let uint = Ty.uint
let size_t () = Ty.size_t ()
let llong = Ty.llong
let var_expr = Log.var_expr
let cast = Log.cast
let int_const ty n = Expr.mk ty (Const_int (Int64.of_int n))
let assign lv rhs = Expr.mk lv.ty (Assign (None, lv, rhs))
let comma a b = Expr.mk b.ty (Comma (a, b))
let rec commas = function
  | [] -> invalid_arg "commas"
  | [e] -> e
  | e :: l -> comma e (commas l)
let stmt_expr ty ss = Expr.mk ty (Stmt_expr ss)
let decl v init = S_decl [D_var { var = v; storage = Auto; spec = no_spec; ty = v.v_ty;
                                  init = Option.map (fun e -> I_expr e) init }]

let local name ty =
  let id = fresh_id () in
  { v_name = Printf.sprintf "%s%d" name id; v_id = id; v_ty = ty; v_storage = Auto; v_global = false;
    v_align = None; v_defined = true }

let runtime_fn = Log.runtime_fn
let plane_fn = lazy (runtime_fn "tag_plane" Log.void_ptr
                       [Log.void_ptr; Log.void_ptr; Log.void_ptr; size_t (); size_t (); size_t (); Ty.int;
                        Ty.int])
let get_fn = lazy (runtime_fn "tag_get" uint [Ty.ptr uint; llong])
let set_fn = lazy (runtime_fn "tag_set" uint [Ty.ptr uint; llong; uint])
let hash_fn = lazy (runtime_fn "tag_hash" uint [llong])
let check_fn = lazy (runtime_fn "tag_check" llong [llong; uint; Ty.ptr Ty.char])

let ret_var = lazy
  { v_name = "retcon_tag_ret"; v_id = fresh_id (); v_ty = uint; v_storage = Extern;
    v_global = true; v_align = None; v_defined = false }

let taggable_ty t = match t.desc with
  | Int _ | Enum _ -> true
  | _ -> false

let unqual t = Ty.unqual t

(* The direct callee of a call *)
let callee f = match (Boundary.strip f).e with
  | Var v when Ty.is_function v.v_ty -> Some v
  | _ -> None

(* Iteration over the expressions of statements, with the returns *)
let rec iter_expr f e =
  f e;
  let sub = iter_expr f in
  match e.e with
  | Const_int _ | Const_float _ | Enum_const _ | String _ | Var _ | Sizeof_vla _
  | Label_addr _ -> ()
  | Unop (_, a) | Incdec (_, a) | Cast {arg = a; _} | Decay a | Member (a, _) | Addr a
  | Deref a | Va_arg a -> sub a
  | Binop (_, a, b) | Assign (_, a, b) | Comma (a, b) | Index (a, b) -> sub a; sub b
  | Cond (a, b, c) -> sub a; sub b; sub c
  | Call (g, args) -> sub g; List.iter sub args
  | Compound_literal i -> iter_init f i
  | Stmt_expr ss -> List.iter (iter_stmt f (fun _ -> ())) ss

and iter_init f = function
  | I_expr e -> iter_expr f e
  | I_array l -> List.iter (fun (_, i) -> iter_init f i) l
  | I_struct l -> List.iter (fun (_, i) -> iter_init f i) l

and iter_stmt f ret s =
  let e = iter_expr f and s' = iter_stmt f ret in
  match s with
  | S_skip | S_goto _ | S_break | S_continue | S_return None | S_asm _ -> ()
  | S_expr x | S_goto_computed x -> e x
  | S_return (Some x) -> e x; ret x
  | S_decl ds -> List.iter (function
      | D_var {init = Some i; _} -> iter_init f i
      | _ -> ()) ds
  | S_block ss -> List.iter s' ss
  | S_if (c, t, el) -> e c; s' t; Option.iter s' el
  | S_while (c, b) | S_switch (c, b) | S_case (c, b) -> e c; s' b
  | S_do (b, c) -> s' b; e c
  | S_for {init; cond; step; body} ->
    s' init; Option.iter e cond; Option.iter e step; s' body
  | S_case_range (a, b, body) -> e a; e b; s' body
  | S_default b | S_label (_, b) -> s' b

(* [f] on the immediate subexpressions of [e] (and the top expressions of
   its statements) *)
let rec iter_children f e =
  match e.e with
  | Const_int _ | Const_float _ | Enum_const _ | String _ | Var _ | Sizeof_vla _
  | Label_addr _ -> ()
  | Unop (_, a) | Incdec (_, a) | Cast {arg = a; _} | Decay a | Member (a, _) | Addr a
  | Deref a | Va_arg a -> f a
  | Binop (_, a, b) | Assign (_, a, b) | Comma (a, b) | Index (a, b) -> f a; f b
  | Cond (a, b, c) -> f a; f b; f c
  | Call (g, args) -> f g; List.iter f args
  | Compound_literal i ->
    let rec go = function
      | I_expr e -> f e
      | I_array l -> List.iter (fun (_, i) -> go i) l
      | I_struct l -> List.iter (fun (_, i) -> go i) l in
    go i
  | Stmt_expr ss -> List.iter (fun s -> iter_stmt_top f s) ss

(* [f] on the top expressions of a statement *)
and iter_stmt_top f s =
  let s' = iter_stmt_top f in
  match s with
  | S_skip | S_goto _ | S_break | S_continue | S_return None | S_asm _ -> ()
  | S_expr x | S_goto_computed x | S_return (Some x) -> f x
  | S_decl ds -> List.iter (function
      | D_var {init = Some i; _} ->
        let rec go = function
          | I_expr e -> f e
          | I_array l -> List.iter (fun (_, i) -> go i) l
          | I_struct l -> List.iter (fun (_, i) -> go i) l in
        go i
      | _ -> ()) ds
  | S_block ss -> List.iter s' ss
  | S_if (c, t, el) -> f c; s' t; Option.iter s' el
  | S_while (c, b) | S_switch (c, b) | S_case (c, b) -> f c; s' b
  | S_do (b, c) -> s' b; f c
  | S_for {init; cond; step; body} -> s' init; Option.iter f cond; Option.iter f step; s' body
  | S_case_range (a, b, body) -> f a; f b; s' body
  | S_default b | S_label (_, b) -> s' b

let iter_stmt_exprs f s = iter_stmt_top f s

(* The fields: the tagged fields of the elements of arrays, by the symbol of
   the variable pointing to them *)

(* a place: the tag of a store is that of the index of the element (where
   the element is named), not that of the value *)
type field = { f_path : member list; f_offset : int; f_size : int; f_place : bool }

type base = {
  b_name : string;
  b_elt : ty;
  b_fields : field array;
  (* the plane is sparse: allocated by chunks, as they are stored into *)
  b_sparse : bool;
}

(* An access to an element of a field base, or a part of it *)
type access =
  | Exact of int      (* a tagged field *)
  | Whole             (* the whole element *)
  | Overlap of int list  (* a part overlapping these tagged fields *)
  | Other             (* a part overlapping none *)

let resolve_path elt path =
  let rec go ty off acc = function
    | [] -> List.rev acc, off, Ty.size ty
    | name :: rest ->
      match ty.desc with
      | Compound {c_layout = Some l; _} ->
        begin match List.find_opt (fun m -> m.m_name = Some name) l.members with
          | Some m when m.m_bitfield = None -> go m.m_ty (off + m.m_offset) (m :: acc) rest
          | _ -> failwith ("annotation field: no member " ^ name)
        end
      | _ -> failwith ("annotation field: not a structure before " ^ name)
  in
  let path, off, size = go elt 0 [] path in
  { f_path = path; f_offset = off; f_size = size; f_place = false }

(* The analysis *)

type loc =
  | Glob of Boundary.sym
  | Loc of int
  | Ret of Boundary.sym

type t = {
  a : annotations;
  check : bool;
  bases : (Boundary.sym, base) Hashtbl.t;
  tagged : (loc, unit) Hashtbl.t;
  (* the functions defined in the compartment, with their parameters *)
  defs : (Boundary.sym, var list) Hashtbl.t;
  (* the functions whose parameters and results may be tagged *)
  open_fns : (Boundary.sym, unit) Hashtbl.t;
  (* the global variables defined in the compartment *)
  globals : (Boundary.sym, unit) Hashtbl.t;
}

let sym = Boundary.sym_of

let loc_of_var t v =
  if not (taggable_ty v.v_ty) || v.v_ty.quals.volatile || v.v_ty.quals.atomic
     || v.v_name = t.a.ambient || Log.is_runtime v.v_name then None
  else if v.v_global then
    (if Hashtbl.mem t.globals (sym v) then Some (Glob (sym v)) else None)
  else Some (Loc v.v_id)

let is_tagged t l = Hashtbl.mem t.tagged l

let var_tagged t v = match loc_of_var t v with
  | Some l -> is_tagged t l
  | None -> false

(* [e], an access to an element of a field base: the base, the index, the
   access, and how to rebuild it with another index *)
let rec decompose t e = match e.e with
  | Member (a, m) ->
    begin match decompose_parts t a with
      | Some (b, i, off, rebuild, elt) ->
        let off = off + m.m_offset in
        Some (b, i, off, (fun i' -> { e with e = Member (rebuild i', m) }), elt)
      | None -> None
    end
  | Index _ -> decompose_parts t e
  | _ -> None

and decompose_parts t e = match e.e with
  | Member _ -> decompose t e
  | Index (a, i) ->
    begin match (Boundary.strip a).e with
      | Var v when v.v_global ->
        begin match Hashtbl.find_opt t.bases (sym v) with
          (* the type of the elements in this unit: each unit has its own
             types *)
          | Some b when (match (unqual e.ty).desc, v.v_ty.desc with
              | Compound c, Ptr { desc = Compound c'; _ } -> c.c_id = c'.c_id
              | _, Ptr e' -> Ty.is_integer (unqual e.ty) && Ty.is_integer e'
                             && Ty.size (unqual e.ty) = Ty.size e'
              | _ -> false) ->
            let elt i' = { e with e = Index (a, i') } in
            Some (b, i, 0, elt, elt)
          | _ -> None
        end
      | _ -> None
    end
  | _ -> None

let access b off e =
  let size = match Ty.size e.ty with n -> n | exception Ty.Incomplete -> 0 in
  let bitfield = match e.e with Member (_, m) -> m.m_bitfield <> None | _ -> false in
  (* an element that is itself a field (of an array of integers) *)
  let whole_field = Array.exists (fun f -> f.f_offset = 0 && f.f_size = Ty.size b.b_elt) b.b_fields in
  if off = 0 && size = Ty.size b.b_elt && not whole_field then Whole
  else begin
    let over = ref [] and exact = ref None in
    Array.iteri (fun k f ->
        if not bitfield && f.f_offset = off && f.f_size = size then exact := Some k
        else if off < f.f_offset + f.f_size && f.f_offset < off + size then over := k :: !over)
      b.b_fields;
    match !exact with
    | Some k -> Exact k
    | None when !over <> [] -> Overlap (List.rev !over)
    | None -> Other
  end

let field_access t e = match decompose t e with
  | Some (b, i, off, rebuild, elt) -> Some (b, i, access b off e, rebuild, elt)
  | None -> None

(* Whether the value of [e] may have a tag of its own *)
let rec carries t e = match e.e with
  | Var v -> var_tagged t v
  | Member _ | Index _ ->
    (match field_access t e with
     | Some (b, _, Exact k, _, _) -> not b.b_fields.(k).f_place
     | _ -> false)
  | Cast {arg = a; _} | Unop ((Neg | Plus | Bitnot), a) -> carries t a
  | Binop ((Add | Sub | Mul | Div | Mod | Shl | Shr | Band | Bor | Bxor), a, b) ->
    carries t a || carries t b
  | Comma (_, b) -> carries t b
  | Cond (_, a, b) -> carries t a || carries t b
  | Assign (_, lv, _) | Incdec (_, lv) -> carries t lv
  | Call (f, _) ->
    begin match callee f with
      | Some v -> is_tagged t (Ret (sym v))
      | None -> false
    end
  | _ -> false

let mark t l changed =
  if not (is_tagged t l) then (Hashtbl.replace t.tagged l (); changed := true)

(* Over the programs of the compartment: [expr] on each expression of the
   bodies, [ret f e] on each value [e] returned by the function [f], [init
   v e] on each variable [v] initialized with [e] *)
let iter_programs (programs : program list) ~expr ~ret ~init =
  let init_decls = List.iter (function
      | D_var {var; init = Some (I_expr e); _} -> init var e
      | _ -> ()) in
  let rec decls s = match s with
    | S_decl ds -> init_decls ds
    | S_block ss -> List.iter decls ss
    | S_if (_, a, b) -> decls a; Option.iter decls b
    | S_while (_, b) | S_do (b, _) | S_switch (_, b) | S_case (_, b)
    | S_case_range (_, _, b) | S_default b | S_label (_, b) -> decls b
    | S_for {init; body; _} -> decls init; decls body
    | _ -> () in
  List.iter (List.iter (function
      | D_func {var; body; _} ->
        iter_stmt expr (ret (sym var)) body;
        decls body
      | D_var {var; init = Some (I_expr e); _} -> init var e
      | _ -> ())) programs

(* The parameters of a direct call of an open function, with their
   arguments *)
let call_params t f args =
  match callee f with
  | Some v when Hashtbl.mem t.open_fns (sym v) ->
    (try List.combine (Hashtbl.find t.defs (sym v)) args with Invalid_argument _ -> [])
  | _ -> []

(* The fixpoint of the tagged places over the programs of the compartment *)
let infer t (programs : program list) =
  let changed = ref true in
  let flow lv rhs =
    match lv.e with
    | Var v when carries t rhs ->
      Option.iter (fun l -> mark t l changed) (loc_of_var t v)
    | _ -> () in
  let expr e = match e.e with
    | Assign (None, lv, rhs) -> flow lv rhs
    | Call (f, args) -> List.iter (fun (p, a) -> flow (var_expr p) a) (call_params t f args)
    | _ -> () in
  let ret f e = if Hashtbl.mem t.open_fns f && carries t e then mark t (Ret f) changed in
  while !changed do
    changed := false;
    iter_programs programs ~expr ~ret ~init:(fun v e -> flow (var_expr v) e)
  done

(* The tagged places whose tags [e] may carry, as in [carries] (the tags of
   fields are not places of the analysis) *)
let rec sources t e acc = match e.e with
  | Var v ->
    (match loc_of_var t v with Some l when is_tagged t l -> l :: acc | _ -> acc)
  | Cast {arg = a; _} | Unop ((Neg | Plus | Bitnot), a) -> sources t a acc
  | Binop ((Add | Sub | Mul | Div | Mod | Shl | Shr | Band | Bor | Bxor), a, b) ->
    sources t a (sources t b acc)
  | Comma (_, b) -> sources t b acc
  | Cond (_, a, b) -> sources t a (sources t b acc)
  | Assign (_, lv, _) | Incdec (_, lv) -> sources t lv acc
  | Call (f, _) ->
    (match callee f with
     | Some v when is_tagged t (Ret (sym v)) -> Ret (sym v) :: acc
     | _ -> acc)
  | _ -> acc

(* Only the tags that may be used are kept: those of the places from which
   a tag flows to a use (a store into a tagged field, the index of a store
   into a place, an argument of retcon_tag_of), or of the variables
   annotated as tagged. The others (the pointers read from a field that
   also holds tokens) cost without being seen. *)
let prune t (programs : program list) =
  let into = Hashtbl.create 997 and live = Hashtbl.create 997 and work = ref [] in
  let use l =
    if is_tagged t l && not (Hashtbl.mem live l) then (Hashtbl.replace live l (); work := l :: !work) in
  let uses e = List.iter use (sources t e []) in
  let edge l e = if is_tagged t l then List.iter (fun s -> Hashtbl.add into l s) (sources t e []) in
  let flow lv rhs = match lv.e with
    | Var v -> Option.iter (fun l -> edge l rhs) (loc_of_var t v)
    | _ -> () in
  let expr e = match e.e with
    | Assign (None, lv, rhs) ->
      flow lv rhs;
      (match field_access t lv with
       | Some (b, i, Exact k, _, _) -> if b.b_fields.(k).f_place then uses i else uses rhs
       | _ -> ())
    | Call (f, args) ->
      (match callee f with
       | Some v when v.v_name = "retcon_tag_of" -> List.iter uses args
       | _ -> List.iter (fun (p, a) -> flow (var_expr p) a) (call_params t f args))
    | _ -> () in
  iter_programs programs ~expr ~ret:(fun f e -> edge (Ret f) e)
    ~init:(fun v e -> flow (var_expr v) e);
  Hashtbl.iter (fun l () -> match l with
      | Glob (Boundary.Ext n) when List.mem n t.a.tagged -> use l
      | _ -> ()) t.tagged;
  while !work <> [] do
    let l = List.hd !work in
    work := List.tl !work;
    List.iter use (Hashtbl.find_all into l)
  done;
  let dead = Hashtbl.fold (fun l () acc -> if Hashtbl.mem live l then acc else l :: acc) t.tagged [] in
  List.iter (Hashtbl.remove t.tagged) dead

(* The names of the variables and functions that [programs] use *)
let referenced_names (programs : program list) =
  let names = Hashtbl.create 997 in
  let rec go e = (match e.e with
      | Var v -> Hashtbl.replace names v.v_name ()
      | _ -> ()); iter_children go e in
  List.iter (List.iter (function
      | D_func {body; _} -> iter_stmt_exprs go body
      | D_var {init = Some i; _} -> iter_init go i
      | _ -> ())) programs;
  Hashtbl.fold (fun n () acc -> n :: acc) names []

(* The analysis of the compartment, given the programs of its units and the
   names used by the outside *)
let analyze ~check (a : annotations) (programs : program list) ~outside_names =
  let t = { a; check; bases = Hashtbl.create 7; tagged = Hashtbl.create 97;
            defs = Hashtbl.create 997; open_fns = Hashtbl.create 997;
            globals = Hashtbl.create 997 } in
  List.iter (List.iter (function
      | D_func {var; params; _} -> Hashtbl.replace t.defs (sym var) params
      | D_var {var; storage; init; _}
        when not (Ty.is_function var.v_ty) && (storage <> Extern || init <> None) ->
        Hashtbl.replace t.globals (sym var) ()
      | _ -> ())) programs;
  let outside_names = let h = Hashtbl.create 997 in
    List.iter (fun n -> Hashtbl.replace h n ()) (outside_names @ a.outside); h in
  let addressed = Hashtbl.create 97 in
  (* the functions used other than as the callee of a call *)
  let rec refs e = match e.e with
    | Var v when Ty.is_function v.v_ty -> Hashtbl.replace addressed (sym v) ()
    | Call (f, args) ->
      if callee f = None then refs f;
      List.iter refs args
    | _ -> iter_children refs e in
  List.iter (List.iter (function
      | D_func {body; _} -> iter_stmt_exprs refs body
      | D_var {init = Some i; _} -> iter_init refs i
      | _ -> ())) programs;
  Hashtbl.iter (fun s params ->
      let name = match s with Boundary.Ext n -> Some n | Int _ -> None in
      let outside = match name with Some n -> Hashtbl.mem outside_names n | None -> false in
      if not (Hashtbl.mem addressed s) && not outside then
        Hashtbl.replace t.open_fns s ()
      else ignore params) t.defs;
  (* prototypes: only the functions with a prototype, not variadic *)
  List.iter (List.iter (function
      | D_func {var; _} | D_var {var; _} when Ty.is_function var.v_ty ->
        (match var.v_ty.desc with
         | Func f when f.proto && not f.variadic -> ()
         | _ -> Hashtbl.remove t.open_fns (sym var))
      | _ -> ())) programs;
  (* the annotated variables and fields *)
  let by_name = Hashtbl.create 997 in
  List.iter (List.iter (function
      | D_var {var; _} when var.v_global && not (Ty.is_function var.v_ty) ->
        Hashtbl.replace by_name var.v_name var
      | _ -> ())) programs;
  let find directive name =
    match Hashtbl.find_opt by_name name with
    | Some v -> v
    | None -> failwith (Printf.sprintf "annotation %s %s: not a variable of the compartment"
                          directive name) in
  ignore (find "ambient" a.ambient);
  List.iter (fun name ->
      let v = find "tagged" name in
      match loc_of_var t v with
      | Some l -> Hashtbl.replace t.tagged l ()
      | None ->
        failwith (Printf.sprintf "annotation tagged %s: not an integer variable of the compartment (defined: %b)"
                    name (Hashtbl.mem t.globals (sym v))))
    a.tagged;
  List.iter (fun (name, path, place) ->
      let v = find "field" name in
      let elt = match v.v_ty.desc with
        | Ptr e -> e
        | _ -> failwith ("annotation field " ^ name ^ ": not a pointer") in
      let f = { (resolve_path elt path) with f_place = place } in
      let b = match Hashtbl.find_opt t.bases (sym v) with
        | Some b -> b
        | None -> { b_name = name; b_elt = elt; b_fields = [||];
                    b_sparse = List.mem name a.sparse } in
      Hashtbl.replace t.bases (sym v) { b with b_fields = Array.append b.b_fields [|f|] })
    a.fields;
  infer t programs;
  prune t programs;
  t

let report oc t =
  let n p = Hashtbl.fold (fun l () acc -> if p l then acc + 1 else acc) t.tagged 0 in
  Printf.fprintf oc "\nTags: %d global variables, %d local variables and parameters, %d results; fields:%s\n"
    (n (function Glob _ -> true | _ -> false)) (n (function Loc _ -> true | _ -> false))
    (n (function Ret _ -> true | _ -> false))
    (Hashtbl.fold (fun _ b acc -> acc ^ " " ^ b.b_name ^ "(" ^
                                  string_of_int (Array.length b.b_fields) ^ ")") t.bases "");
  let globals = Hashtbl.fold (fun l () acc -> match l with
      | Glob (Boundary.Ext n) -> n :: acc
      | _ -> acc) t.tagged [] |> List.sort compare in
  Printf.fprintf oc "  tagged globals: %s\n" (String.concat " " globals)

(* The transformation *)

(* Companion variables *)
let companions : (string * string * [`E of string | `I of int], var) Hashtbl.t = Hashtbl.create 97

let companion ~suffix ~prefix ty v =
  let key = (prefix, suffix, (match sym v with Boundary.Ext n -> `E n | Int i -> `I i)) in
  match Hashtbl.find_opt companions key with
  | Some c -> c
  | None ->
    let c = { v with v_name = prefix ^ v.v_name ^ suffix; v_id = fresh_id (); v_ty = ty;
                     v_defined = false } in
    Hashtbl.add companions key c;
    c

let shadow v = companion ~prefix:"" ~suffix:"__tag" uint v
let plane_var v = companion ~prefix:"retcon_tags__" ~suffix:"" (Ty.ptr uint) v

(* per function *)
type ctx = {
  ambient : var;
  temps : var list ref;
  fsym : Boundary.sym option;
  bases_vars : (Boundary.sym, var) Hashtbl.t;  (* the variables of the bases in this unit *)
  (* in the arguments of a primitive: no checks *)
  nocheck : bool ref;
  fname : string;
}

let temp ctx ty =
  let v = local "retcon_tag_t" (unqual ty) in
  ctx.temps := v :: !(ctx.temps);
  v

let ambient ctx = var_expr ctx.ambient

let hash v = Boundary.call_of (Lazy.force hash_fn) [cast llong v] uint

(* the tag of a value without one *)
let fresh t ctx value = if t.check then hash value else ambient ctx

let tag_or t ctx tag value = match tag with
  | Some x -> x
  | None -> fresh t ctx value

(* the tag of field k of the element of index i of base b: read, or
   stored (a chunk of a sparse plane is made by a store of a tag other than
   zero) *)
let plane_index ctx b bsym i k =
  let pv = match Hashtbl.find_opt ctx.bases_vars bsym with
    | Some v -> plane_var v
    | None -> assert false in
  let n = Array.length b.b_fields in
  let idx = if n = 1 then cast llong i
    else Expr.mk llong (Binop (Add, Expr.mk llong (Binop (Mul, cast llong i, int_const llong n)),
                               int_const llong k)) in
  pv, idx

let plane_lv ctx b bsym i k =
  let pv, idx = plane_index ctx b bsym i k in
  if b.b_sparse then Boundary.call_of (Lazy.force get_fn) [var_expr pv; idx] uint
  else Expr.mk uint (Index (var_expr pv, idx))

let plane_store ctx b bsym i k x =
  let pv, idx = plane_index ctx b bsym i k in
  if b.b_sparse then Boundary.call_of (Lazy.force set_fn) [var_expr pv; idx; x] uint
  else assign (Expr.mk uint (Index (var_expr pv, idx))) x

let base_sym t (b : base) =
  Hashtbl.fold (fun s b' acc -> if b' == b then Some s else acc) t.bases None |> Option.get

(* [i], an index, made pure by a temporary: the prelude assigning it, and
   the pure index *)
let capture ctx i =
  if Log.pure i then [], i
  else
    let v = temp ctx i.ty in
    [assign (var_expr v) i], var_expr v

let field_read b e k =
  List.fold_left (fun acc m -> Expr.mk m.m_ty (Member (acc, m))) e b.b_fields.(k).f_path

(* [tr t ctx ~lv e]: [e] transformed, and the tag of its value, an
   expression to evaluate after it; [lv] when [e] is used as an lvalue *)
let rec tr t ctx ?(lv = false) e : expr * expr option =
  let sub e = fst (tr t ctx e) in
  let checked e' tag =
    if t.check && not lv && not !(ctx.nocheck) then
      let what = match e.e with
        | Var v -> v.v_name
        | _ -> (match field_access t e with
            | Some (b, _, Exact k, _, _) ->
              b.b_name ^ "." ^ String.concat "." (List.map (fun m ->
                  Option.value m.m_name ~default:"?") b.b_fields.(k).f_path)
            | _ -> "?") in
      let site = Printf.sprintf "%s: %s" ctx.fname what in
      let str = Expr.mk (Ty.mk (Array (Ty.char, Some (String.length site + 1))))
          (String (Narrow, List.init (String.length site) (fun i -> Char.code site.[i]))) in
      (* the tag is read after the value, whose index it may use *)
      let v = local "retcon_tag_c" llong in
      cast e.ty (stmt_expr llong
                   [decl v (Some (cast llong e'));
                    S_expr (Boundary.call_of (Lazy.force check_fn)
                              [var_expr v; tag; Expr.mk (Ty.ptr Ty.char) (Decay str)] llong)])
    else e' in
  match e.e with
  | Var v when var_tagged t v ->
    let tag = var_expr (shadow v) in
    checked e (tag), Some tag
  | Member _ | Index _ when (match field_access t e with Some _ -> true | None -> false) ->
    let b, i, acc, rebuild, _ = Option.get (field_access t e) in
    let i' = sub i in
    begin match acc with
      | Exact k when b.b_fields.(k).f_place -> rebuild i', None
      | Exact k ->
        let pre, i'' = capture ctx i' in
        let e' = rebuild (match pre with [] -> i'' | p -> commas (p @ [i''])) in
        let tag = plane_lv ctx b (base_sym t b) i'' k in
        checked e' tag, Some tag
      | _ -> rebuild i', None
    end
  | Member (a, m) -> { e with e = Member (fst (tr t ctx ~lv:true a), m) }, None
  | Index (a, i) -> { e with e = Index (sub a, sub i) }, None
  | Cast c ->
    let a, ta = tr t ctx c.arg in
    let ta = if t.check && (match Ty.size e.ty with
        | n -> n < 4 && n < Ty.size c.arg.ty
        | exception Ty.Incomplete -> true) then None else ta in
    { e with e = Cast { c with arg = a } }, ta
  | Unop (op, a) ->
    let a', ta = tr t ctx a in
    let tag = match op with
      | Plus -> ta
      | (Neg | Bitnot) when not t.check -> ta
      | _ -> None in
    { e with e = Unop (op, a') }, tag
  | Binop (op, a, b) ->
    let a', ta = tr t ctx a and b', tb = tr t ctx b in
    let tag = match op with
      | (Add | Sub | Mul | Div | Mod | Shl | Shr | Band | Bor | Bxor) when not t.check ->
        (match ta with Some _ -> ta | None -> tb)
      | _ -> None in
    { e with e = Binop (op, a', b') }, tag
  | Comma (a, b) ->
    let b', tb = tr t ctx b in
    { e with e = Comma (sub a, b') }, tb
  | Cond (c, a, b) ->
    let c' = sub c in
    let a', ta = tr t ctx a and b', tb = tr t ctx b in
    if ta = None && tb = None then { e with e = Cond (c', a', b') }, None
    else begin
      let pre, c'' = capture ctx c' in
      let e' = { e with e = Cond ((match pre with [] -> c'' | p -> commas (p @ [c''])), a', b') } in
      let tag = Expr.mk uint (Cond (c'', tag_or t ctx ta a', tag_or t ctx tb b')) in
      e', Some tag
    end
  | Assign (None, l, rhs) -> store t ctx e l rhs
  | Assign (Some op, l, rhs) ->
    let pre, l', tl = place t ctx l in
    let e' = { e with e = Assign (Some op, l', sub rhs) } in
    with_pre pre (update t ctx e' l l' tl)
  | Incdec (op, l) ->
    let pre, l', tl = place t ctx l in
    let e' = { e with e = Incdec (op, l') } in
    with_pre pre (update t ctx e' l l' tl)
  | Addr a -> { e with e = Addr (fst (tr t ctx ~lv:true a)) }, None
  | Call (f, args) -> call t ctx e f args
  | Decay a -> { e with e = Decay (fst (tr t ctx ~lv:true a)) }, None
  | Deref a -> { e with e = Deref (sub a) }, None
  | Stmt_expr ss -> { e with e = Stmt_expr (List.map (stmt t ctx) ss) }, None
  | Compound_literal i -> { e with e = Compound_literal (init t ctx i) }, None
  | Va_arg a -> { e with e = Va_arg (sub a) }, None
  | Var _ | Const_int _ | Const_float _ | Enum_const _ | String _ | Sizeof_vla _
  | Label_addr _ -> e, None

(* The place [l] of an update: the prelude capturing the index of an
   element, the place, its tag *)
and place t ctx l =
  match field_access t l with
  | Some (b, i, acc, rebuild, _) ->
    let pre, i' = capture ctx (fst (tr t ctx i)) in
    let tag = match acc with
      | Exact k -> Some (plane_lv ctx b (base_sym t b) i' k)
      | _ -> None in
    pre, rebuild i', tag
  | None -> let l', tl = tr t ctx ~lv:true l in [], l', tl

and with_pre pre (e, tag) = match pre with
  | [] -> e, tag
  | p -> commas (p @ [e]), tag

(* A compound assignment or an increment [e'] of [l]: in check mode, the
   new value is hashed *)
and update t _ctx e' _l l' tl =
  match tl with
  | Some tag when t.check ->
    (* the place is pure: the operand of an increment of a tagged place *)
    if not (Log.pure l') then e', tl
    else
      let v = local "retcon_tag_v" (unqual e'.ty) in
      stmt_expr v.v_ty [decl v (Some e'); S_expr (assign tag (hash l'));
                        S_expr (var_expr v)], tl
  | _ -> e', tl

and store t ctx e l rhs =
  let rhs', trhs = tr t ctx rhs in
  let plain () = { e with e = Assign (None, fst (tr t ctx ~lv:true l), rhs') }, None in
  (* a store of [rhs'] into [l'], with the tag stores [tags] (given the
     stored value) after it: the stores into a plane are not logged, the
     trail logs the tags of an element with its words (retcon_trail.h), so
     they follow the store into the element. A tagged variable gets its
     tag before (its shadow is logged on its own). *)
  let general ?(before = false) pre l' tags tags_after =
    let ty = unqual l.ty in
    if Log.pure rhs' && not t.check && tags_after = [] then
      let x = { e with e = Assign (None, l', rhs') } in
      if before then commas (pre @ tags (fun () -> rhs') @ [x])
      else
        match tags (fun () -> rhs') with
        | [] -> commas (pre @ [x])
        | ts -> commas (pre @ [x] @ ts @ [cast l.ty rhs'])
    else
      let v = local "retcon_tag_v" ty in
      let value () = var_expr v in
      let store = [S_expr { e with e = Assign (None, l', value ()) }] in
      let ts = List.map (fun x -> S_expr x) (tags value) in
      stmt_expr ty (List.map (fun x -> S_expr x) pre
                    @ [decl v (Some rhs')]
                    @ (if before then ts @ store else store @ ts)
                    @ List.map (fun x -> S_expr x) tags_after
                    @ [S_expr (value ())]) in
  match l.e with
  | Var v when var_tagged t v ->
    let tag = var_expr (shadow v) in
    general ~before:true [] l (fun value -> [assign tag (tag_or t ctx trhs (cast l.ty (value ())))]) [],
    Some tag
  | Var v when v.v_global && Hashtbl.mem t.bases (sym v) -> allocation t ctx e v rhs', None
  | Member _ | Index _ ->
    begin match field_access t l with
      | None -> plain ()
      | Some (b, i, acc, rebuild, elt) ->
        let bs = base_sym t b in
        let i0, ti = tr t ctx i in
        let pre, i' = capture ctx i0 in
        let l' = rebuild i' in
        begin match acc with
          | Exact k when b.b_fields.(k).f_place ->
            (* the tag of the index *)
            general pre l' (fun _ -> [plane_store ctx b bs i' k (tag_or t ctx ti i')]) [], None
          | Other ->
            let x = { e with e = Assign (None, l', rhs') } in
            (match pre with [] -> x | p -> commas (p @ [x])), None
          | Exact k ->
            general pre l' (fun value -> [plane_store ctx b bs i' k (tag_or t ctx trhs (cast l.ty (value ())))]) [],
            Some (plane_lv ctx b bs i' k)
          | Overlap ks ->
            if t.check then
              general pre l' (fun _ -> [])
                (List.map (fun k -> plane_store ctx b bs i' k (hash (field_read b (elt i') k))) ks),
              None
            else
              general pre l' (fun _ -> List.map (fun k -> plane_store ctx b bs i' k (ambient ctx)) ks)
                [], None
          | Whole ->
            let ks = List.init (Array.length b.b_fields) Fun.id in
            begin match field_access t rhs with
              | Some (b', j, Whole, rebuild', _) ->
                (* a copy of an element: the tags of the fields of the same
                   place (in check mode, the hash of a value from a place) *)
                let bs' = base_sym t b' in
                let pre', j' = capture ctx (fst (tr t ctx j)) in
                let rhs'' = rebuild' j' in
                let source k =
                  let f = b.b_fields.(k) in
                  let found = ref None in
                  Array.iteri (fun k' f' ->
                      if f'.f_offset = f.f_offset && f'.f_size = f.f_size then found := Some (k', f'))
                    b'.b_fields;
                  match !found with
                  | Some (k', f') when not (t.check && f'.f_place && not f.f_place) ->
                    `Copy (plane_lv ctx b' bs' j' k')
                  | _ -> `Fresh in
                let copies = List.filter_map (fun k -> match source k with
                    | `Copy x -> Some (plane_store ctx b bs i' k x)
                    | `Fresh -> None) ks in
                let fresh = List.filter_map (fun k -> match source k with
                    | `Copy _ -> None
                    | `Fresh ->
                      Some (plane_store ctx b bs i' k
                              (if t.check then hash (field_read b (elt i') k) else ambient ctx))) ks in
                (* the tags copied after the element (read from the
                   plane of the source, which the store does not change
                   unless it is the same element) *)
                commas (pre @ pre' @ [{ e with e = Assign (None, l', rhs'') }] @ copies @ fresh
                        @ (if copies = [] && fresh = [] then [] else [rebuild i'])), None
              | _ when t.check ->
                general pre l' (fun _ -> [])
                  (List.map (fun k -> plane_store ctx b bs i' k (hash (field_read b (elt i') k))) ks),
                None
              | _ ->
                general pre l' (fun _ -> List.map (fun k -> plane_store ctx b bs i' k (ambient ctx)) ks)
                  [], None
            end
        end
    end
  | _ -> plain ()

(* [v = rhs'], [v] a base: the plane follows the allocation *)
and allocation t ctx e v rhs' =
  let b = Hashtbl.find t.bases (sym v) in
  let fail () = failwith (Printf.sprintf "the assignment of %s: not an allocation" v.v_name) in
  let rec strip_casts x = match x.e with
    | Cast {arg; _} -> strip_casts arg
    | _ -> x in
  let rec rebuild x c = match x.e with
    | Cast cc -> { x with e = Cast { cc with arg = rebuild cc.arg c } }
    | _ -> c in
  let s = size_t () in
  let call = strip_casts rhs' in
  let pre, bytes, call', keep =
    match call.e with
    | Const_int 0L -> [], int_const s 0, call, 0
    | Call (f, args) ->
      let name = match callee f with Some fv -> fv.v_name | None -> fail () in
      let name = if String.starts_with ~prefix:Log.prefix name
        then String.sub name (String.length Log.prefix) (String.length name - String.length Log.prefix)
        else name in
      let sized a = let n = local "retcon_tag_n" s in decl n (Some (cast s a)), var_expr n in
      begin match name, args with
        (* kpathsea's (web2c, LuaTeX) exit on failure: the same sizes *)
        | ("malloc" | "xmalloc"), [n] ->
          let d, n = sized n in [d], n, { call with e = Call (f, [n]) }, 0
        | ("calloc" | "xcalloc"), [n; m] ->
          let d, n = sized n and d', m = sized m in
          [d; d'], Expr.mk s (Binop (Mul, n, m)), { call with e = Call (f, [n; m]) }, 0
        | ("realloc" | "xrealloc"), [p; n] ->
          let d, n = sized n in [d], n, { call with e = Call (f, [p; n]) }, 1
        | _ -> fail ()
      end
    | _ -> fail () in
  let pv = plane_var v in
  let plane = cast pv.v_ty (Boundary.call_of (Lazy.force plane_fn)
                              [cast Log.void_ptr (Log.addr (var_expr pv));
                               cast Log.void_ptr (var_expr pv); cast Log.void_ptr (var_expr v);
                               bytes; Log.size_of b.b_elt;
                               int_const s (Array.length b.b_fields); int_const Ty.int keep;
                               int_const Ty.int (if b.b_sparse then 1 else 0)]
                              Log.void_ptr) in
  ignore ctx;
  stmt_expr (unqual v.v_ty)
    (pre @ [S_expr { e with e = Assign (None, var_expr v, rebuild rhs' call') };
            S_expr (assign (var_expr pv) plane);
            S_expr (var_expr v)])

(* A call: the tagged variables whose addresses it is given (written
   through them) get fresh tags after it *)
and call t ctx e f args =
  let written = List.filter_map (fun a -> match (Boundary.strip a).e with
      | Addr { e = Var v; _ } when var_tagged t v -> Some v
      | Cast { arg = { e = Addr { e = Var v; _ }; _ }; _ } when var_tagged t v -> Some v
      | _ -> None) args in
  let c, tag = call_ t ctx e f args in
  if written = [] then c, tag
  else begin
    let fresh_tags = List.map (fun v ->
        S_expr (assign (var_expr (shadow v)) (fresh t ctx (var_expr v)))) written in
    if Ty.is_void e.ty then stmt_expr e.ty (S_expr c :: fresh_tags), tag
    else
      let r = local "retcon_tag_r" (unqual e.ty) in
      stmt_expr r.v_ty (decl r (Some c) :: fresh_tags @ [S_expr (var_expr r)]), tag
  end

and call_ t ctx e f args =
  match callee f with
  | Some v when v.v_name = "retcon_tag_at" ->
    (* the tag stored for a place: a variable, or a field of an element *)
    begin match args with
      | [a] ->
        let rec lvalue x = match x.e with Cast {arg; _} -> lvalue arg | _ -> x in
        let l = lvalue a in
        let tag = match l.e with
          | Var v when var_tagged t v -> Some (var_expr (shadow v))
          | Member _ | Index _ ->
            (match field_access t l with
             | Some (b, i, Exact k, _, _) ->
               let pre, i' = capture ctx (fst (tr t ctx i)) in
               let x = plane_lv ctx b (base_sym t b) i' k in
               Some (match pre with [] -> x | p -> commas (p @ [x]))
             | _ -> None)
          | _ -> None in
        cast e.ty (Option.value tag ~default:(int_const uint 0)), None
      | _ -> failwith "retcon_tag_at: one argument"
    end
  | Some v when v.v_name = "retcon_tag_with" ->
    (* the value, then the tag, each evaluated once; in check mode, the
       hash of the value (what the reads check) *)
    begin match args with
      | [a; b] ->
        let a', _ = tr t ctx a in
        let b', _ = tr t ctx b in
        let r = local "retcon_tag_r" (unqual e.ty) in
        let tv = temp ctx uint in
        stmt_expr r.v_ty [decl r (Some a'); S_expr (assign (var_expr tv) (cast uint b'));
                          S_expr (var_expr r)],
        Some (if t.check then hash (var_expr r) else var_expr tv)
      | _ -> failwith "retcon_tag_with: two arguments"
    end
  | Some v when v.v_name = "retcon_tag_of" ->
    begin match args with
      | [a] ->
        let a', ta = tr t ctx a in
        let tag = tag_or t ctx ta a' in
        (if Log.pure a' then cast e.ty tag else comma a' (cast e.ty tag)), None
      | _ -> failwith "retcon_tag_of: one argument"
    end
  | Some v when Hashtbl.mem t.open_fns (sym v) && Hashtbl.mem t.defs (sym v)
                && List.length (Hashtbl.find t.defs (sym v)) = List.length args ->
    let params = Hashtbl.find t.defs (sym v) in
    let tagged_params = List.map (var_tagged t) params in
    let ret = is_tagged t (Ret (sym v)) in
    if not ret && not (List.mem true tagged_params) then
      { e with e = Call (f, List.map (fun a -> fst (tr t ctx a)) args) }, None
    else begin
      let args' = List.map (tr t ctx) args in
      let all_pure = List.for_all (fun (a, _) -> Log.pure a) args' in
      let pre, vals = if all_pure then [], List.map fst args'
        else
          let l = List.map2 (fun (a, _) p ->
              let x = local "retcon_tag_a" (unqual p.v_ty) in
              decl x (Some a), var_expr x) args' params in
          List.map fst l, List.map snd l in
      let tags = List.concat (List.map2 (fun ((_, ta), x) (p, tagged) ->
          if tagged then [tag_or t ctx ta (cast p.v_ty x)] else [])
          (List.combine args' vals) (List.combine params tagged_params)) in
      let c = { e with e = Call (f, vals @ tags) } in
      if not ret then
        (if pre = [] then c else stmt_expr e.ty (pre @ [S_expr c])), None
      else begin
        let tv = temp ctx uint in
        let r = local "retcon_tag_r" (unqual e.ty) in
        stmt_expr r.v_ty (pre @ [decl r (Some c);
                                 S_expr (assign (var_expr tv) (var_expr (Lazy.force ret_var)));
                                 S_expr (var_expr r)]),
        Some (var_expr tv)
      end
    end
  | c ->
    (* the arguments of a primitive are not checked: the trail needs the
       sizes of the buffers it writes without side effects *)
    let prim = match c with Some v -> not (Hashtbl.mem t.defs (sym v)) | None -> false in
    let saved = !(ctx.nocheck) in
    let args = List.map (fun a ->
        ctx.nocheck := saved || prim;
        let a' = fst (tr t ctx a) in
        ctx.nocheck := saved;
        a') args in
    { e with e = Call (fst (tr t ctx ~lv:true f), args) }, None

and init t ctx = function
  | I_expr e -> I_expr (fst (tr t ctx e))
  | I_array l -> I_array (List.map (fun (i, x) -> i, init t ctx x) l)
  | I_struct l -> I_struct (List.map (fun (m, x) -> m, init t ctx x) l)

and decls t ctx ds =
  List.concat_map (function
      | D_var ({var; init = i; storage; _} as d) when var_tagged t var ->
        let s = shadow var in
        begin match i with
          | Some (I_expr x) when not var.v_global ->
            let x', tx = tr t ctx x in
            [D_var { d with init = Some (I_expr x') };
             D_var { var = s; storage; spec = no_spec; ty = s.v_ty;
                     init = Some (I_expr (tag_or t ctx tx (var_expr var))) }]
          | _ ->
            let i' = Option.map (init t ctx) i in
            [D_var { d with init = i' };
             D_var { var = s; storage; spec = no_spec; ty = s.v_ty;
                     init = if var.v_global then None else Some (I_expr (int_const uint 0)) }]
        end
      | D_var d -> [D_var { d with init = Option.map (init t ctx) d.init }]
      | d -> [d]) ds

and stmt t ctx s =
  let e x = fst (tr t ctx x) and s' = stmt t ctx in
  match s with
  | S_skip | S_goto _ | S_break | S_continue | S_return None | S_asm _ -> s
  | S_expr x -> S_expr (e x)
  | S_return (Some x) ->
    begin match ctx.fsym with
      | Some fs when is_tagged t (Ret fs) ->
        let x', tx = tr t ctx x in
        let rv = var_expr (Lazy.force ret_var) in
        if Log.pure x' && not t.check then
          S_return (Some (comma (assign rv (tag_or t ctx tx x')) x'))
        else
          let v = local "retcon_tag_v" (unqual x.ty) in
          S_return (Some (stmt_expr v.v_ty [decl v (Some x');
                                            S_expr (assign rv (tag_or t ctx tx (var_expr v)));
                                            S_expr (var_expr v)]))
      | _ -> S_return (Some (e x))
    end
  | S_goto_computed x -> S_goto_computed (e x)
  | S_decl ds -> S_decl (decls t ctx ds)
  | S_block ss -> S_block (List.map s' ss)
  | S_if (c, a, b) -> S_if (e c, s' a, Option.map s' b)
  | S_while (c, b) -> S_while (e c, s' b)
  | S_do (b, c) -> S_do (s' b, e c)
  | S_for {init; cond; step; body} ->
    S_for {init = s' init; cond = Option.map e cond; step = Option.map e step; body = s' body}
  | S_switch (c, b) -> S_switch (e c, s' b)
  | S_case (c, b) -> S_case (c, s' b)
  | S_case_range (a, b, body) -> S_case_range (a, b, s' body)
  | S_default b -> S_default (s' b)
  | S_label (l, b) -> S_label (l, s' b)

(* The type of a function with the tags of its tagged parameters, from its
   type before the pass (its declarations may share a variable) *)
let original_tys : (int, ty) Hashtbl.t = Hashtbl.create 997

let tagged_fn_ty t v params =
  let ty = match Hashtbl.find_opt original_tys v.v_id with
    | Some ty -> ty
    | None -> Hashtbl.add original_tys v.v_id v.v_ty; v.v_ty in
  match ty.desc with
  | Func f when List.exists (var_tagged t) params ->
    let extra = List.filter_map (fun p ->
        if var_tagged t p then Some { pname = Some (p.v_name ^ "__tag"); pty = uint } else None)
        params in
    { ty with desc = Func { f with params = f.params @ extra } }
  | _ -> ty

(* Transform the programs of the units of the compartment *)
let transform t (programs : program list) =
  let first = ref true in
  List.map (fun (p : program) ->
      (* the variables of this unit *)
      let ambient = List.find_map (function
          | D_var {var; _} when var.v_name = t.a.ambient && var.v_global -> Some var
          | _ -> None) p in
      let ambient, ambient_decl = match ambient with
        | Some v -> v, []
        | None ->
          let v = { v_name = t.a.ambient; v_id = fresh_id (); v_ty = uint; v_storage = Extern;
                    v_global = true; v_align = None; v_defined = false } in
          v, [Boundary.extern_decl v] in
      let bases_vars = Hashtbl.create 7 in
      List.iter (function
          | D_var {var; _} when Hashtbl.mem t.bases (sym var) ->
            Hashtbl.replace bases_vars (sym var) var
          | _ -> ()) p;
      let p = List.concat_map (fun d ->
          match d with
          | D_func ({var; params; body; _} as f) ->
            let fsym = sym var in
            let ctx = { ambient; temps = ref []; fsym = Some fsym; bases_vars; nocheck = ref false; fname = var.v_name } in
            let body = stmt t ctx body in
            let extra = List.filter_map (fun p ->
                if var_tagged t p then Some (shadow p) else None) params in
            let ty = if Hashtbl.mem t.open_fns fsym then tagged_fn_ty t var params else var.v_ty in
            var.v_ty <- ty;
            let temps = List.rev_map (fun v ->
                D_var { var = v; storage = Auto; spec = no_spec; ty = v.v_ty;
                        init = None }) !(ctx.temps) in
            let body = if temps = [] then body else S_block [S_decl temps; body] in
            [D_func { f with ty; params = params @ extra; body }]
          | D_var ({var; _} as dv) when Ty.is_function var.v_ty ->
            let fsym = sym var in
            begin match Hashtbl.find_opt t.defs fsym with
              | Some params when Hashtbl.mem t.open_fns fsym ->
                let ty = tagged_fn_ty t var params in
                var.v_ty <- ty;
                (* the prototype keeps its own spelling of the types (those
                   of the definition may be typedefs declared after it), with
                   the tag parameters added *)
                let ty = match dv.ty.desc, ty.desc with
                  | Func f, Func g when List.length f.params = List.length params ->
                    let extra = List.filteri (fun i _ -> i >= List.length params) g.params in
                    { dv.ty with desc = Func { f with params = f.params @ extra } }
                  | _ -> ty in
                [D_var { dv with ty }]
              | _ -> [d]
            end
          | D_var ({var; storage; _} as dv) ->
            let ctx = { ambient; temps = ref []; fsym = None; bases_vars; nocheck = ref false; fname = var.v_name } in
            let d' = D_var { dv with init = Option.map (init t ctx) dv.init } in
            let companion c = D_var { var = c; storage = (if storage = Extern then Extern else storage);
                                      spec = no_spec; ty = c.v_ty; init = None } in
            if var_tagged t var then [d'; companion (shadow var)]
            else if Hashtbl.mem t.bases (sym var) then [d'; companion (plane_var var)]
            else [d']
          | d -> [d]) p in
      let ret = Lazy.force ret_var in
      let ret_decl =
        if !first then (first := false;
                        [D_var { var = ret; storage = Auto; spec = no_spec; ty = uint; init = None }])
        else [Boundary.extern_decl ret] in
      let fns = List.map (fun f -> Boundary.extern_decl (Lazy.force f)) [plane_fn; get_fn; set_fn; hash_fn; check_fn] in
      ambient_decl @ ret_decl @ fns @ p) programs
