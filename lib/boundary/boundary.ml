(* Compartment boundary analysis.

   A compartment is a set of translation units that is meant to be transformed
   as a whole. The code of the compartment that is reachable from its entry
   points refers to symbols that it does not define: these are the
   primitives, that a port of the compartment has to provide. They are found by
   linking the elaborated translation units, as a linker would.

   - Symbols with external linkage are identified by name, the others by
     the id of their variable.
   - The entry points are given, or are the compartment symbols referred to by
     the translation units outside of the compartment, if any are given, or all
     the external functions of the compartment otherwise.
   - Compiler builtins, whose names start with __builtin_, are not
     primitives.

   The compartment is then printed so that it crosses its boundary only through
   function calls, declared in generated headers:
   - it calls the primitives under new names (prefixed, to avoid clashes
     with existing external functions), and reaches the variables it uses
     without defining them through accessors: [x] becomes [( *prim_x())];
   - the outside reaches the compartment through an interface header, where the
     variables of the compartment are deeply const; a variable that the outside
     writes gets a setter, part of the compartment;
   - the static inline functions that the outside gets from the headers of
     the compartment (those that a compartment unit defines too) are helpers: they
     are defined in the interface, and must not write compartment state;
   - its unreachable definitions are removed.
   A default implementation of the primitives calls the original functions;
   variadic ones need a thunk in assembly. *)

open Typing.Types

type tu = {
  path: string;
  (* unique among the units: the base name of the path without its
     extension, with as many parent directories as needed, joined by __ *)
  name: string;
  program: program;
  compartment: bool;
}

(* The unique names of units, by path *)
let unit_names paths =
  let parts p = List.rev (String.split_on_char '/' (Filename.remove_extension p))
                |> List.filter (( <> ) "") in
  let name k p =
    let rec take k = function
      | x :: rest when k > 0 -> x :: take (k - 1) rest
      | _ -> [] in
    String.concat "__" (List.rev (take k (parts p))) in
  let rec go k = function
    | [] -> []
    | paths ->
      let named = List.map (fun p -> p, name k p) paths in
      let count n = List.length (List.filter (fun (_, m) -> m = n) named) in
      let unique, clashing = List.partition (fun (p, n) ->
          count n = 1 || List.length (parts p) <= k) named in
      unique @ go (k + 1) (List.map fst clashing) in
  go 1 (List.sort_uniq compare paths)

type sym =
  | Ext of string
  | Int of int

let is_external v = v.v_global && v.v_storage <> Static

(* [spec] without dllimport (MinGW's headers): for the functions that are
   defined in the program, not imported from a DLL *)
let not_imported spec =
  let keep a = a <> "dllimport" && a <> "__dllimport__" in
  { spec with attrs = List.filter keep spec.attrs; decl_attrs = List.filter keep spec.decl_attrs }

let sym_of v = if is_external v then Ext v.v_name else Int v.v_id

(* A GNU inline definition: extern inline (GNU89, as __GNUC__ 4.2 implies),
   or gnu_inline; it defines no external function (the inline functions
   of MinGW's headers, __CRT_INLINE and __forceinline) *)
let gnu_inline_definition tu name =
  List.exists (function
      | D_func {var; storage; spec; _} when var.v_name = name ->
        spec.inline && (storage = Extern
                        || List.exists (fun a -> a = "gnu_inline" || a = "__gnu_inline__")
                             (spec.attrs @ spec.decl_attrs))
      | _ -> false)
    tu.program

let is_builtin name = String.starts_with ~prefix:"__builtin_" name

type use = Call | Ref

(* A definition of the compartment: a function, a global or static variable *)
type node = {
  n_var: var;
  n_tu: tu;
  (* the symbols it refers to, and how *)
  mutable n_refs: (var * use) list;
  (* functions whose address is passed in a call, with the callee *)
  mutable n_escapes: (var * var) list;
}

(* References *)

(* Collect the references of a definition, and the structs and unions it
   uses by value or whose members it accesses *)
type collector = {
  mutable refs: (var * use) list;
  mutable escapes: (var * var) list;
  (* static local variables, defined in the function *)
  mutable statics: (var * init option) list;
  (* variables assigned, or whose address is taken *)
  mutable writes: var list;
  mutable addrs: var list;
  accessed: (int, unit) Hashtbl.t;
}

let collector accessed =
  { refs = []; escapes = []; statics = []; writes = []; addrs = []; accessed }

let rec strip e = match e.e with
  | Decay e | Cast {implicit = true; arg = e} -> strip e
  | _ -> e

(* The variable an lvalue is part of, or points into *)
let rec root e = match e.e with
  | Var v -> Some v
  | Member (e, _) | Index (e, _) | Decay e | Deref e | Cast {arg = e; _} -> root e
  | _ -> None

let rec ty_refs c t =
  match t.desc with
  | Vla (t, n) -> Option.iter (expr c) n; ty_refs c t
  | Ptr t | Array (t, _) -> ty_refs c t
  | _ -> ()

and expr c e =
  begin match e.ty.desc with
    | Compound comp -> Hashtbl.replace c.accessed comp.c_id ()
    | _ -> ()
  end;
  match e.e with
  | Const_int _ | Const_float _ | Enum_const _ | String _ | Label_addr _ -> ()
  | Var v -> if v.v_global then c.refs <- (v, Ref) :: c.refs
  | Call (f, args) ->
    begin match (strip f).e with
      | Var v when v.v_global ->
        c.refs <- (v, Call) :: c.refs;
        List.iter (fun a ->
            (* functions whose address escapes in the arguments *)
            let fns = collector (Hashtbl.create 7) in
            expr fns a;
            List.iter (function
                | (fn, Ref) when Ty.is_function fn.v_ty ->
                  c.escapes <- (v, fn) :: c.escapes
                | _ -> ()) fns.refs;
            expr c a)
          args
      | _ -> expr c f; List.iter (expr c) args
    end
  | Incdec (_, e) ->
    Option.iter (fun v -> c.writes <- v :: c.writes) (root e); expr c e
  | Assign (_, a, b) ->
    Option.iter (fun v -> c.writes <- v :: c.writes) (root a); expr c a; expr c b
  | Addr e ->
    Option.iter (fun v -> c.addrs <- v :: c.addrs) (root e); expr c e
  | Unop (_, e) | Cast {arg = e; _} | Decay e | Member (e, _)
  | Deref e | Va_arg e -> expr c e
  | Binop (_, a, b) | Comma (a, b) | Index (a, b) ->
    expr c a; expr c b
  | Cond (a, b, d) -> expr c a; expr c b; expr c d
  | Sizeof_vla t -> ty_refs c t
  | Compound_literal i -> init c i
  | Stmt_expr ss -> List.iter (stmt c) ss

and init c = function
  | I_expr e -> expr c e
  | I_array l -> List.iter (fun (_, i) -> init c i) l
  | I_struct l -> List.iter (fun (_, i) -> init c i) l

and decl c = function
  | D_var {var; ty; init = i; _} ->
    ty_refs c ty;
    if var.v_global && var.v_storage = Static then begin
      (* a static local belongs to its function *)
      c.statics <- (var, i) :: c.statics;
      c.refs <- (var, Ref) :: c.refs
    end else
      Option.iter (init c) i
  | D_func _ | D_typedef _ | D_tag _ | D_tag_decl _ | D_static_assert | D_asm _ -> ()

and stmt c = function
  | S_skip | S_goto _ | S_break | S_continue | S_return None -> ()
  | S_expr e | S_return (Some e) | S_goto_computed e -> expr c e
  | S_decl ds -> List.iter (decl c) ds
  | S_block ss -> List.iter (stmt c) ss
  | S_if (e, t, f) -> expr c e; stmt c t; Option.iter (stmt c) f
  | S_while (e, s) | S_do (s, e) | S_switch (e, s) | S_case (e, s) ->
    expr c e; stmt c s
  | S_for {init; cond; step; body} ->
    stmt c init; Option.iter (expr c) cond; Option.iter (expr c) step; stmt c body
  | S_default s | S_label (_, s) -> stmt c s
  | S_case_range (a, b, s) -> expr c a; expr c b; stmt c s
  | S_asm a ->
    List.iter (fun o -> expr c o.a_expr)
      (Option.value a.a_outputs ~default:[] @ Option.value a.a_inputs ~default:[])

(* Linking *)

(* How the outside uses a compartment symbol *)
type export = {
  mutable x_users: string list;
  mutable x_written: bool;
  mutable x_addr: bool;
}

type t = {
  tus: tu list;
  (* compartment definitions *)
  nodes: (sym, node) Hashtbl.t;
  (* external symbols defined outside of the compartment, with their unit *)
  outside_defs: (string, tu) Hashtbl.t;
  (* structs and unions used by value, or whose members are accessed, by
     the compartment *)
  accessed: (int, unit) Hashtbl.t;
  entries: string list;
  reachable: (sym, unit) Hashtbl.t;
  prims: (string, prim) Hashtbl.t;
  (* compartment symbols used outside of the compartment *)
  exported: (string, export) Hashtbl.t;
  (* helpers, after the helpers they call, with their compartment definition *)
  helpers: (tu * decl) list;
  (* symbols defined outside of the compartment that helpers refer to *)
  helper_externs: var list;
}

(* A primitive, with its declaration in the first unit that uses it *)
and prim = {
  p_var: var;
  p_tu: tu;
  mutable p_called: bool;
  mutable p_referenced: bool;
  mutable p_users: string list;
}

let is_definition = function
  | D_func _ -> true
  | D_var {var; storage; init; _} ->
    not (Ty.is_function var.v_ty) && (storage <> Extern || init <> None)
  | _ -> false

let defined_var = function
  | D_func {var; _} | D_var {var; _} -> var
  | _ -> assert false

(* Scan the definitions of a unit: [f var refs] for each of them *)
let scan_unit accessed tu f =
  List.iter (fun d ->
      if is_definition d then begin
        let c = collector accessed in
        begin match d with
          | D_func {body; params; _} ->
            List.iter (fun p -> ty_refs c p.v_ty) params;
            stmt c body
          | D_var {init = Some i; _} -> init c i
          | _ -> ()
        end;
        f (defined_var d) c;
        (* static locals are definitions too *)
        List.iter (fun (v, i) ->
            let c' = collector accessed in
            Option.iter (init c') i;
            f v c')
          c.statics
      end)
    tu.program

let add_user users name = if List.mem name users then users else name :: users

let analyze ?(entries = []) ?(also = []) ?(runtime = fun _ -> false) (tus : tu list) =
  let accessed = Hashtbl.create 97 in
  let nodes = Hashtbl.create 997 in
  let outside_defs = Hashtbl.create 97 in
  let outside_uses = Hashtbl.create 97 in
  (* static inline functions of the compartment, by name *)
  let inlines = Hashtbl.create 97 in
  List.iter (fun tu ->
      if tu.compartment then
        List.iter (function
            | D_func {var; storage = Static; spec = {inline = true; _}; _} as d
              when not (Hashtbl.mem inlines var.v_name) ->
              Hashtbl.add inlines var.v_name (tu, d)
            | _ -> ())
          tu.program)
    tus;
  let is_helper v =
    v.v_storage = Static && Ty.is_function v.v_ty && Hashtbl.mem inlines v.v_name in
  let helper_copies = ref [] in
  let use name =
    match Hashtbl.find_opt outside_uses name with
    | Some x -> x
    | None ->
      let x = { x_users = []; x_written = false; x_addr = false } in
      Hashtbl.add outside_uses name x;
      x
  in
  List.iter (fun tu ->
      if tu.compartment then
        scan_unit accessed tu (fun v c ->
            let s = sym_of v in
            match Hashtbl.find_opt nodes s with
            | Some n ->
              (* a tentative definition, or a definition after them *)
              n.n_refs <- c.refs @ n.n_refs;
              n.n_escapes <- c.escapes @ n.n_escapes
            | None ->
              Hashtbl.add nodes s { n_var = v; n_tu = tu; n_refs = c.refs;
                                    n_escapes = c.escapes })
      else
        scan_unit (Hashtbl.create 7) tu (fun v c ->
            if is_helper v then
              (if not (List.mem v.v_name !helper_copies) then
                 helper_copies := v.v_name :: !helper_copies)
            else begin
            if is_external v then Hashtbl.replace outside_defs v.v_name tu;
            let user = v.v_name in
            List.iter (fun (r, _) ->
                if is_external r then begin
                  let x = use r.v_name in
                  x.x_users <- add_user x.x_users user
                end)
              c.refs;
            List.iter (fun r -> if is_external r then (use r.v_name).x_written <- true)
              c.writes;
            List.iter (fun r -> if is_external r then (use r.v_name).x_addr <- true)
              c.addrs
            end))
    tus;
  (* helpers: the static inline functions that the outside gets from
     compartment headers, those that use the compartment directly or through other
     helpers; the others come from shared headers *)
  let infos = Hashtbl.create 97 in
  let rec info name =
    match Hashtbl.find_opt infos name with
    | Some i -> i
    | None ->
      let tu, d = Hashtbl.find inlines name in
      let c = collector (Hashtbl.create 7) in
      (match d with D_func {body; _} -> stmt c body | _ -> ());
      let fail fmt = Printf.ksprintf failwith ("helper '%s' " ^^ fmt) name in
      let compartment_refs = ref [] and externs = ref [] and callees = ref [] in
      List.iter (fun (r, _) ->
          if is_external r then begin
            if Hashtbl.mem nodes (Ext r.v_name) then
              compartment_refs := r.v_name :: !compartment_refs
            else if not (is_builtin r.v_name || List.memq r !externs) then
              externs := r :: !externs
          end
          else if r.v_global then
            if is_helper r then
              (if r.v_name <> name && not (List.mem r.v_name !callees) then
                 callees := r.v_name :: !callees)
            else fail "uses '%s', private to the compartment" r.v_name)
        c.refs;
      Hashtbl.add infos name (tu, d, [], [], [], false);
      let callees = List.rev !callees in
      let uses_compartment = !compartment_refs <> []
                        || List.exists (fun n -> let _, _, _, _, _, k = info n in k) callees in
      if uses_compartment then
        List.iter (fun r -> if r.v_global then fail "writes '%s'" r.v_name) c.writes;
      let i = (tu, d, List.rev !compartment_refs, List.rev !externs, callees, uses_compartment) in
      Hashtbl.replace infos name i;
      i
  in
  let helpers = ref [] and helper_externs = ref [] and visited = ref [] in
  let rec helper name =
    if not (List.mem name !visited) then begin
      visited := name :: !visited;
      let tu, d, compartment_refs, externs, callees, _ = info name in
      List.iter helper callees;
      List.iter (fun r ->
          let x = use r in
          x.x_users <- add_user x.x_users name)
        compartment_refs;
      List.iter (fun r ->
          if not (List.memq r !helper_externs) then helper_externs := r :: !helper_externs)
        externs;
      helpers := (tu, d) :: !helpers
    end
  in
  List.iter (fun name ->
      let _, _, _, _, _, uses_compartment = info name in
      if uses_compartment then helper name)
    (List.rev !helper_copies);
  (* (a function that the outside defines too is its own copy, from the
     inline functions of a shared header: those of winnt.h, gnu_inline) *)
  let exported = Hashtbl.create 97 in
  Hashtbl.iter (fun name x ->
      if Hashtbl.mem nodes (Ext name) && not (Hashtbl.mem outside_defs name) then
        Hashtbl.replace exported name x)
    outside_uses;
  let entries = match entries with
    | _ :: _ ->
      List.iter (fun e ->
          if not (Hashtbl.mem nodes (Ext e)) then
            failwith (Printf.sprintf "entry point '%s' is not defined by the compartment" e))
        entries;
      entries
    | [] when Hashtbl.length exported > 0 ->
      List.sort compare (List.of_seq (Hashtbl.to_seq_keys exported))
    | [] ->
      Hashtbl.fold (fun s n acc -> match s with
          | Ext name when Ty.is_function n.n_var.v_ty
                          && not (gnu_inline_definition n.n_tu name) -> name :: acc
          | _ -> acc) nodes []
      |> List.sort compare
  in
  (* entry points besides those (functions only a driver calls) *)
  let entries = entries @ List.filter (fun e ->
      if not (Hashtbl.mem nodes (Ext e)) then
        failwith (Printf.sprintf "entry point '%s' is not defined by the compartment" e);
      not (List.mem e entries)) also in
  let reachable = Hashtbl.create 997 in
  let prims = Hashtbl.create 97 in
  let rec visit s =
    if not (Hashtbl.mem reachable s) then begin
      Hashtbl.add reachable s ();
      let n = Hashtbl.find nodes s in
      List.iter (fun (v, use) ->
          let s' = sym_of v in
          if Hashtbl.mem nodes s' then visit s'
          else match s' with
            | Ext name when not (is_builtin name || runtime name) ->
              let p = match Hashtbl.find_opt prims name with
                | Some p -> p
                | None ->
                  let p = { p_var = v; p_tu = n.n_tu; p_called = false;
                            p_referenced = false; p_users = [] } in
                  Hashtbl.add prims name p;
                  p
              in
              if use = Call then p.p_called <- true else p.p_referenced <- true;
              p.p_users <- add_user p.p_users n.n_var.v_name
            | Ext _ | Int _ -> ())
        n.n_refs
    end
  in
  List.iter (fun e -> visit (Ext e)) entries;
  { tus; nodes; outside_defs; accessed; entries; reachable; prims; exported;
    helpers = List.rev !helpers; helper_externs = List.rev !helper_externs }

let sorted_prims t =
  Hashtbl.fold (fun name p acc -> (name, p) :: acc) t.prims []
  |> List.sort (fun (a, _) (b, _) -> compare a b)

let is_function_prim p = Ty.is_function p.p_var.v_ty

let entry_node t name = Hashtbl.find t.nodes (Ext name)

let is_variable n = not (Ty.is_function n.n_var.v_ty)

(* Functions of the compartment whose address is passed to a primitive *)
let callbacks t =
  Hashtbl.fold (fun s n acc ->
      if Hashtbl.mem t.reachable s then
        List.fold_left (fun acc (callee, fn) ->
            if Hashtbl.mem t.prims callee.v_name
            && Hashtbl.mem t.nodes (sym_of fn) then
              (n.n_var.v_name, callee.v_name, fn.v_name) :: acc
            else acc)
          acc n.n_escapes
      else acc)
    t.nodes []
  |> List.sort_uniq compare

(* The state of the compartment: its reachable variables *)
let state t =
  Hashtbl.fold (fun s n acc ->
      if Hashtbl.mem t.reachable s && is_variable n then (s, n) :: acc else acc)
    t.nodes []
  |> List.sort (fun (_, a) (_, b) -> compare (a.n_tu.path, a.n_var.v_name)
                                       (b.n_tu.path, b.n_var.v_name))

(* Naming *)

type names = {
  prefix: string;
  setter_prefix: string;
}

let default_names = { prefix = "prim_"; setter_prefix = "compartment_set_" }

(* The compartment variables written from outside, that get a setter *)
let written t =
  List.filter (fun e ->
      let n = entry_node t e in
      is_variable n && (Hashtbl.find_opt t.exported e
                        |> Option.fold ~none:false ~some:(fun x -> x.x_written)))
    t.entries

(* A setter can be generated for scalars, structs and unions *)
let settable n = not (Ty.is_array n.n_var.v_ty)

let check_names names t =
  let taken n =
    Hashtbl.mem t.nodes (Ext n) || Hashtbl.mem t.outside_defs n || Hashtbl.mem t.prims n in
  let check name n =
    if taken n then
      failwith (Printf.sprintf "renaming '%s' to '%s' clashes with an existing symbol" name n)
  in
  Hashtbl.iter (fun name _ -> check name (names.prefix ^ name)) t.prims;
  List.iter (fun e -> check e (names.setter_prefix ^ e)) (written t)

(* The functions returning twice keep their names: a wrapper's frame is
   gone when they return again (it works natively when the wrapper is a
   tail call; on wasm, Emscripten transforms the callers of setjmp) *)
let returns_twice = ["setjmp"; "_setjmp"; "sigsetjmp"; "__sigsetjmp"; "savectx"; "vfork"]

(* The new names of the function primitives *)
let renaming names t v =
  match Hashtbl.find_opt t.prims v.v_name with
  | Some p when is_external v && is_function_prim p && not (List.mem v.v_name returns_twice) ->
    Some (names.prefix ^ v.v_name)
  | _ -> None

(* The accessor of a data primitive: a function returning its address *)
let accessor names p =
  { p.p_var with v_name = names.prefix ^ p.p_var.v_name; v_id = fresh_id ();
                 v_storage = Extern;
                 v_ty = Ty.mk (Func { ret = Ty.ptr p.p_var.v_ty; params = [];
                                      proto = true; variadic = false }) }

let call_of fn args ret =
  let fty = fn.v_ty in
  Expr.mk ret (Call (Expr.mk (Ty.ptr fty) (Decay (Expr.mk fty (Var fn))), args))

let extern_decl ?(spec = no_spec) var =
  D_var {var; storage = Extern; spec; ty = var.v_ty; init = None}

(* The specifiers of the first declaration of [v] in [p] *)
let spec_of p v =
  List.find_map (function
      | D_var {var; spec; _} | D_func {var; spec; _} when var == v -> Some spec
      | _ -> None) p
  |> Option.value ~default:no_spec

(* The setter of a compartment variable *)
let setter names n =
  let v = n.n_var in
  let ty = Ty.unqual v.v_ty in
  let value = { v with v_name = "value"; v_id = fresh_id (); v_ty = ty;
                       v_storage = Auto; v_global = false } in
  let fty = Ty.mk (Func { ret = Ty.void; params = [{ pname = Some "value"; pty = ty }];
                          proto = true; variadic = false }) in
  let var = { v with v_name = names.setter_prefix ^ v.v_name; v_id = fresh_id ();
                     v_ty = fty; v_storage = Auto } in
  let assign = Expr.mk ty (Assign (None, Expr.mk v.v_ty (Var v), Expr.mk ty (Var value))) in
  var, D_func {var; storage = Auto; spec = no_spec; ty = fty; params = [value];
               body = S_block [S_expr assign]}

(* The compartment *)

(* A compartment unit: function primitives renamed, data primitives
   through their accessors, without the unreachable definitions, and with
   the setters of the variables it defines; and the new names of its
   variables and functions *)
let unit_program ?transform ?(prune = false) names t tu =
  let accessors = Hashtbl.create 7 in
  let data name = match Hashtbl.find_opt t.prims name with
    | Some p when not (is_function_prim p) ->
      Some (match Hashtbl.find_opt accessors name with
          | Some a -> a
          | None -> let a = accessor names p in Hashtbl.add accessors name a; a)
    | _ -> None
  in
  let through_accessor e = match e.e with
    | Var v when is_external v ->
      begin match data v.v_name with
        | Some a -> Expr.mk e.ty (Deref (call_of a [] (Ty.ptr v.v_ty)))
        | None -> e
      end
    | _ -> e
  in
  let program = List.filter_map (fun d ->
      match d with
      | _ when is_definition d && not (Hashtbl.mem t.reachable (sym_of (defined_var d))) ->
        None
      | D_var {var; _} when is_external var && data var.v_name <> None ->
        Some (extern_decl (Option.get (data var.v_name)))
      (* a renamed function primitive is defined by the defaults, not
         imported from a DLL *)
      | D_var ({var; spec; _} as r) when renaming names t var <> None ->
        Some (D_var {r with spec = not_imported spec})
      | d -> Some d)
      tu.program in
  let program = Typing.Rewrite.program through_accessor program in
  let setters = List.filter_map (fun e ->
      let n = entry_node t e in
      if n.n_tu == tu && settable n then Some (snd (setter names n)) else None)
      (written t) in
  let program, rename = match transform with
    | Some f -> f tu (program @ setters)
    | None -> program @ setters, (fun _ -> None)
  in
  let rename v = match rename v with
    | Some n -> Some n
    | None -> renaming names t v in
  let program = if prune then Typing.Prune.program program else program in
  program, rename

(* Print a compartment unit *)
let print_unit ?transform ?prune names oc t tu =
  let program, rename = unit_program ?transform ?prune names t tu in
  let config = { Typing.Cprint.default_config with rename } in
  Typing.Cprint.program ~config oc program

(* The compartment as a single unit *)

(* Whether a function has static variables: its copies in two units are not
   the same function *)
let rec has_statics = function
  | S_decl ds -> List.exists (function
      | D_var {storage = Static; _} -> true
      | D_func {body; _} -> has_statics body
      | _ -> false) ds
  | S_block ss -> List.exists has_statics ss
  | S_if (_, a, b) -> has_statics a || Option.fold ~none:false ~some:has_statics b
  | S_while (_, s) | S_do (s, _) | S_switch (_, s) | S_case (_, s)
  | S_default s | S_label (_, s) | S_case_range (_, _, s) -> has_statics s
  | S_for {init; body; _} -> has_statics init || has_statics body
  | S_skip | S_expr _ | S_goto _ | S_break | S_continue | S_return _
  | S_goto_computed _ | S_asm _ -> false

(* The names of the variables declared extern in the functions of a
   program: they cannot be made static *)
let block_externs p =
  let names = Hashtbl.create 7 in
  let rec stmt = function
    | S_decl ds -> List.iter (function
        | D_var {var; storage = Extern; _} -> Hashtbl.replace names var.v_name ()
        | D_func {body; _} -> stmt body
        | _ -> ()) ds
    | S_block ss -> List.iter stmt ss
    | S_if (_, a, b) -> stmt a; Option.iter stmt b
    | S_while (_, s) | S_do (s, _) | S_switch (_, s) | S_case (_, s)
    | S_default s | S_label (_, s) | S_case_range (_, _, s) -> stmt s
    | S_for {init; body; _} -> stmt init; stmt body
    | S_skip | S_expr _ | S_goto _ | S_break | S_continue | S_return _
    | S_goto_computed _ | S_asm _ -> () in
  List.iter (function D_func {body; _} -> stmt body | _ -> ()) p;
  names

(* Print the units of the compartment as one:
   - the variables and functions they define and that the outside does not
     use ([keep] tells those it uses) made static;
   - the static ones of the same name in several units renamed after their
     unit, unless they are the same function (the variables always);
   - the tags, typedefs and enum constants defined differently by several
     units renamed after the first unit of each definition (the constants are
     printed as their values, and the untagged types named after their
     contents);
   - where a unit declares a variable or function of another with another
     type, its name is an alias of it, with that type;
   - each declaration printed once.
   Returns the number of the names still defined differently. *)
let print_single ?transform ?prune ~keep names oc t =
  let units = Array.of_list (List.filter_map (fun tu ->
      if tu.compartment then
        let p, rename = unit_program ?transform ?prune names t tu in
        Some (tu, p, rename)
      else None) t.tus) in
  let n = Array.length units in
  let printed rename v = Option.value (rename v) ~default:v.v_name in
  (* the definitions of external linkage: their unit and type *)
  let defined = Hashtbl.create 997 and externs = Hashtbl.create 97 in
  Array.iteri (fun i (_, p, rename) ->
      Hashtbl.iter (fun n () -> Hashtbl.replace externs n ()) (block_externs p);
      List.iter (function
          | D_func {var; storage; _} when storage <> Static ->
            Hashtbl.replace defined (printed rename var) (i, var.v_ty)
          | D_var {var; storage; init; ty; _}
            when storage <> Static && (storage <> Extern || init <> None)
                 && not (Ty.is_function var.v_ty) ->
            Hashtbl.replace defined (printed rename var) (i, ty)
          | _ -> ()) p) units;
  let internal n = Hashtbl.mem defined n && not (keep n) && not (Hashtbl.mem externs n) in
  (* the static names of each unit, and those of several units *)
  let statics = Array.make n [] and count = Hashtbl.create 997 in
  Array.iteri (fun i (_, p, rename) ->
      let own = List.sort_uniq compare (List.filter_map (function
          | D_func {var; storage = Static; _} | D_var {var; storage = Static; _} ->
            Some (printed rename var)
          | _ -> None) p) in
      statics.(i) <- own;
      List.iter (fun n -> Hashtbl.replace count n
                    (1 + Option.value (Hashtbl.find_opt count n) ~default:0)) own) units;
  let shared_name name = Option.value (Hashtbl.find_opt count name) ~default:0 > 1
                         || Hashtbl.mem defined name in
  (* (a static declaration of an array has the size of the definition) *)
  let internalize rename = List.map (function
      | D_func r when internal (printed rename r.var) -> D_func {r with storage = Static}
      | D_var r when internal (printed rename r.var) ->
        let ty = match r.ty.desc, (snd (Hashtbl.find defined (printed rename r.var))).desc with
          | Array (t, None), Array (_, Some n) -> { r.ty with desc = Array (t, Some n) }
          | _ -> r.ty in
        D_var {r with storage = Static; ty}
      | d -> d) in
  (* the new names, by unit: of variables and functions (by their names as
     the unit prints them), tags, typedefs and enum constants *)
  let vars = Array.init n (fun _ -> Hashtbl.create 7)
  and tags = Array.init n (fun _ -> Hashtbl.create 7)
  and typedefs = Array.init n (fun _ -> Hashtbl.create 7)
  and consts = Array.init n (fun _ -> Hashtbl.create 7) in
  (* the static variables of several units, and the functions with static
     variables, are renamed: their copies are not the same *)
  Array.iteri (fun i (tu, p, rename) ->
      List.iter (function
          | D_var {var; storage = Static; _} when shared_name (printed rename var) ->
            let name = printed rename var in
            Hashtbl.replace vars.(i) name (name ^ "__" ^ tu.name)
          | D_func {var; storage = Static; body; _}
            when has_statics body && shared_name (printed rename var) ->
            let name = printed rename var in
            Hashtbl.replace vars.(i) name (name ^ "__" ^ tu.name)
          | _ -> ()) p) units;
  let units = Array.map (fun (tu, p, rename) -> tu, internalize rename p, rename) units in
  (* aliases: the declarations of another type than the definition *)
  let aliases = Array.init n (fun _ -> Hashtbl.create 7) in
  let config i =
    let (_, _, rename) = units.(i) in
    { Typing.Cprint.default_config with
      rename = (fun v ->
          let name = printed rename v in
          match Hashtbl.find_opt vars.(i) name with
          | Some r when v.v_global -> Some r
          | _ -> rename v);
      enum_values = true; stable_anonymous = true;
      rename_tag = Hashtbl.find_opt tags.(i);
      rename_typedef = Hashtbl.find_opt typedefs.(i);
      rename_enum_const = Hashtbl.find_opt consts.(i) } in
  (* the declarations of a unit, as printed, and what [f] tells of each
     (while the naming state of the unit is current) *)
  let texts ?(f = fun _ _ -> []) i =
    let (_, p, _) = units.(i) in
    let p = List.map (function
        | D_var ({var; spec; _} as r) when Hashtbl.mem aliases.(i) var.v_name ->
          let target = Hashtbl.find aliases.(i) var.v_name in
          D_var {r with storage = Static; init = None;
                        spec = { spec with decl_attrs =
                                             spec.decl_attrs @ [Printf.sprintf "alias(\"%s\")" target] }}
        | d -> d) p in
    Typing.Cprint.prepare ~config:(config i) p;
    List.map (fun d ->
        let text = String.concat "\n" (Typing.Cprint.decl_lines 0 d) in
        d, text, f d text) p in
  (* the names a declaration defines: the namespace, the name as printed and
     the key of its table *)
  let defined_names i d text =
    let (_, _, rename) = units.(i) in
    match d with
    | D_typedef {name; _} ->
      [`Typedef, Typing.Cprint.renamed (Hashtbl.find_opt typedefs.(i)) name, name]
    | D_func {var; storage = Static; _} ->
      let name = printed rename var in
      if List.mem name statics.(i) then
        [`Var, Typing.Cprint.renamed (Hashtbl.find_opt vars.(i)) name, name]
      else []
    | D_tag t when String.contains text '{' ->
      let tag = match t.desc with
        | Compound c -> Typing.Cprint.compound_tag c
        | Enum e -> let s = Typing.Cprint.enum_name e in
          String.sub s 5 (String.length s - 5)
        | _ -> "" in
      let original = Option.value ~default:tag
          (Hashtbl.fold (fun o r acc -> if r = tag then Some o else acc) tags.(i) None) in
      let cs = match t.desc with
        | Enum {e_consts = Some cs; _} ->
          List.map (fun (c, _) ->
              `Const, Typing.Cprint.renamed (Hashtbl.find_opt consts.(i)) c, c) cs
        | _ -> [] in
      (`Tag, tag, original) :: cs
    | _ -> [] in
  let rec resolve round =
    let all = Array.init n (fun i -> texts ~f:(defined_names i) i) in
    let defs = Hashtbl.create 997 in
    Array.iteri (fun i items -> List.iter (fun (_, text, names) ->
        List.iter (fun (kind, name, key) ->
            Hashtbl.add defs (kind, name) (i, text, key)) names) items) all;
    let conflicts = ref 0 in
    Hashtbl.iter (fun ((kind, name) as k) _ ->
        let ds = List.rev (Hashtbl.find_all defs k) in
        let texts = List.sort_uniq compare (List.map (fun (_, t, _) -> t) ds) in
        (* (a static function of the same name as an external definition) *)
        let external_too = kind = `Var && Hashtbl.mem defined name in
        if List.length texts > 1 || external_too then begin
          let first = match ds with (_, t, _) :: _ when not external_too -> t | _ -> "" in
          let groups = Hashtbl.create 7 in
          List.iter (fun (i, text, key) ->
              if text <> first then begin
                let r = match Hashtbl.find_opt groups text with
                  | Some r -> r
                  | None -> Hashtbl.add groups text i; i in
                let (tu, _, _) = units.(r) in
                let table = match kind with
                  | `Tag -> tags.(i) | `Typedef -> typedefs.(i)
                  | `Const -> consts.(i) | `Var -> vars.(i) in
                (* (again, if a unit of the group came to define it
                   differently) *)
                incr conflicts;
                Hashtbl.replace table key (name ^ "__" ^ tu.name)
              end) ds
        end) defs;
    if !conflicts > 0 && round < 50 then resolve (round + 1) else begin
      if !conflicts > 0 then Hashtbl.iter (fun (_, name) _ ->
          let ds = Hashtbl.find_all defs (`Tag, name) in
          if List.length (List.sort_uniq compare (List.map (fun (_, t, _) -> t) ds)) > 1 then
            Printf.eprintf "commode boundary -single: %s still defined differently\n" name) defs;
      !conflicts end
  in
  let conflicts = resolve 0 in
  (* the types of the variables and functions of external linkage, as each
     unit declares them, against their definitions *)
  let signature d =
    let unnamed ty = match ty.desc with
      | Func f -> { ty with desc = Func { f with params = List.map (fun p ->
          { p with pname = None }) f.params } }
      | _ -> ty in
    match d with
    | D_var {var; ty; _} | D_func {var; ty; _} ->
      Some (var.v_name, Typing.Cprint.ty_decl ~name:"" (unnamed ty))
    | _ -> None in
  let sigs = Array.init n (fun i -> texts ~f:(fun d _ ->
      match signature d with Some s -> [s] | None -> []) i) in
  Array.iteri (fun i items -> List.iter (fun (d, _, ss) -> List.iter (fun (v, s) ->
      let (_, _, rename) = units.(i) in
      let name = match d with
        | D_var {var; _} | D_func {var; _} -> printed rename var | _ -> v in
      match Hashtbl.find_opt defined name with
      | Some (j, _) when j <> i ->
        let reference = List.find_map (fun (d', _, ss') -> match d', ss' with
            | D_func _, [(v', s')] when v' = v -> Some s'
            | D_var {var; init; storage; _}, [(v', s')]
              when v' = v && not (Ty.is_function var.v_ty)
                   && (init <> None || storage <> Extern) -> Some s'
            | _ -> None) sigs.(j) in
        begin match reference, d with
          | Some r, D_var _ when r <> s && not (List.mem name statics.(i)) ->
            Hashtbl.replace aliases.(i) v name;
            let (tu, _, _) = units.(i) in
            Hashtbl.replace vars.(i) name (name ^ "__" ^ tu.name)
          | _ -> ()
        end
      | _ -> ()) ss) items) sigs;
  let seen = Hashtbl.create 997 and declared = Hashtbl.create 997 in
  for i = 0 to n - 1 do
    List.iter (fun (d, text, names) ->
        (* a function defined by none of the units (a primitive, of the
           runtime) is declared once, as the first unit declares it: the
           others may see its types under other names *)
        let other_prototype = match d, names with
          | D_var {var; init = None; _}, [name] when Ty.is_function var.v_ty
                                                && not (Hashtbl.mem defined name) ->
            (match Hashtbl.find_opt declared name with
             | Some t -> t <> text
             | None -> Hashtbl.add declared name text; false)
          | _ -> false in
        if text <> "" && not other_prototype && not (Hashtbl.mem seen text) then begin
          Hashtbl.add seen text ();
          output_string oc text; output_char oc '\n'
        end) (texts ~f:(fun d _ -> match d with
          | D_var {var; _} ->
            let (_, _, rename) = units.(i) in
            [Option.value ((config i).rename var) ~default:(printed rename var)]
          | _ -> []) i)
  done;
  if conflicts > 0 then
    Printf.eprintf "commode boundary -single: %d names still defined differently\n" conflicts;
  conflicts

(* Headers *)

(* An item of a header: declarations printed for a unit, after the types
   they need; definitions are printed after all declarations *)
type item = {
  it_tu: tu;
  it_types: ty list;
  it_lines: unit -> string list;
  it_def: bool;
}

let decl_item tu types lines = { it_tu = tu; it_types = types; it_lines = lines; it_def = false }

(* Print a header: the declarations of the types the items need, then the
   items. A struct or union is defined if the compartment uses it by value or
   accesses its members, otherwise it is only declared. The headers of
   [includes] (spelled as in an #include) are included first, and the
   types they define are not
   declared again: [provided] holds their keys, "typedef NAME", "struct
   TAG"... *)
let header ?(includes = []) ?(provided = Hashtbl.create 1) ~config ~guard ~title oc t
    (items : item list) =
  let pr fmt = Printf.fprintf oc fmt in
  let fwd = Buffer.create 256 and body = Buffer.create 4096 and decls = Buffer.create 4096 in
  let defs = Buffer.create 4096 in
  let emitted_fwd = Hashtbl.create 97 and emitted = Hashtbl.create 97 in
  let add buf lines = List.iter (fun l -> Buffer.add_string buf l; Buffer.add_char buf '\n') lines in
  List.iter (fun tu ->
      match List.filter (fun it -> it.it_tu == tu) items with
      | [] -> ()
      | items ->
        Typing.Cprint.prepare ~config tu.program;
        let typedefs = Hashtbl.create 97 in
        List.iter (function
            | D_typedef {name; ty; _} -> Hashtbl.replace typedefs name ty
            | _ -> ())
          tu.program;
        let need_typedef = Hashtbl.create 97 and need_tag = Hashtbl.create 97 in
        let need_fwd = Hashtbl.create 97 in
        let rec need ~complete ty =
          match ty.alias with
          | Some (n, _) when Hashtbl.mem provided ("typedef " ^ n) -> ()
          | Some (n, _) when Hashtbl.mem typedefs n ->
            if not (Hashtbl.mem need_typedef (n, complete)) then begin
              Hashtbl.add need_typedef (n, complete) ();
              need ~complete (Hashtbl.find typedefs n)
            end
          | _ ->
            match ty.desc with
            | Ptr t -> need ~complete:false t
            (* the elements of an array type are complete, even when the
               array is only pointed to *)
            | Array (t, _) | Vla (t, _) -> need ~complete:true t
            | Func f ->
              need ~complete:true f.ret;
              List.iter (fun p -> need ~complete:true p.pty) f.params
            | Compound c when Hashtbl.mem provided (Typing.Cprint.compound_name c) -> ()
            | Enum e when Hashtbl.mem provided (Typing.Cprint.enum_name e) -> ()
            | Compound c when complete || Hashtbl.mem t.accessed c.c_id ->
              if not (Hashtbl.mem need_tag c.c_id) then begin
                Hashtbl.add need_tag c.c_id ();
                Option.iter (fun l -> List.iter (fun m -> need ~complete:true m.m_ty) l.members)
                  c.c_layout
              end
            | Compound c -> Hashtbl.replace need_fwd c.c_id c
            | Enum e -> Hashtbl.replace need_tag e.e_id ()
            | _ -> ()
        in
        List.iter (fun it -> List.iter (need ~complete:true) it.it_types) items;
        Hashtbl.iter (fun id c ->
            if not (Hashtbl.mem need_tag id) then
              let line = Typing.Cprint.compound_name c ^ ";" in
              if not (Hashtbl.mem emitted_fwd line) then begin
                Hashtbl.add emitted_fwd line ();
                add fwd [line]
              end)
          need_fwd;
        List.iter (fun d ->
            let key = match d with
              | D_typedef {name; _}
                when Hashtbl.mem need_typedef (name, true)
                  || Hashtbl.mem need_typedef (name, false) -> Some ("typedef " ^ name)
              | D_tag {desc = Compound c; _} when Hashtbl.mem need_tag c.c_id ->
                Some (Typing.Cprint.compound_name c)
              | D_tag {desc = Enum e; _} when Hashtbl.mem need_tag e.e_id ->
                Some (Typing.Cprint.enum_name e)
              | _ -> None
            in
            match key with
            | Some k when not (Hashtbl.mem emitted k) ->
              Hashtbl.add emitted k ();
              add body (Typing.Cprint.decl_lines 0 d)
            | _ -> ())
          tu.program;
        List.iter (fun it -> add (if it.it_def then defs else decls) (it.it_lines ())) items)
    t.tus;
  pr "/* %s, generated by commode */\n\n" title;
  pr "#ifndef %s\n#define %s\n\n" guard guard;
  if includes <> [] then begin
    List.iter (pr "#include %s\n") includes;
    pr "\n"
  end;
  if Buffer.length fwd > 0 then pr "%s\n" (Buffer.contents fwd);
  if Buffer.length body > 0 then pr "%s\n" (Buffer.contents body);
  pr "%s" (Buffer.contents decls);
  if Buffer.length defs > 0 then pr "\n%s" (Buffer.contents defs);
  pr "#endif\n"

let users_comment name users =
  let users = String.concat ", " (List.rev users) in
  let users = if String.length users > 60 then String.sub users 0 57 ^ "..." else users in
  Printf.sprintf "/* %s, used by %s */" name users

(* The header of the primitives *)
let prims_header names ~guard oc t =
  let config = { Typing.Cprint.default_config with rename = renaming names t } in
  let items = List.map (fun (name, p) ->
      let lines () =
        let decl =
          if is_function_prim p then
            let spec = { (spec_of p.p_tu.program p.p_var) with inline = false;
                                                             asm_label = None } in
            extern_decl ~spec p.p_var
          else extern_decl (accessor names p)
        in
        users_comment name p.p_users :: Typing.Cprint.decl_lines 0 decl
      in
      decl_item p.p_tu [p.p_var.v_ty] lines)
      (sorted_prims t) in
  header ~config ~guard ~title:"Primitives of the compartment" oc t items

(* A type whose objects cannot be modified, even through pointers *)
let rec deep_const t =
  match t.desc with
  | Func _ -> t
  | Ptr p -> Ty.with_const { t with desc = Ptr (deep_const p); alias = None }
  (* the qualifiers of an array type are those of its elements *)
  | Array (e, n) -> { t with desc = Array (deep_const e, n); alias = None }
  | _ -> Ty.with_const t

(* The interface of the compartment: its entry points, variables being deeply
   const, and the setters of the variables written outside *)
let interface_header ?(includes = []) names ~guard oc t =
  (* the types of the included headers, which must not declare the
     variables of the compartment, declared const here *)
  let provided = Hashtbl.create 97 in
  List.iter (fun (path, program) ->
      Typing.Cprint.prepare program;
      List.iter (function
          | D_typedef {name; _} -> Hashtbl.replace provided ("typedef " ^ name) ()
          | D_tag {desc = Compound ({c_tag = Some _; _} as c); _}
          | D_tag_decl {desc = Compound ({c_tag = Some _; _} as c); _} ->
            Hashtbl.replace provided (Typing.Cprint.compound_name c) ()
          | D_tag {desc = Enum ({e_tag = Some _; _} as e); _} ->
            Hashtbl.replace provided (Typing.Cprint.enum_name e) ()
          | D_var {var; _} when not (Ty.is_function var.v_ty) && List.mem var.v_name t.entries ->
            failwith (Printf.sprintf
                        "%s declares '%s', a variable of the compartment: the interface declares it const"
                        path var.v_name)
          | _ -> ())
        program)
    includes;
  let includes = List.map fst includes in
  let setters = written t in
  let items = List.concat_map (fun e ->
      let n = entry_node t e in
      let v = n.n_var in
      let spec = { (spec_of n.n_tu.program v) with inline = false; asm_label = None;
                                                   alignas = None } in
      let entry =
        if is_variable n then
          let ty = deep_const v.v_ty in
          decl_item n.n_tu [ty] (fun () ->
              Typing.Cprint.decl_lines 0
                (D_var {var = v; storage = Extern; spec; ty; init = None}))
        else
          decl_item n.n_tu [v.v_ty] (fun () ->
              Typing.Cprint.decl_lines 0 (extern_decl ~spec v))
      in
      if List.mem e setters && settable n then
        let var, _ = setter names n in
        [entry; decl_item n.n_tu [var.v_ty] (fun () ->
             Typing.Cprint.decl_lines 0 (extern_decl var))]
      else [entry])
      t.entries in
  let externs = List.filter_map (fun v ->
      List.find_opt (fun tu ->
          tu.compartment && List.exists (function
              | D_var {var; _} | D_func {var; _} -> var == v
              | _ -> false) tu.program) t.tus
      |> Option.map (fun tu ->
          let spec = { (spec_of tu.program v) with inline = false; alignas = None } in
          decl_item tu [v.v_ty] (fun () -> Typing.Cprint.decl_lines 0 (extern_decl ~spec v))))
      t.helper_externs in
  let helpers = List.map (fun (tu, d) ->
      (* enumerations are not part of the interface: their constants are
         printed as integers *)
      let types = ref [] in
      let d = Typing.Rewrite.decl (fun e ->
          types := e.ty :: !types;
          match e.e with
          | Enum_const (_, n) -> { e with e = Const_int n }
          | _ -> e) d in
      let types = match d with
        | D_func {ty; params; _} -> ty :: List.map (fun p -> p.v_ty) params @ !types
        | _ -> !types in
      { it_tu = tu; it_types = types; it_lines = (fun () -> Typing.Cprint.decl_lines 0 d);
        it_def = true })
      t.helpers in
  let items = items @ externs @ helpers in
  header ~includes ~provided ~config:Typing.Cprint.default_config ~guard
    ~title:"Interface of the compartment" oc t items

(* Default primitives *)

(* The symbol of a function, after its asm label *)
let symbol_of p =
  List.find_map (function
      | D_var {var; spec = {asm_label = Some l; _}; _} when var == p.p_var -> Some l
      | _ -> None) p.p_tu.program
  |> function
  | Some ls -> String.concat "" (List.map (fun l -> String.sub l 1 (String.length l - 2)) ls)
  | None -> p.p_var.v_name

(* A default implementation of the primitives, in C: each function calls
   the original one and each accessor returns the address of the original
   variable. Variadic and unprototyped functions cannot be forwarded in C:
   they are thunks in assembly that jump to the original function. *)
let defaults names ~header oc t =
  let pr fmt = Printf.fprintf oc fmt in
  pr "/* Default primitives, generated by commode: they call the original\n";
  pr "   functions, and give the address of the original variables */\n\n";
  pr "#include \"%s\"\n" header;
  let prims = sorted_prims t in
  (* original declarations *)
  List.iter (fun tu ->
      match List.filter (fun (_, p) -> p.p_tu == tu) prims with
      | [] -> ()
      | prims ->
        Typing.Cprint.prepare tu.program;
        pr "\n/* Original declarations (%s) */\n" (Filename.basename tu.path);
        List.iter (fun (_, p) ->
            let spec = { (spec_of tu.program p.p_var) with inline = false } in
            List.iter (pr "%s\n") (Typing.Cprint.decl_lines 0 (extern_decl ~spec p.p_var)))
          prims)
    t.tus;
  pr "\n/* Primitives */\n";
  let thunks = ref [] in
  List.iter (fun tu ->
      let prims = List.filter (fun (_, p) -> p.p_tu == tu) prims in
      if prims <> [] then Typing.Cprint.prepare tu.program;
      List.iter (fun (name, p) ->
          let v = p.p_var in
          match v.v_ty.desc with
          | Func f when f.proto && not f.variadic ->
            let args = List.mapi (fun i _ -> Printf.sprintf "a%d" i) f.params in
            let params = match f.params with
              | [] -> "void"
              | ps -> String.concat ", " (List.map2 (fun a p ->
                  Typing.Cprint.ty_decl ~param:true ~name:a p.pty) args ps)
            in
            let spec = spec_of tu.program v in
            let call = Printf.sprintf "%s(%s)" name (String.concat ", " args) in
            pr "%s%s\n{\n  %s;\n}\n"
              (if spec.noreturn then "_Noreturn " else "")
              (Typing.Cprint.ty_decl ~name:(Printf.sprintf "%s%s(%s)" names.prefix name params)
                 f.ret)
              (if Ty.is_void f.ret then call else "return " ^ call)
          | Func f ->
            (* wasm32: the variable arguments are passed as a pointer to
               their buffer, which is the va_list: the original function
               is called with it, through a pointer of the same type in
               wasm, hidden from the compiler (a cast of the function
               itself is a direct call, the va_list then passed in a new
               buffer, as a variable argument) *)
            let wasm = match f.params with
              | ps when f.proto && f.variadic && ps <> [] ->
                let args = List.mapi (fun i _ -> Printf.sprintf "a%d" i) ps in
                let params = String.concat ", " (List.map2 (fun a p ->
                    Typing.Cprint.ty_decl ~param:true ~name:a p.pty) args ps) in
                let types = String.concat ", " (List.map (fun p ->
                    Typing.Cprint.ty_decl ~param:true p.pty) ps) in
                let spec = spec_of tu.program v in
                let fp = Typing.Cprint.ty_decl ~name:(Printf.sprintf "(*fp)(%s, __builtin_va_list)" types) f.ret in
                let cast = Typing.Cprint.ty_decl ~name:(Printf.sprintf "(*)(%s, __builtin_va_list)" types) f.ret in
                let call = Printf.sprintf "fp(%s, ap)" (String.concat ", " args) in
                let body =
                  Printf.sprintf "%s = (%s)%s;
  __asm__(\"\" : \"+r\"(fp));
  " fp cast name ^
                  if spec.noreturn then call ^ ";
  __builtin_unreachable();"
                  else if Ty.is_void f.ret then call ^ ";
  __builtin_va_end(ap);"
                  else Printf.sprintf "%s = %s;
  __builtin_va_end(ap);
  return r;"
                      (Typing.Cprint.ty_decl ~name:"r" f.ret) call in
                Some (Printf.sprintf "%s%s, ...)
{
  __builtin_va_list ap;
  __builtin_va_start(ap, %s);
  %s
}
"
                        (if spec.noreturn then "_Noreturn " else "")
                        (Typing.Cprint.ty_decl ~name:(Printf.sprintf "%s%s(%s" names.prefix name params) f.ret)
                        (List.nth args (List.length args - 1)) body)
              | _ -> None
            in
            thunks := (names.prefix ^ name, symbol_of p, wasm) :: !thunks
          | _ ->
            pr "%s\n{\n  return &%s;\n}\n"
              (Typing.Cprint.ty_decl ~name:(Printf.sprintf "%s%s(void)" names.prefix name)
                 (Ty.ptr v.v_ty))
              name)
        prims)
    t.tus;
  if !thunks <> [] then begin
    let thunks = List.rev !thunks in
    let asm directive jump =
      List.iter (fun (n, sym, _) ->
          pr "__asm__(\".pushsection .text\\n.globl %s\\n.type %s, %s\\n%s:\\n  %s\\n.popsection\");\n"
            n n directive n (jump sym))
        thunks
    in
    pr "\n/* Variadic primitives: thunks that jump to the original functions */\n";
    pr "#if defined(__x86_64__) && defined(__ELF__)\n";
    asm "@function" (fun s -> "jmp " ^ s ^ "@PLT");
    pr "#elif defined(__aarch64__) && defined(__ELF__)\n";
    asm "%function" (fun s -> "b " ^ s);
    pr "#elif defined(__x86_64__) && defined(_WIN32)\n";
    List.iter (fun (n, sym, _) ->
        pr "__asm__(\".text\\n.globl %s\\n.def %s; .scl 2; .type 32; .endef\\n%s:\\n  jmp %s\");\n"
          n n n sym)
      thunks;
    if List.for_all (fun (_, _, w) -> w <> None) thunks then begin
      pr "#elif defined(__wasm32__)\n";
      List.iter (fun (_, _, w) -> pr "%s" (Option.get w)) thunks
    end;
    pr "#else\n#error \"no thunks for the variadic primitives on this architecture\"\n#endif\n"
  end

(* Report *)

let size_of t = try Some (Ty.size t) with Ty.Incomplete -> None

let report names oc t =
  let pr fmt = Printf.fprintf oc fmt in
  let compartment = List.filter (fun tu -> tu.compartment) t.tus in
  let functions, reached = Hashtbl.fold (fun s n (f, r) ->
      if Ty.is_function n.n_var.v_ty then
        f + 1, if Hashtbl.mem t.reachable s then r + 1 else r
      else f, r) t.nodes (0, 0) in
  let short l =
    let l = List.rev l in
    let n = List.length l in
    String.concat ", " (List.filteri (fun i _ -> i < 4) l)
    ^ (if n > 4 then Printf.sprintf ", ... (%d)" n else "")
  in
  pr "Compartment: %d translation units, %d functions, %d reachable from %d entry points\n"
    (List.length compartment) functions reached (List.length t.entries);
  pr "\nEntry points:\n";
  List.iter (fun e ->
      let n = entry_node t e in
      let x = Hashtbl.find_opt t.exported e in
      let users = match x with
        | Some x -> "; used by " ^ short x.x_users
        | None -> ""
      in
      let access = match x with
        | Some {x_written = true; _} when is_variable n && settable n ->
          Printf.sprintf ", written (setter %s%s)" names.setter_prefix e
        | Some {x_written = true; _} when is_variable n -> ", written (no setter for an array)"
        | Some {x_addr = true; _} when is_variable n -> ", address taken"
        | _ -> ""
      in
      pr "  %s %s%s%s\n" (if is_variable n then "variable" else "function") e access users)
    t.entries;
  pr "\nHelpers, defined in the interface (%d):\n" (List.length t.helpers);
  List.iter (fun (_, d) -> pr "  %s\n" (defined_var d).v_name) t.helpers;
  let prims = sorted_prims t in
  let funs, data = List.partition (fun (_, p) -> is_function_prim p) prims in
  let origin name = match Hashtbl.find_opt t.outside_defs name with
    | Some tu -> "defined in " ^ tu.path
    | None -> "external"
  in
  pr "\nPrimitive functions (%d):\n" (List.length funs);
  List.iter (fun (name, p) ->
      Typing.Cprint.prepare p.p_tu.program;
      let f = match p.p_var.v_ty.desc with Func f -> f | _ -> assert false in
      pr "  %s;\n      %s%s%s; used by %s\n"
        (Typing.Cprint.ty_decl ~name p.p_var.v_ty) (origin name)
        (if f.variadic || not f.proto then ", variadic" else "")
        (if p.p_referenced then ", address taken" else "") (short p.p_users))
    funs;
  pr "\nPrimitive variables, through accessors (%d):\n" (List.length data);
  List.iter (fun (name, p) ->
      Typing.Cprint.prepare p.p_tu.program;
      pr "  %s;\n      %s; accessed through %s%s(); used by %s\n"
        (Typing.Cprint.ty_decl ~name p.p_var.v_ty) (origin name) names.prefix name
        (short p.p_users))
    data;
  let cbs = callbacks t in
  pr "\nCompartment functions passed to primitives (%d):\n" (List.length cbs);
  List.iter (fun (user, callee, fn) -> pr "  %s, passed to %s in %s\n" fn callee user) cbs;
  let st = state t in
  let total = List.fold_left (fun acc (_, n) ->
      acc + Option.value (size_of n.n_var.v_ty) ~default:0) 0 st in
  pr "\nCompartment state: %d variables, %d bytes\n" (List.length st) total;
  List.iter (fun (s, n) ->
      pr "  %s%s: %s bytes (%s)\n" n.n_var.v_name
        (match s with Int _ -> " [static]" | Ext _ -> "")
        (match size_of n.n_var.v_ty with Some s -> string_of_int s | None -> "?")
        (Filename.basename n.n_tu.path))
    st
