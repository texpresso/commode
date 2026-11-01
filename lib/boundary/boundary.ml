(* Kernel boundary analysis.

   A kernel is a set of translation units that is meant to be transformed
   as a whole. The code of the kernel that is reachable from its entry
   points refers to symbols that it does not define: these are the
   primitives, that a port of the kernel has to provide. They are found by
   linking the elaborated translation units, as a linker would.

   - Symbols with external linkage are identified by name, the others by
     the id of their variable.
   - The entry points are given, or are the kernel symbols referred to by
     the translation units outside of the kernel, if any are given, or all
     the external functions of the kernel otherwise.
   - Compiler builtins, whose names start with __builtin_, are not
     primitives.

   The kernel can then be printed with the primitives renamed (by
   prefixing them, to avoid clashes with existing external functions) and
   without its unreachable definitions, together with a header declaring
   the primitives and the types they need. *)

open Typing.Types

type tu = {
  path: string;
  program: program;
  kernel: bool;
}

type sym =
  | Ext of string
  | Int of int

let is_external v = v.v_global && v.v_storage <> Static

let sym_of v = if is_external v then Ext v.v_name else Int v.v_id

let is_builtin name = String.starts_with ~prefix:"__builtin_" name

type use = Call | Ref

(* A definition of the kernel: a function, a global or static variable *)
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
  accessed: (int, unit) Hashtbl.t;
}

let rec strip e = match e.e with
  | Decay e | Cast {implicit = true; arg = e} -> strip e
  | _ -> e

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
        (* functions whose address escapes in the arguments *)
        List.iter (fun a ->
            let fns = { c with refs = []; escapes = []; statics = [] } in
            expr fns a;
            List.iter (function
                | (fn, Ref) when Typing.Types.Ty.is_function fn.v_ty ->
                  c.escapes <- (v, fn) :: c.escapes
                | _ -> ()) fns.refs;
            c.refs <- fns.refs @ c.refs;
            c.statics <- fns.statics @ c.statics;
            c.escapes <- fns.escapes @ c.escapes)
          args
      | _ -> expr c f; List.iter (expr c) args
    end
  | Unop (_, e) | Incdec (_, e) | Cast {arg = e; _} | Decay e | Member (e, _)
  | Addr e | Deref e | Va_arg e -> expr c e
  | Binop (_, a, b) | Assign (_, a, b) | Comma (a, b) | Index (a, b) ->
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

type t = {
  tus: tu list;
  (* kernel definitions *)
  nodes: (sym, node) Hashtbl.t;
  (* external symbols defined outside of the kernel, with their unit *)
  outside_defs: (string, tu) Hashtbl.t;
  (* structs and unions used by value, or whose members are accessed, by
     the kernel *)
  accessed: (int, unit) Hashtbl.t;
  entries: string list;
  reachable: (sym, unit) Hashtbl.t;
  (* primitives: name, declaration of the first unit that uses it, whether
     it is called, and the kernel definitions that use it *)
  prims: (string, prim) Hashtbl.t;
  (* kernel symbols referred to from outside *)
  exported: (string, unit) Hashtbl.t;
}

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
        let c = { refs = []; escapes = []; statics = []; accessed } in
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
            let c' = { refs = []; escapes = []; statics = []; accessed } in
            Option.iter (init c') i;
            f v c')
          c.statics
      end)
    tu.program

let display_name v = v.v_name

let analyze ?(entries = []) (tus : tu list) =
  let accessed = Hashtbl.create 97 in
  let nodes = Hashtbl.create 997 in
  let outside_defs = Hashtbl.create 97 in
  let outside_refs = Hashtbl.create 97 in
  List.iter (fun tu ->
      if tu.kernel then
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
            if is_external v then Hashtbl.replace outside_defs v.v_name tu;
            List.iter (fun (r, _) ->
                if is_external r then Hashtbl.replace outside_refs r.v_name ())
              c.refs))
    tus;
  let exported = Hashtbl.create 97 in
  Hashtbl.iter (fun name () ->
      if Hashtbl.mem nodes (Ext name) then Hashtbl.replace exported name ())
    outside_refs;
  let entries = match entries with
    | _ :: _ ->
      List.iter (fun e ->
          if not (Hashtbl.mem nodes (Ext e)) then
            failwith (Printf.sprintf "entry point '%s' is not defined by the kernel" e))
        entries;
      entries
    | [] when Hashtbl.length exported > 0 ->
      List.sort compare (List.of_seq (Hashtbl.to_seq_keys exported))
    | [] ->
      Hashtbl.fold (fun s n acc -> match s with
          | Ext name when Ty.is_function n.n_var.v_ty -> name :: acc
          | _ -> acc) nodes []
      |> List.sort compare
  in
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
            | Ext name when not (is_builtin name) ->
              let p = match Hashtbl.find_opt prims name with
                | Some p -> p
                | None ->
                  let p = { p_var = v; p_tu = n.n_tu; p_called = false;
                            p_referenced = false; p_users = [] } in
                  Hashtbl.add prims name p;
                  p
              in
              if use = Call then p.p_called <- true else p.p_referenced <- true;
              let user = display_name n.n_var in
              if not (List.mem user p.p_users) then p.p_users <- user :: p.p_users
            | Ext _ | Int _ -> ())
        n.n_refs
    end
  in
  List.iter (fun e -> visit (Ext e)) entries;
  { tus; nodes; outside_defs; accessed; entries; reachable; prims; exported }

let sorted_prims t =
  Hashtbl.fold (fun name p acc -> (name, p) :: acc) t.prims []
  |> List.sort (fun (a, _) (b, _) -> compare a b)

let is_function_prim p = Ty.is_function p.p_var.v_ty

(* Functions of the kernel whose address is passed to a primitive *)
let callbacks t =
  Hashtbl.fold (fun s n acc ->
      if Hashtbl.mem t.reachable s then
        List.fold_left (fun acc (callee, fn) ->
            if Hashtbl.mem t.prims callee.v_name
            && Hashtbl.mem t.nodes (sym_of fn) then
              (display_name n.n_var, callee.v_name, fn.v_name) :: acc
            else acc)
          acc n.n_escapes
      else acc)
    t.nodes []
  |> List.sort_uniq compare

(* The state of the kernel: its reachable variables *)
let state t =
  Hashtbl.fold (fun s n acc ->
      if Hashtbl.mem t.reachable s && not (Ty.is_function n.n_var.v_ty)
      then (s, n) :: acc else acc)
    t.nodes []
  |> List.sort (fun (_, a) (_, b) -> compare (a.n_tu.path, a.n_var.v_name)
                                       (b.n_tu.path, b.n_var.v_name))

(* Printing *)

let size_of t = try Some (Ty.size t) with Ty.Incomplete -> None

let report oc t =
  let pr fmt = Printf.fprintf oc fmt in
  let kernel = List.filter (fun tu -> tu.kernel) t.tus in
  let functions, reached = Hashtbl.fold (fun s n (f, r) ->
      if Ty.is_function n.n_var.v_ty then
        f + 1, if Hashtbl.mem t.reachable s then r + 1 else r
      else f, r) t.nodes (0, 0) in
  pr "Kernel: %d translation units, %d functions, %d reachable from %d entry points\n"
    (List.length kernel) functions reached (List.length t.entries);
  pr "\nEntry points:\n";
  List.iter (fun e -> pr "  %s\n" e) t.entries;
  let prims = sorted_prims t in
  let funs, data = List.partition (fun (_, p) -> is_function_prim p) prims in
  let origin name = match Hashtbl.find_opt t.outside_defs name with
    | Some tu -> "defined in " ^ tu.path
    | None -> "external"
  in
  let users p =
    let l = List.rev p.p_users in
    let n = List.length l in
    let shown = List.filteri (fun i _ -> i < 4) l in
    String.concat ", " shown ^ (if n > 4 then Printf.sprintf ", ... (%d)" n else "")
  in
  pr "\nPrimitive functions (%d):\n" (List.length funs);
  List.iter (fun (name, p) ->
      Typing.Cprint.prepare p.p_tu.program;
      pr "  %s;\n      %s%s; used by %s\n"
        (Typing.Cprint.ty_decl ~name p.p_var.v_ty) (origin name)
        (if p.p_referenced then ", address taken" else "") (users p))
    funs;
  pr "\nPrimitive data (%d):\n" (List.length data);
  List.iter (fun (name, p) ->
      Typing.Cprint.prepare p.p_tu.program;
      pr "  %s;\n      %s; used by %s\n"
        (Typing.Cprint.ty_decl ~name p.p_var.v_ty) (origin name) (users p))
    data;
  let cbs = callbacks t in
  pr "\nKernel functions passed to primitives (%d):\n" (List.length cbs);
  List.iter (fun (user, callee, fn) -> pr "  %s, passed to %s in %s\n" fn callee user) cbs;
  let shared = Hashtbl.fold (fun name () acc ->
      match Hashtbl.find_opt t.nodes (Ext name) with
      | Some n when not (Ty.is_function n.n_var.v_ty) -> name :: acc
      | _ -> acc) t.exported [] |> List.sort compare in
  pr "\nKernel variables used outside of the kernel (%d):\n" (List.length shared);
  List.iter (fun n -> pr "  %s\n" n) shared;
  let st = state t in
  let total = List.fold_left (fun acc (_, n) ->
      acc + Option.value (size_of n.n_var.v_ty) ~default:0) 0 st in
  pr "\nKernel state: %d variables, %d bytes\n" (List.length st) total;
  List.iter (fun (s, n) ->
      pr "  %s%s: %s bytes (%s)\n" n.n_var.v_name
        (match s with Int _ -> " [static]" | Ext _ -> "")
        (match size_of n.n_var.v_ty with Some s -> string_of_int s | None -> "?")
        (Filename.basename n.n_tu.path))
    st

(* The new names of the primitives in the kernel; data primitives are
   renamed only with [~rename_data:true], since their default
   implementation cannot be an alias *)
let renaming ?(rename_data = false) ~prefix t =
  let renamed name = match Hashtbl.find_opt t.prims name with
    | Some p -> is_function_prim p || rename_data
    | None -> false
  in
  (* the new names must not clash with existing symbols *)
  Hashtbl.iter (fun name p ->
      if renamed name then begin
        let n = prefix ^ name in
        if Hashtbl.mem t.nodes (Ext n) || Hashtbl.mem t.outside_defs n
        || Hashtbl.mem t.prims n then
          failwith (Printf.sprintf "renaming '%s' to '%s' clashes with an existing symbol"
                      name n);
        ignore p
      end)
    t.prims;
  fun v -> if is_external v && renamed v.v_name then Some (prefix ^ v.v_name) else None

(* Print a kernel unit with the primitives renamed, and without its
   unreachable definitions *)
let print_unit ~rename oc t tu =
  let config = { Typing.Cprint.default_config with rename } in
  let program = List.filter (fun d ->
      not (is_definition d) || Hashtbl.mem t.reachable (sym_of (defined_var d)))
      tu.program in
  Typing.Cprint.program ~config oc program

(* The header of the primitives: the declarations of the types they need,
   then their prototypes. A struct or union is defined if the kernel uses
   it by value or accesses its members, otherwise it is only declared. *)
let header ~rename ~guard oc t =
  let pr fmt = Printf.fprintf oc fmt in
  let fwd = Buffer.create 256 and body = Buffer.create 4096 and protos = Buffer.create 4096 in
  let emitted_fwd = Hashtbl.create 97 and emitted = Hashtbl.create 97 in
  let add buf lines = List.iter (fun l -> Buffer.add_string buf l; Buffer.add_char buf '\n') lines in
  let by_tu = Hashtbl.create 7 in
  List.iter (fun (name, p) ->
      Hashtbl.replace by_tu p.p_tu.path
        ((name, p) :: Option.value (Hashtbl.find_opt by_tu p.p_tu.path) ~default:[]))
    (sorted_prims t);
  List.iter (fun tu ->
      match Hashtbl.find_opt by_tu tu.path with
      | None -> ()
      | Some prims ->
        let prims = List.rev prims in
        Typing.Cprint.prepare ~config:{ Typing.Cprint.default_config with rename } tu.program;
        let typedefs = Hashtbl.create 97 and tags = Hashtbl.create 97 in
        List.iter (fun d -> match d with
            | D_typedef {name; ty; _} -> Hashtbl.replace typedefs name ty
            | D_tag {desc = Compound c; _} -> Hashtbl.replace tags c.c_id d
            | D_tag {desc = Enum e; _} -> Hashtbl.replace tags e.e_id d
            | _ -> ())
          tu.program;
        let need_typedef = Hashtbl.create 97 and need_tag = Hashtbl.create 97 in
        let need_fwd = Hashtbl.create 97 in
        let rec need ~complete ty =
          match ty.alias with
          | Some (n, _) when Hashtbl.mem typedefs n ->
            if not (Hashtbl.mem need_typedef (n, complete)) then begin
              Hashtbl.add need_typedef (n, complete) ();
              need ~complete (Hashtbl.find typedefs n)
            end
          | _ ->
            match ty.desc with
            | Ptr t -> need ~complete:false t
            | Array (t, _) | Vla (t, _) -> need ~complete t
            | Func f ->
              need ~complete:true f.ret;
              List.iter (fun p -> need ~complete:true p.pty) f.params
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
        List.iter (fun (_, p) -> need ~complete:true p.p_var.v_ty) prims;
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
        List.iter (fun (name, p) ->
            (* the specifiers of a declaration of the primitive *)
            let spec = List.find_map (function
                | D_var {var; spec; _} when var == p.p_var -> Some spec
                | _ -> None) tu.program |> Option.value ~default:no_spec in
            let spec = { spec with inline = false; asm_label = None } in
            let users = String.concat ", " (List.rev p.p_users) in
            let users = if String.length users > 60 then String.sub users 0 57 ^ "..." else users in
            add protos [Printf.sprintf "/* %s, used by %s */" name users];
            add protos (Typing.Cprint.decl_lines 0
                          (D_var {var = p.p_var; storage = Extern; spec;
                                  ty = p.p_var.v_ty; init = None})))
          prims)
    t.tus;
  pr "/* Primitives of the kernel, generated by commode */\n\n";
  pr "#ifndef %s\n#define %s\n\n" guard guard;
  if Buffer.length fwd > 0 then pr "%s\n" (Buffer.contents fwd);
  if Buffer.length body > 0 then pr "%s\n" (Buffer.contents body);
  pr "%s\n#endif\n" (Buffer.contents protos)

(* A default implementation of the renamed function primitives: each one
   jumps to the original function, which works for variadic functions *)
let thunks ~rename oc t =
  let pr fmt = Printf.fprintf oc fmt in
  let target = !Target.current in
  let jump = match target.name with
    | "x86_64-linux" -> fun s -> "jmp " ^ s ^ "@PLT"
    | "aarch64-linux" -> fun s -> "b " ^ s
    | n -> failwith (Printf.sprintf "no thunks for target %s" n)
  in
  pr "/* Default primitives, generated by commode: aliases of the original\n   functions */\n";
  pr "  .text\n";
  List.iter (fun (name, p) ->
      match rename p.p_var with
      | Some n when is_function_prim p ->
        (* the symbol of the original function, after its asm label *)
        let label = List.find_map (function
            | D_var {var; spec = {asm_label = Some l; _}; _} when var == p.p_var -> Some l
            | _ -> None) p.p_tu.program in
        let sym = match label with
          | Some ls ->
            String.concat "" (List.map (fun l -> String.sub l 1 (String.length l - 2)) ls)
          | None -> name
        in
        pr "  .globl %s\n  .type %s, @function\n%s:\n  %s\n" n n n (jump sym)
      | _ -> ())
    (sorted_prims t);
  pr "  .section .note.GNU-stack,\"\",@progbits\n"
