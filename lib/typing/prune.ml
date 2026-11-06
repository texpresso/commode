(* Removal of the dead declarations of a program: only what its roots need
   is kept, the roots being the definitions of external linkage (not the
   prototypes), the
   declarations the attributes keep (used, constructor...) and the asm of
   file scope. The rest (the declarations of the headers that the unit does
   not use, its unused static functions and variables) is dropped.

   The keys are the names of the file-scope variables and functions, of the
   typedefs, and the ids of the struct, union and enum types; a kept type
   keeps its whole definition. The identifiers in attributes and asm strings
   count as references. *)

open Types

type key =
  | K_var of string
  | K_typedef of string
  | K_tag of int

(* The identifiers of a string, as references of attributes and asm *)
let identifiers s =
  let ids = ref [] and n = String.length s and i = ref 0 in
  let ident c = c = '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
                || (c >= '0' && c <= '9') in
  while !i < n do
    if ident s.[!i] && not (s.[!i] >= '0' && s.[!i] <= '9') then begin
      let j = ref !i in
      while !j < n && ident s.[!j] do incr j done;
      ids := String.sub s !i (!j - !i) :: !ids;
      i := !j
    end else incr i
  done;
  !ids

(* The attributes that keep a declaration even if nothing refers to it *)
let keeping_attribute a =
  List.exists (fun id -> List.mem id
                  ["used"; "__used__"; "constructor"; "__constructor__";
                   "destructor"; "__destructor__"; "alias"; "__alias__"])
    (identifiers a)

let tag_id ty = match ty.desc with
  | Compound c -> Some c.c_id
  | Enum e -> Some e.e_id
  | _ -> None

let program (p : program) : program =
  (* the top-level tag that defines a type (itself, or the struct whose
     member defines it), and the enum of each constant *)
  let owner = Hashtbl.create 997 and enum_of = Hashtbl.create 997 in
  (* an untagged type is printed with the name of the typedef that follows
     its definition (Cprint.scan_decls), which is kept with it *)
  let named = Hashtbl.create 97 in
  let rec own top ty = match ty.desc with
    | Compound c when not (Hashtbl.mem owner c.c_id) ->
      Hashtbl.replace owner c.c_id top;
      Option.iter (fun l -> List.iter (fun m -> own top m.m_ty) l.members) c.c_layout
    | Enum e when not (Hashtbl.mem owner e.e_id) ->
      Hashtbl.replace owner e.e_id top;
      Option.iter (List.iter (fun (c, _) -> Hashtbl.replace enum_of c e.e_id)) e.e_consts
    | Array (t, _) | Vla (t, _) | Ptr t -> own top t
    | _ -> ()
  in
  let rec index = function
    | D_tag t :: rest ->
      Option.iter (fun id -> own id t) (tag_id t);
      begin match rest, tag_id t with
        | D_typedef {name; ty; _} :: _, Some id when ty.alias = None && tag_id ty = Some id ->
          Hashtbl.replace named id name
        | _ -> ()
      end;
      index rest
    | _ :: rest -> index rest
    | [] -> ()
  in
  index p;
  let marked = Hashtbl.create 997 in
  let queue = Queue.create () in
  let mark k = if not (Hashtbl.mem marked k) then begin
      Hashtbl.replace marked k (); Queue.add k queue end in
  let mark_tag id =
    let top = Option.value (Hashtbl.find_opt owner id) ~default:id in
    mark (K_tag id); mark (K_tag top);
    Option.iter (fun n -> mark (K_typedef n)) (Hashtbl.find_opt named top) in
  let mark_ids s = List.iter (fun id -> mark (K_var id); mark (K_typedef id)) (identifiers s) in
  (* the references of types, expressions and statements *)
  let rec ty t =
    Option.iter (fun (n, _) -> mark (K_typedef n)) t.alias;
    match t.desc with
    | Void | Bool | Int _ | Real _ | Complex _ -> ()
    | Enum e -> mark_tag e.e_id
    | Compound c -> mark_tag c.c_id
    | Ptr t | Array (t, _) -> ty t
    | Vla (t, e) -> ty t; Option.iter expr e
    | Func f -> ty f.ret; List.iter (fun p -> ty p.pty) f.params
  and members c =
    List.iter mark_ids c.c_attrs;
    Option.iter (fun l -> List.iter (fun m -> ty m.m_ty; List.iter mark_ids m.m_attrs)
                    l.members) c.c_layout
  and expr e =
    ty e.ty;
    match e.e with
    | Const_int _ | Const_float _ | String _ | Label_addr _ -> ()
    | Enum_const (c, _) -> Option.iter mark_tag (Hashtbl.find_opt enum_of c)
    | Var v -> if v.v_global || v.v_storage = Extern then mark (K_var v.v_name); ty v.v_ty
    | Sizeof_vla t -> ty t
    | Unop (_, a) | Incdec (_, a) | Decay a | Member (a, _) | Addr a | Deref a
    | Va_arg a -> expr a
    | Cast c -> expr c.arg
    | Binop (_, a, b) | Assign (_, a, b) | Comma (a, b) | Index (a, b) -> expr a; expr b
    | Cond (a, b, c) -> expr a; expr b; expr c
    | Call (f, args) -> expr f; List.iter expr args
    | Compound_literal i -> init i
    | Stmt_expr ss -> List.iter stmt ss
  and init = function
    | I_expr e -> expr e
    | I_array l -> List.iter (fun (_, i) -> init i) l
    | I_struct l -> List.iter (fun (_, i) -> init i) l
  and spec s = List.iter mark_ids (s.attrs @ s.decl_attrs)
  and decl = function
    | D_var {var; spec = s; ty = t; init = i; _} ->
      if var.v_global || var.v_storage = Extern then mark (K_var var.v_name);
      spec s; ty t; Option.iter init i
    | D_func {spec = s; ty = t; params; body; _} ->
      spec s; ty t; List.iter (fun v -> ty v.v_ty) params; stmt body
    | D_typedef {ty = t; attrs; _} -> ty t; List.iter mark_ids attrs
    | D_tag t -> ty t; (match t.desc with Compound c -> members c | _ -> ())
    | D_tag_decl t -> ty t
    | D_static_assert -> ()
    | D_asm ss -> List.iter mark_ids ss
  and stmt = function
    | S_skip | S_goto _ | S_break | S_continue | S_return None -> ()
    | S_expr e | S_return (Some e) | S_goto_computed e -> expr e
    | S_decl ds -> List.iter decl ds
    | S_block ss -> List.iter stmt ss
    | S_if (c, t, f) -> expr c; stmt t; Option.iter stmt f
    | S_while (c, b) | S_do (b, c) | S_switch (c, b) | S_case (c, b) -> expr c; stmt b
    | S_for {init; cond; step; body} ->
      stmt init; Option.iter expr cond; Option.iter expr step; stmt body
    | S_case_range (a, b, s) -> expr a; expr b; stmt s
    | S_default s | S_label (_, s) -> stmt s
    | S_asm a ->
      List.iter mark_ids a.a_template;
      let operand o = expr o.a_expr in
      Option.iter (List.iter operand) a.a_outputs;
      Option.iter (List.iter operand) a.a_inputs
  in
  let key_of = function
    | D_var {var; _} | D_func {var; _} -> Some (K_var var.v_name)
    | D_typedef {name; _} -> Some (K_typedef name)
    | D_tag t | D_tag_decl t -> Option.map (fun id -> K_tag id) (tag_id t)
    | D_static_assert | D_asm _ -> None
  in
  let root = function
    | D_func {storage; spec; _} ->
      (storage <> Static && not spec.inline)
      || List.exists keeping_attribute (spec.attrs @ spec.decl_attrs)
    | D_var {storage; spec; ty; _} ->
      (* (a prototype is a declaration, even without extern, as those of
         MinGW's headers) *)
      storage <> Static && storage <> Extern && (match ty.desc with Func _ -> false | _ -> true)
      || List.exists keeping_attribute (spec.attrs @ spec.decl_attrs)
    | D_asm _ -> true
    | D_typedef _ | D_tag _ | D_tag_decl _ | D_static_assert -> false
  in
  List.iter (fun d -> if root d then begin
      Option.iter mark (key_of d); decl d end) p;
  (* the declarations of the keys marked, until none is new *)
  let decls = Hashtbl.create 997 in
  List.iter (fun d -> Option.iter (fun k -> Hashtbl.add decls k d) (key_of d)) p;
  while not (Queue.is_empty queue) do
    let k = Queue.pop queue in
    List.iter decl (Hashtbl.find_all decls k)
  done;
  List.filter (fun d -> match d with
      | D_asm _ -> true
      | D_static_assert -> false
      | _ -> match key_of d with
        | Some k -> Hashtbl.mem marked k
        | None -> true) p
