(* Make a compartment resumable at a label of one of its functions.

   Checkpoints are taken only between compartment calls. To checkpoint during a
   long computation, the compartment yields at a given label, FUNC:LABEL, and
   its entry point returns; calling it again resumes the computation
   there.

   The chain of functions from the entry point to FUNC is found by walking
   up the call graph: each function of the chain must have a single call
   site, in the next one up, and the topmost one is an entry point. The
   other call sites of a function of the chain, and its address, go to a
   copy without the resume points, NAME__plain, when the chain goes
   through only one of its callers. Then:
   - at LABEL, if the runtime says it is time to yield, the compartment is
     marked suspended and FUNC returns; each function of the chain returns
     right after its call to the next one when the compartment is suspended;
   - each function of the chain starts by jumping back to its resume
     point, its call to the next one, or LABEL for FUNC, when the compartment
     is suspended;
   - the locals that may be live at the resume point, those declared
     before it in the blocks enclosing it, and the parameters, become
     static variables: part of the state of the compartment, saved by the trail.
     The functions of the chain are not recursive, so this does not change
     their meaning.
   This runs before the boundary analysis, which then sees the new
   variables. *)

open Typing.Types

let prefix = "retcon_trail_"

let runtime_var name ty =
  { v_name = prefix ^ name; v_id = fresh_id (); v_storage = Extern; v_global = true;
    v_align = None; v_defined = false; v_ty = ty }

let runtime_fn name ret =
  runtime_var name (Ty.mk (Func { ret; params = []; proto = true; variadic = false }))

let countdown = lazy (runtime_var "countdown" Ty.long)
let suspended = lazy (runtime_var "suspended" Ty.int)
let should_yield = lazy (runtime_fn "should_yield" Ty.int)
let suspend = lazy (runtime_fn "suspend" Ty.void)
let resumed = lazy (runtime_fn "resumed" Ty.void)

let var_expr v = Expr.mk v.v_ty (Var v)
let call f = Boundary.call_of (Lazy.force f) [] (match (Lazy.force f).v_ty.desc with
    | Func f -> f.ret | _ -> assert false)
let assign v e = Expr.mk v.v_ty (Assign (None, var_expr v, e))

let fail fmt = Printf.ksprintf failwith ("-resume: " ^^ fmt)

(* Functions *)

type fn = {
  unit: int;
  name: string;
  var: var;
}

(* The function a variable names: external ones by name, static ones by
   unit and id *)
let key unit v = if Boundary.is_external v then `Ext v.v_name else `Int (unit, v.v_id)

(* The call sites of the functions of the compartment: callee key -> (caller,
   is it a direct call) list *)
let call_sites programs =
  let sites = Hashtbl.create 997 in
  List.iteri (fun unit (p : program) ->
      List.iter (function
          | D_func {var = caller; body; _} ->
            let caller = { unit; name = caller.v_name; var = caller } in
            let add v direct =
              let k = key unit v in
              Hashtbl.replace sites k ((caller, direct) ::
                                       Option.value (Hashtbl.find_opt sites k) ~default:[]) in
            ignore (Typing.Rewrite.stmt (fun e ->
                (match e.e with
                 | Call (f, _) ->
                   (match (Boundary.strip f).e with
                    | Var v when Ty.is_function v.v_ty -> add v true
                    | _ -> ())
                 | Var v when Ty.is_function v.v_ty -> add v false
                 | _ -> ());
                e) body)
          | _ -> ())
        p)
    programs;
  sites

let find_function programs name =
  let found = ref [] in
  List.iteri (fun unit (p : program) ->
      List.iter (function
          | D_func {var; _} when var.v_name = name -> found := { unit; name; var } :: !found
          | _ -> ())
        p)
    programs;
  match !found with
  | [f] -> f
  | [] -> fail "no function '%s' in the compartment" name
  | _ -> fail "several functions '%s'" name

let same_caller a b = a.unit = b.unit && a.var == b.var

(* The chain from the entry point down to [f], and the functions of the
   chain that are also called from elsewhere, or whose address is taken:
   when a function has several callers, the chain goes through the only
   one from which it reaches an entry point *)
let chain ~entries programs f =
  let sites = call_sites programs in
  let rec up f acc =
    let l = Option.value (Hashtbl.find_opt sites (key f.unit f.var)) ~default:[] in
    (* a call is also a reference to the function *)
    let calls = List.filter snd l in
    let referenced = List.length l > 2 * List.length calls in
    let callers = List.fold_left (fun cs (c, _) ->
        if List.exists (same_caller c) cs then cs else cs @ [c]) [] calls in
    let through c =
      let n = List.length (List.filter (fun (c', _) -> same_caller c c') calls) in
      if n > 1 then fail "'%s' has several call sites in '%s'" f.name c.name;
      let chain, cloned = up c (f :: acc) in
      chain, if referenced || List.length callers > 1 then f :: cloned else cloned
    in
    match callers with
    | [] when referenced -> fail "the address of '%s' is taken" f.name
    (* without a list, the entry points are the external functions *)
    | [] when not (Boundary.is_external f.var && (entries = [] || List.mem f.name entries)) ->
      fail "'%s' is not called, and not an entry point" f.name
    | [] -> f :: acc, []
    | [c] ->
      if List.exists (same_caller c) (f :: acc) then fail "'%s' is recursive" c.name;
      through c
    | _ ->
      (* the recursive calls go to the copy *)
      let callers = List.filter (fun c -> not (List.exists (same_caller c) (f :: acc))) callers in
      match List.filter_map (fun c ->
          try Some (c, through c) with Failure _ -> None) callers with
      | [(_, r)] -> r
      | [] -> fail "'%s' is reached from no entry point through its callers, %s" f.name
                (String.concat ", " (List.map (fun c -> c.name) callers))
      | l -> fail "'%s' is reached from the entry points through several callers, %s" f.name
               (String.concat ", " (List.map (fun (c, _) -> c.name) l))
  in
  let chain, cloned = up f [] in
  (* the copies call the copies of the functions below them *)
  let rec below = function
    | g :: rest when List.exists (same_caller g) cloned -> g :: rest
    | _ :: rest -> below rest
    | [] -> [] in
  chain, below chain

(* Statements *)

(* Whether [s] is the resume point *)
type target = Label of string | Call_to of var

(* the same function: external ones may be declared in other units *)
let same_fn v w =
  v == w || (Boundary.is_external v && Boundary.is_external w && v.v_name = w.v_name)

let is_call_to v e = match (Boundary.strip e).e with
  | Call (f, _) -> (match (Boundary.strip f).e with Var w -> same_fn v w | _ -> false)
  | _ -> false

let is_target target s = match target, s with
  | Label l, S_label (l', _) -> l = l'
  | Call_to v, S_expr e ->
    is_call_to v e || (match e.e with Assign (None, _, c) -> is_call_to v c | _ -> false)
  | _ -> false

let decl_vars ds = List.filter_map (function
    | D_var {var; storage = (Auto | Register); _} when not var.v_global -> Some var
    | _ -> None) ds

(* The locals declared before the target in the blocks enclosing it, or
   None if the target is not in [s] *)
let rec live_locals target s =
  if is_target target s then Some []
  else match s with
    | S_block ss ->
      let rec go acc = function
        | [] -> None
        | s :: rest ->
          match live_locals target s with
          | Some inner -> Some (acc @ inner)
          | None ->
            let acc = match s with S_decl ds -> acc @ decl_vars ds | _ -> acc in
            go acc rest
      in
      go [] ss
    | S_for {init; body; _} ->
      Option.map (fun inner ->
          (match init with S_decl ds -> decl_vars ds | _ -> []) @ inner)
        (live_locals target body)
    | S_if (_, a, b) ->
      (match live_locals target a with
       | Some l -> Some l
       | None -> Option.bind b (live_locals target))
    | S_while (_, b) | S_do (b, _) | S_switch (_, b) | S_case (_, b) | S_default b
    | S_label (_, b) | S_case_range (_, _, b) -> live_locals target b
    | S_skip | S_expr _ | S_decl _ | S_goto _ | S_break | S_continue | S_return _
    | S_goto_computed _ | S_asm _ -> None

(* Replace the declarations of the hoisted locals by assignments *)
let rec map_decls hoisted s =
  let m = map_decls hoisted in
  let decl d = match d with
    | D_var {var; init; _} when Hashtbl.mem hoisted var.v_id ->
      let v' = Hashtbl.find hoisted var.v_id in
      begin match init with
        | None -> None
        | Some (I_expr e) -> Some (S_expr (assign v' e))
        | Some i when not (Ty.is_array var.v_ty) ->
          Some (S_expr (assign v' (Expr.mk var.v_ty (Compound_literal i))))
        | Some _ -> fail "cannot move the initialized array '%s'" var.v_name
      end
    | _ -> Some (S_decl [d])
  in
  (* the statements replacing a declaration, in the block of its scope *)
  let decl_stmts ds = List.filter_map decl ds in
  match s with
  | S_decl ds ->
    begin match decl_stmts ds with
      | [] -> S_skip
      | [s] -> s
      | l -> S_block l
    end
  | S_block ss ->
    S_block (List.concat_map (function
        | S_decl ds -> decl_stmts ds
        | s -> [m s]) ss)
  | S_if (c, a, b) -> S_if (c, m a, Option.map m b)
  | S_while (c, b) -> S_while (c, m b)
  | S_do (b, c) -> S_do (m b, c)
  | S_for f -> S_for { f with init = m f.init; body = m f.body }
  | S_switch (c, b) -> S_switch (c, m b)
  | S_case (c, b) -> S_case (c, m b)
  | S_case_range (a, b, s) -> S_case_range (a, b, m s)
  | S_default b -> S_default (m b)
  | S_label (l, b) -> S_label (l, m b)
  | S_skip | S_expr _ | S_goto _ | S_break | S_continue | S_return _
  | S_goto_computed _ | S_asm _ -> s

(* Replace the target by [f target] *)
let rec map_target target f s =
  if is_target target s then f s
  else
    let m = map_target target f in
    match s with
    | S_block ss -> S_block (List.map m ss)
    | S_if (c, a, b) -> S_if (c, m a, Option.map m b)
    | S_while (c, b) -> S_while (c, m b)
    | S_do (b, c) -> S_do (m b, c)
    | S_for fr -> S_for { fr with body = m fr.body }
    | S_switch (c, b) -> S_switch (c, m b)
    | S_case (c, b) -> S_case (c, m b)
    | S_case_range (a, b, s) -> S_case_range (a, b, m s)
    | S_default b -> S_default (m b)
    | S_label (l, b) -> S_label (l, m b)
    | S_skip | S_expr _ | S_decl _ | S_goto _ | S_break | S_continue | S_return _
    | S_goto_computed _ | S_asm _ -> s

let resume_label = "retcon_resume"

(* Split [T x = next(...);] into [T x; x = next(...);], in the same block *)
let rec split_call_decls next s =
  let m = split_call_decls next in
  let calls e = match e.e with Call _ -> is_call_to next e | _ -> false in
  let split = function
    | S_decl [D_var ({var; init = Some (I_expr e); _} as d)] when calls e ->
      [S_decl [D_var { d with init = None }];
       S_expr (Expr.mk var.v_ty (Assign (None, Expr.mk var.v_ty (Var var), e)))]
    | S_decl ds when List.exists (function
        | D_var {init = Some (I_expr e); _} -> calls e | _ -> false) ds ->
      fail "the call of '%s' is in a declaration of several variables" next.v_name
    | s -> [m s]
  in
  match s with
  | S_block ss -> S_block (List.concat_map split ss)
  | S_if (c, a, b) -> S_if (c, m a, Option.map m b)
  | S_while (c, b) -> S_while (c, m b)
  | S_do (b, c) -> S_do (m b, c)
  | S_for f -> S_for { f with body = m f.body }
  | S_switch (c, b) -> S_switch (c, m b)
  | S_case (c, b) -> S_case (c, m b)
  | S_case_range (a, b, s) -> S_case_range (a, b, m s)
  | S_default b -> S_default (m b)
  | S_label (l, b) -> S_label (l, m b)
  | _ -> s

(* Transform one function of the chain; [next] is the function it calls,
   None for FUNC. Returns the new static variables and the new function. *)
let transform_fn ~label ~next (d : decl) =
  match d with
  | D_func ({var = f; params; body; ty; _} as fd) ->
    let target = match next with
      | Some n -> Call_to n.var
      | None -> Label label in
    let body = match next with
      | Some n -> split_call_decls n.var body
      | None -> body in
    (* the call is evaluated again when resuming *)
    let rec check s = match s with
      | S_expr e when is_target target s ->
        let call = match e.e with Assign (_, lhs, c) when Log.pure lhs -> c | _ -> e in
        (match (Boundary.strip call).e with
         | Call (_, args) when List.for_all Log.pure args -> ()
         | _ -> fail "the call of '%s' in '%s' has side effects besides the call"
                  (Option.get next).name f.v_name)
      | _ -> ignore (map_target target (fun s -> check s; s) s)
    in
    if next <> None then check body;
    let locals = match live_locals target body with
      | Some l -> l
      | None -> (match next with
          | Some n -> fail "the call of '%s' in '%s' is not a statement" n.name f.v_name
          | None -> fail "no label '%s' in '%s'" label f.v_name) in
    (* the new static variables *)
    let names = Hashtbl.create 17 in
    let static v =
      if Ty.is_variably_modified v.v_ty then fail "cannot move the VLA '%s'" v.v_name;
      let base = f.v_name ^ "__" ^ v.v_name in
      let n = Option.value (Hashtbl.find_opt names base) ~default:0 in
      Hashtbl.replace names base (n + 1);
      let name = if n = 0 then base else Printf.sprintf "%s_%d" base n in
      { v with v_name = name; v_id = fresh_id (); v_global = true; v_storage = Static;
               v_ty = Ty.unqual v.v_ty }
    in
    let hoisted = Hashtbl.create 17 in
    let statics = List.map (fun v ->
        let v' = static v in
        Hashtbl.replace hoisted v.v_id v';
        v, v') (params @ locals) in
    let ret = match ty.desc with Func fty -> fty.ret | _ -> assert false in
    let result =
      if Ty.is_void ret then None
      else Some (static { f with v_name = "result"; v_ty = ret }) in
    let return_suspended = S_return (Option.map var_expr result) in
    let resume_point s =
      match next with
      | None ->
        (* LABEL: if (--countdown <= 0 && should_yield()) { suspend(); return; } *)
        let s = match s with S_label (_, b) -> b | _ -> assert false in
        let dec = Expr.mk Ty.long (Incdec (Pre_dec, var_expr (Lazy.force countdown))) in
        let cond = Expr.mk Ty.int
            (Binop (Land, Expr.mk Ty.int (Binop (Le, dec, Expr.int_const Ty.long 0L)),
                    call should_yield)) in
        S_label (label, S_block [
            S_if (cond, S_block [S_expr (call suspend); return_suspended], None);
            S_label (resume_label, s)])
      | Some _ ->
        S_block [
          S_label (resume_label, s);
          S_if (var_expr (Lazy.force suspended), return_suspended, None)]
    in
    let body = map_target target resume_point (map_decls hoisted body) in
    let body = Typing.Rewrite.stmt (fun e -> match e.e with
        | Var v when Hashtbl.mem hoisted v.v_id ->
          { e with e = Var (Hashtbl.find hoisted v.v_id) }
        | _ -> e) body in
    (* on entry: resume, or copy the parameters *)
    let jump = S_goto resume_label in
    let on_resume = match next with
      | None -> S_block [S_expr (call resumed); jump]
      | Some _ -> jump in
    let copies = List.filter_map (fun (v, v') ->
        if List.memq v params then Some (S_expr (assign v' (var_expr v))) else None)
        statics in
    let body = S_block ([S_if (var_expr (Lazy.force suspended), on_resume, None)]
                        @ copies @ [body]) in
    let statics = List.map snd statics @ Option.to_list result in
    let decls = List.map (fun v ->
        D_var {var = v; storage = Static; spec = no_spec; ty = v.v_ty; init = None}) statics in
    decls, D_func { fd with body }
  | _ -> assert false

(* The copy of a function of the chain, for its other callers: the same
   function, without the resume points *)
let copy_name name = name ^ "__plain"

let copy_fn v' (d : decl) = match d with
  | D_func ({var; params; body; _} as fd) ->
    let rec statics s = match s with
      | S_decl ds -> List.exists (function D_var {storage = Static; _} -> true | _ -> false) ds
      | S_block ss -> List.exists statics ss
      | S_if (_, a, b) -> statics a || Option.fold ~none:false ~some:statics b
      | S_while (_, b) | S_do (b, _) | S_switch (_, b) | S_case (_, b) | S_default b
      | S_label (_, b) | S_case_range (_, _, b) -> statics b
      | S_for {init; body; _} -> statics init || statics body
      | _ -> false in
    if statics body then fail "cannot copy '%s', which has static locals" var.v_name;
    let fresh = List.map (fun p -> p, { p with v_id = fresh_id () }) params in
    let body = Typing.Rewrite.stmt (fun e -> match e.e with
        | Var v -> (match List.assq_opt v fresh with
            | Some p' -> { e with e = Var p' }
            | None -> e)
        | _ -> e) body in
    D_func { fd with var = v'; params = List.map snd fresh; body }
  | _ -> assert false

(* Make the compartment resumable at [func]:[label] *)
let transform ~entries ~func ~label (programs : program list) =
  let f = find_function programs func in
  let chain, cloned = chain ~entries programs f in
  (* the copies, by key *)
  let copies = Hashtbl.create 7 in
  List.iter (fun g ->
      Hashtbl.replace copies (key g.unit g.var)
        { g.var with v_name = copy_name g.name; v_id = fresh_id () })
    cloned;
  let copy unit v = Hashtbl.find_opt copies (key unit v) in
  (* the references to the functions of [cloned], but [keep], go to their
     copies *)
  let redirect ?keep unit d = Typing.Rewrite.decl (fun e -> match e.e with
      | Var v when Ty.is_function v.v_ty
                   && not (match keep with Some k -> same_fn k.var v | None -> false) ->
        (match copy unit v with Some v' -> { e with e = Var v' } | None -> e)
      | _ -> e) d in
  let next_of = Hashtbl.create 7 in
  let rec link = function
    | a :: (b :: _ as rest) -> Hashtbl.replace next_of (a.unit, a.var.v_id) b; link rest
    | _ -> () in
  link chain;
  let runtime = List.map Boundary.extern_decl
      (List.map Lazy.force [countdown; suspended; should_yield; suspend; resumed]) in
  let programs = List.mapi (fun unit (p : program) ->
      let changed = ref false in
      let p = List.concat_map (fun d -> match d with
          | D_func {var; _}
            when List.exists (fun g -> g.unit = unit && g.var == var) chain ->
            changed := true;
            let next = Hashtbl.find_opt next_of (unit, var.v_id) in
            let proto, copied = match copy unit var with
              | Some v' ->
                let storage = if v'.v_storage = Static then Static else Extern in
                [D_var {var = v'; storage; spec = no_spec; ty = v'.v_ty; init = None}],
                [copy_fn v' (redirect unit d)]
              | None -> [], [] in
            let decls, d = transform_fn ~label ~next (redirect ?keep:next unit d) in
            proto @ decls @ [d] @ copied
          | D_var ({var; _} as dv) when Ty.is_function var.v_ty ->
            (* the declarations of the copies follow those of the functions *)
            [redirect unit d] @ (match copy unit var with
                | Some v' -> [D_var { dv with var = v' }]
                | None -> [])
          | d -> [redirect unit d]) p in
      if !changed then runtime @ p else p)
      programs in
  List.map (fun g -> g.name) chain, List.map (fun g -> copy_name g.name) cloned, programs
