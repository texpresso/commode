(* The naive trail: make a compartment backtrackable by logging its mutations.

   Checkpoints are taken, and backtracked to, only when no compartment function
   is running, so only the memory of the compartment needs restoring, not its
   stack. The runtime (runtime/retcon_trail.c) knows this memory as
   regions: the variables of the compartment, which each unit registers, and
   the blocks it allocates. The compartment is transformed so that:
   - a store that may reach this memory, because its target is not a local
     object, first passes the address of its target to the runtime:
     [lhs = rhs] becomes [*(T * )retcon_trail_store(&lhs, sizeof(T)) = rhs];
     the runtime logs the old contents of the words it touches, once per
     checkpoint; when the target is part of a variable, the runtime is
     given the variable and the stamps of its words, kept in a companion
     array, to log without looking the address up;
   - a call to a primitive passes the pointers to objects that it may
     write the same way; the extent of buffers (char or void pointers) is
     unknown, they are only reported;
   - allocation functions and the libc functions writing through pointers
     are redirected to the runtime, which logs what they write;
   - optionally, the stdio and clock functions are redirected to the
     restorable I/O of the runtime (runtime/retcon_io.c), which the units
     of the outside that do the I/O of the compartment can use too;
   - static local variables are moved to file scope, to be registered;
   - the functions that may run for an unbounded time, given by the user,
     poll a stop flag; when it is set, the running compartment call is
     interrupted: it jumps back to its entry point, which returns.

   Annotations, in a separate file, describe what the analysis cannot
   find. One per line, # starts a comment:
   - [gives PRIM PARAM...]: the blocks passed to the primitive PRIM as
     these parameters leave the compartment, the primitive frees or keeps them;
     backtracking does not free them;
   - [writes PRIM PARAM SIZE]: PRIM writes at most SIZE bytes through
     PARAM, which are logged before the call; SIZE is a number, another
     parameter (whose argument must have no side effects), or [string]:
     the length of the string PARAM points to, with its terminating zero;
   - [reads PRIM PARAM...]: PRIM does not write through these parameters.
   A PARAM is a name, or [@N], the Nth parameter (from 1), for the
   prototypes without names (musl's).
   - [snapshot VAR...]: VAR, a variable of the compartment, is copied at each
     checkpoint instead of logging its stores; [snapshot-up-to BYTES]:
     the variables of at most BYTES bytes are too;
   - [transient VAR...]: the value of VAR, a variable of the compartment, is
     dead between the compartment calls (always set before it is read): its
     stores are not logged, and it is neither restored nor hashed;
   - [deferred PRIM...]: the calls of PRIM, statements, cannot be undone
     (they free or close objects of the outside): while a checkpoint is
     live, they are made when none is anymore, unless a backtrack cancels
     them; PRIM takes at most 4 integer or pointer arguments;
   - [undone PRIM DESTRUCTOR]: PRIM makes an object of the outside, which
     its pointer result is: if a backtrack undoes the call, the object is
     destroyed by calling the primitive DESTRUCTOR with it (otherwise it
     would leak, the compartment's references to it undone);
   - [array VAR...]: VAR is a pointer of the compartment state, to an array
     whose elements are stored into as [VAR[i]] (or members of it): such a
     store logs the whole element, once per checkpoint, and checks inline
     the stamp of the element, kept by the runtime in a side array of the
     block, and a cache of the block in which VAR points, instead of
     looking the block up;
   - [stack VAR TOP]: VAR is an array variable (as with [array]) whose
     elements of index TOP and above, TOP an integer variable of the
     compartment, are dead wherever a checkpoint can be taken (between the
     compartment calls and at the polls): the first store into one of them
     after a checkpoint is not logged, and the hash skips them;
   - [gap VAR LO HI]: VAR is an array variable whose elements of indices
     strictly between LO and HI, integer variables of the compartment, are dead
     wherever a checkpoint can be taken, the gap only shrinking: their
     stores are not logged, and the hash skips them (with their tags);
   - [alias PRIM F]: the calls of the primitive PRIM in the compartment are
     calls of F, with the same type: for the allocators of a library
     outside the compartment (xmalloc for malloc), so that the blocks of the
     compartment are allocated by the runtime;
   - [untracked TAG...]: the stores into the structures of these tags (or
     their members) are not logged: they must lie in volatile blocks,
     which the compartment registers with retcon_trail_volatile and the runtime
     copies at each checkpoint (the state of the threads of an
     interpreter).
   By default, the pointee of a pointer parameter is logged, if it is
   complete and not a buffer (char or void). *)

open Typing.Types

let prefix = "retcon_trail_"
let io_prefix = "retcon_io_"
let is_runtime name =
  String.starts_with ~prefix name || String.starts_with ~prefix:io_prefix name

let redirected = [
  "malloc"; "calloc"; "realloc"; "free"; "strdup"; "strndup";
  "memcpy"; "memmove"; "memset"; "qsort"; "strcpy"; "strncpy"; "strcat"; "strncat";
  "sprintf"; "snprintf"; "vsprintf"; "vsnprintf"; "strftime";
]

(* The stdio and clock functions, redirected to the restorable I/O of the
   runtime (runtime/retcon_io.c), with the variants that have the same
   behavior there *)
let io_functions =
  List.map (fun f -> f, f) [
    "fopen"; "freopen"; "fclose"; "flockfile"; "funlockfile"; "setvbuf"; "fread"; "fwrite"; "fgetc"; "getc"; "ungetc"; "fgets";
    "fputc"; "putc"; "putchar"; "fputs"; "puts"; "vfprintf"; "fprintf";
    "vprintf"; "printf"; "fflush"; "fseek"; "fseeko"; "ftell"; "ftello";
    "fseeko64"; "ftello64";
    "rewind"; "feof"; "ferror"; "clearerr"; "fileno"; "fstat"; "fstat64";
    "gettimeofday"; "time"; "clock_gettime";
  ] @ [
    (* fseeko64 and ftello64 are not fseeko and ftello where off_t has 32
       bits (Windows) *)
    "fopen64", "fopen"; "freopen64", "freopen";
    "getc_unlocked", "getc"; "fgetc_unlocked", "fgetc"; "putc_unlocked", "putc";
    "fputc_unlocked", "fputc"; "putchar_unlocked", "putchar";
    "fread_unlocked", "fread"; "fwrite_unlocked", "fwrite"; "fputs_unlocked", "fputs";
    "fflush_unlocked", "fflush"; "feof_unlocked", "feof"; "ferror_unlocked", "ferror";
    "clearerr_unlocked", "clearerr"; "fileno_unlocked", "fileno";
  ]

(* Rename the external functions of [p] given by [names], an association
   list from their names to the new ones *)
let redirect names (p : program) =
  let vars = Hashtbl.create 17 in
  let redirect v =
    match List.assoc_opt v.v_name names with
    | Some name when Boundary.is_external v ->
      begin match Hashtbl.find_opt vars v.v_id with
        | Some v' -> v'
        | None ->
          let v' = { v with v_name = name } in
          Hashtbl.add vars v.v_id v';
          v'
      end
    | _ -> v
  in
  let p = List.map (function
      (* (the runtime is not in a DLL) *)
      | D_var ({var; spec; _} as d) when redirect var != var ->
        D_var { d with var = redirect var;
                       spec = { (Boundary.not_imported spec) with asm_label = None } }
      | D_func ({var; spec; _} as d) when redirect var != var ->
        D_func { d with var = redirect var;
                        spec = { (Boundary.not_imported spec) with asm_label = None } }
      | d -> d) p in
  Typing.Rewrite.program (fun e -> match e.e with
      | Var v -> { e with e = Var (redirect v) }
      | _ -> e) p

(* Redirect the I/O of a unit, of the compartment or of its outside, to the
   runtime *)
let redirect_io p =
  redirect (List.map (fun (f, g) -> f, io_prefix ^ g) io_functions) p

(* Redirect the calls of the compartment to the runtime, before the analysis,
   after renaming the functions of [aliases] (the allocators of a library,
   to those of the C library); with [io], its I/O too *)
let prepare ?(io = false) ?(aliases = []) (p : program) =
  let p = if aliases = [] then p else redirect aliases p in
  let p = redirect (List.map (fun f -> f, prefix ^ f) redirected) p in
  if io then redirect_io p else p

(* Annotations *)

type size =
  | Bytes of int
  | Param of string
  | String

type action =
  | Give
  | Write of size
  | Read

type annotations = {
  (* primitive, parameter, and what the primitive does with it *)
  prims : (string * string * action) list;
  (* the variables pointing to arrays whose elements are logged whole *)
  arrays : string list;
  (* the variables copied at each checkpoint, by name, and those of at
     most this size *)
  snapshots : string list;
  snapshot_up_to : int;
  (* the variables whose value is dead between the compartment calls *)
  transients : string list;
  (* the stacks: array variables and their tops *)
  stacks : (string * string) list;
  (* the gaps: array variables and the bounds of their dead elements *)
  gaps : (string * string * string) list;
  (* the primitives whose calls are deferred while a checkpoint is live *)
  deferred : string list;
  (* the primitives making objects of the outside, with their destructors *)
  undone : (string * string) list;
  (* the primitives called as others, by name *)
  aliases : (string * string) list;
  (* the tags of the structures whose stores are not logged *)
  untracked : string list;
}

let no_annotations =
  { prims = []; arrays = []; snapshots = []; snapshot_up_to = 0; transients = []; stacks = []; gaps = [];
    deferred = []; undone = []; aliases = []; untracked = [] }

let parse_annotations path =
  let l = ref [] and arrays = ref [] and snapshots = ref [] and up_to = ref 0
  and deferred = ref [] and undone = ref [] and transients = ref [] and stacks = ref [] and gaps = ref []
  and aliases = ref []
  and untracked = ref [] in
  let add prim action params = List.iter (fun p -> l := (prim, p, action) :: !l) params in
  In_channel.with_open_text path In_channel.input_lines
  |> List.iteri (fun i line ->
      let line = match String.index_opt line '#' with
        | Some j -> String.sub line 0 j
        | None -> line in
      match String.split_on_char ' ' line |> List.filter (( <> ) "") with
      | [] -> ()
      | "gives" :: prim :: (_ :: _ as params) -> add prim Give params
      | "reads" :: prim :: (_ :: _ as params) -> add prim Read params
      | "array" :: (_ :: _ as vars) -> arrays := List.rev_append vars !arrays
      | "snapshot" :: (_ :: _ as vars) -> snapshots := List.rev_append vars !snapshots
      | ["snapshot-up-to"; n] when int_of_string_opt n <> None -> up_to := int_of_string n
      | ["stack"; var; top] ->
        stacks := (var, top) :: !stacks;
        arrays := var :: !arrays
      | ["gap"; var; lo; hi] ->
        gaps := (var, lo, hi) :: !gaps;
        arrays := var :: !arrays
      | "transient" :: (_ :: _ as vars) -> transients := List.rev_append vars !transients
      | "deferred" :: (_ :: _ as prims) -> deferred := List.rev_append prims !deferred
      | ["undone"; prim; destructor] -> undone := (prim, destructor) :: !undone
      | ["alias"; prim; f] -> aliases := (prim, f) :: !aliases
      | "untracked" :: (_ :: _ as tags) -> untracked := List.rev_append tags !untracked
      | ["writes"; prim; param; size] ->
        let size = match int_of_string_opt size with
          | Some n -> Bytes n
          | None when size = "string" -> String
          | None -> Param size in
        add prim (Write size) [param]
      | _ -> failwith (Printf.sprintf "%s:%d: invalid annotation" path (i + 1)));
  { prims = List.rev !l; arrays = List.rev !arrays; snapshots = List.rev !snapshots;
    snapshot_up_to = !up_to; transients = List.rev !transients; stacks = List.rev !stacks;
    gaps = List.rev !gaps; deferred = List.rev !deferred; undone = List.rev !undone;
    aliases = List.rev !aliases;
    untracked = List.rev !untracked }

type resolved_size = R_bytes of int | R_arg of int | R_string

type resolved = R_give | R_write of resolved_size | R_read

(* A function the compartment does not call is not a primitive: the
   annotations of a function of the system it does not use on a target (read
   for _read with MinGW) are skipped, with a warning *)
let unused_annotation what =
  Printf.eprintf "warning: annotation %s: not a primitive of the compartment, skipped\n%!" what

(* Check the annotations against the primitives: by primitive, the
   indices of the annotated parameters and what is done with them *)
let resolve (t : Boundary.t) (a : annotations) =
  let by_prim = Hashtbl.create 17 in
  List.iter (fun (prim, param, action) ->
      let fail fmt = Printf.ksprintf failwith ("annotation of %s(%s): " ^^ fmt) prim param in
      match Hashtbl.find_opt t.prims prim with
      | None -> unused_annotation (Printf.sprintf "of %s(%s)" prim param)
      | Some p ->
      let f = match p.p_var.v_ty.desc with Func f -> f | _ -> fail "not a function" in
      let index name =
        let n = String.length name in
        if n > 1 && name.[0] = '@' then
          match int_of_string_opt (String.sub name 1 (n - 1)) with
          | Some k when k >= 1 && k <= List.length f.params -> k - 1
          | _ -> fail "no parameter '%s'" name
        else
        let rec go i = function
          | [] -> fail "no parameter '%s'" name
          | (pa : param) :: _ when pa.pname = Some name -> i
          | _ :: l -> go (i + 1) l in
        go 0 f.params in
      let i = index param in
      let r = match action with
        | Give -> R_give
        | Read -> R_read
        | Write (Bytes n) -> R_write (R_bytes n)
        | Write String -> R_write R_string
        | Write (Param p) -> R_write (R_arg (index p))
      in
      let l = Option.value (Hashtbl.find_opt by_prim prim) ~default:[] in
      if List.mem_assoc i l then fail "annotated twice";
      Hashtbl.replace by_prim prim ((i, r) :: l))
    a.prims;
  by_prim

(* The variable of the compartment state named by an annotation *)
let state_var (t : Boundary.t) ~directive =
  let by_name = Hashtbl.create 97 in
  List.iter (fun (s, (n : Boundary.node)) -> Hashtbl.add by_name n.n_var.v_name (s, n.n_var))
    (Boundary.state t);
  fun name ->
    let fail fmt = Printf.ksprintf failwith ("annotation %s %s: " ^^ fmt) directive name in
    match Hashtbl.find_all by_name name with
    | [] -> fail "not a variable of the compartment"
    | _ :: _ :: _ -> fail "several variables of the compartment have this name"
    | [s, v] -> s, v, fail

(* The array variables: pointers of the state of the compartment, by symbol *)
let resolve_arrays (t : Boundary.t) (a : annotations) =
  let find = state_var t ~directive:"array" in
  let arrays = Hashtbl.create 17 in
  List.iter (fun name ->
      let s, v, fail = find name in
        match v.v_ty.desc with
        | Ptr e when Ty.is_complete e && not (Ty.is_function e) -> Hashtbl.replace arrays s v
        | _ -> fail "not a pointer to complete objects")
    a.arrays;
  arrays

(* The stacks: their array variables, by symbol, with their tops *)
let resolve_stacks (t : Boundary.t) (a : annotations) =
  let find = state_var t ~directive:"stack" in
  let stacks = Hashtbl.create 7 in
  List.iter (fun (var, top) ->
      let s, v, _ = find var in
      let _, top, fail = find top in
      if not (Ty.is_integer top.v_ty) then fail "the top is not an integer";
      Hashtbl.replace stacks s (v, top))
    a.stacks;
  stacks

(* The gaps: their array variables, by symbol, with their bounds *)
let resolve_gaps (t : Boundary.t) (a : annotations) =
  let find = state_var t ~directive:"gap" in
  let gaps = Hashtbl.create 7 in
  List.iter (fun (var, lo, hi) ->
      let s, v, _ = find var in
      let _, lo, fail = find lo in
      let _, hi, _ = find hi in
      if not (Ty.is_integer lo.v_ty && Ty.is_integer hi.v_ty) then fail "the bounds are not integers";
      if Ty.size lo.v_ty <> Ty.size hi.v_ty then fail "the bounds are not of the same size";
      Hashtbl.replace gaps s (v, lo, hi))
    a.gaps;
  gaps

(* The deferred primitives, by name: at most 4 parameters, integers or
   pointers *)
let resolve_deferred (t : Boundary.t) (a : annotations) =
  let deferred = Hashtbl.create 17 in
  List.iter (fun name ->
      let fail fmt = Printf.ksprintf failwith ("annotation deferred %s: " ^^ fmt) name in
      match Hashtbl.find_opt t.prims name with
      | None -> unused_annotation ("deferred " ^ name)
      | Some p ->
        match p.p_var.v_ty.desc with
        | Func f when not f.variadic && List.length f.params <= 4
                      && List.for_all (fun (pa : param) ->
                          Ty.is_integer pa.pty || Ty.is_pointer pa.pty) f.params ->
          Hashtbl.replace deferred name (p.p_var, f)
        | _ -> fail "not a function of at most 4 integer or pointer parameters")
    a.deferred;
  deferred

(* The primitives making objects of the outside, by name: their
   destructors, primitives of one pointer parameter *)
let resolve_undone (t : Boundary.t) (a : annotations) =
  let undone = Hashtbl.create 7 in
  List.iter (fun (name, destructor) ->
      let fail fmt = Printf.ksprintf failwith ("annotation undone %s %s: " ^^ fmt) name destructor in
      match Hashtbl.find_opt t.prims name, Hashtbl.find_opt t.prims destructor with
      | None, _ -> unused_annotation ("undone " ^ name)
      | Some _, None -> fail "%s is not a primitive" destructor
      | Some p, Some d ->
        (match p.p_var.v_ty.desc with
         | Func f when Ty.is_pointer f.ret -> ()
         | _ -> fail "%s does not return a pointer" name);
        match d.p_var.v_ty.desc with
        | Func f when not f.variadic && List.length f.params = 1
                      && List.for_all (fun (pa : param) -> Ty.is_pointer pa.pty) f.params ->
          Hashtbl.replace undone name (d.p_var, f)
        | _ -> fail "%s does not take one pointer parameter" destructor)
    a.undone;
  undone

(* The variables named by a directive of the annotations, by symbol *)
let resolve_vars (t : Boundary.t) ~directive names =
  let find = state_var t ~directive in
  let named = Hashtbl.create 17 in
  List.iter (fun name -> let s, v, _ = find name in Hashtbl.replace named s v) names;
  named

let resolve_snapshots t (a : annotations) = resolve_vars t ~directive:"snapshot" a.snapshots
let resolve_transients t (a : annotations) = resolve_vars t ~directive:"transient" a.transients

(* Runtime functions used by the transformed compartment *)

let void_ptr = Ty.ptr Ty.void

let runtime_fn name ret params =
  { v_name = prefix ^ name; v_id = fresh_id (); v_storage = Extern; v_global = true;
    v_align = None; v_defined = false;
    v_ty = Ty.mk (Func { ret; params = List.map (fun pty -> { pname = None; pty }) params;
                         proto = true; variadic = false }) }

let store_fn = lazy (runtime_fn "store" void_ptr [void_ptr; Ty.size_t ()])
(* the fast paths, defined by [preamble] *)
let log_fn = lazy (runtime_fn "log" void_ptr [void_ptr; Ty.size_t ()])
let log_elt_fn = lazy (runtime_fn "log_elt" void_ptr
                         [void_ptr; Ty.size_t (); void_ptr; Ty.size_t ()])
let log_in_fn = lazy (runtime_fn "log_in" void_ptr
                        [void_ptr; Ty.size_t (); void_ptr; Ty.size_t (); Ty.ptr Ty.uint])
let region_fn = lazy (runtime_fn "region" Ty.void [void_ptr; Ty.size_t ()])
let poll_fn = lazy (runtime_fn "poll" Ty.void [])
let give_fn = lazy (runtime_fn "give" void_ptr [void_ptr])
let store_string_fn = lazy (runtime_fn "store_string" void_ptr [void_ptr])
let store_in_fn = lazy (runtime_fn "store_in" void_ptr
                          [void_ptr; Ty.size_t (); void_ptr; Ty.size_t (); Ty.ptr Ty.uint])
let region_stamped_fn = lazy (runtime_fn "region_stamped" Ty.void
                                [void_ptr; Ty.size_t (); Ty.ptr Ty.uint])
let ulong = lazy (Ty.size_t ())
let thunk_ty = lazy (Ty.mk (Func { ret = Ty.void; proto = true; variadic = false;
                                   params = List.init 4 (fun _ ->
                                       { pname = None; pty = Lazy.force ulong }) }))
let defer_fn = lazy (runtime_fn "defer" Ty.void
                       (Ty.ptr (Lazy.force thunk_ty) :: List.init 4 (fun _ -> Lazy.force ulong)))
let undone_fn = lazy (runtime_fn "undone" void_ptr [void_ptr; Ty.ptr (Lazy.force thunk_ty)])
let region_snapshot_fn = lazy (runtime_fn "region_snapshot" Ty.void [void_ptr; Ty.size_t ()])
let region_transient_fn = lazy (runtime_fn "region_transient" Ty.void [void_ptr; Ty.size_t ()])
let stack_fn = lazy (runtime_fn "stack" Ty.void
                       [void_ptr; void_ptr; void_ptr; Ty.size_t (); Ty.size_t ()])
let gap_fn = lazy (runtime_fn "gap" Ty.void
                     [void_ptr; void_ptr; void_ptr; Ty.size_t (); Ty.size_t ()])
let stopping_var = lazy
  { (runtime_fn "stopping" Ty.void []) with
    v_ty = { Ty.int with quals = { no_quals with atomic = true } } }

let size_of ty = Expr.mk (Ty.size_t ()) (Const_int (Int64.of_int (Ty.size ty)))
let cast ty e = Expr.mk ty (Cast { implicit = false; arg = e })
let addr e = Expr.mk (Ty.ptr e.ty) (Addr e)

(* [p], returned by the runtime after logging [n] bytes at [p] *)
let logged p n =
  cast p.ty (Boundary.call_of (Lazy.force log_fn) [cast void_ptr p; n] void_ptr)

(* Objects of the stack frame, that a checkpoint does not need *)
let rec local_object e = match e.e with
  | Var v -> not v.v_global
  | Member (a, _) -> local_object a
  | Index (a, i) -> local_array a || local_array i
  | _ -> false

and local_array e = match e.e with
  | Decay a -> local_object a
  | _ -> false

(* The variable an lvalue is part of, if not reached through a pointer *)
let rec global_root e = match e.e with
  | Var v when v.v_global -> Some v
  | Member (a, _) -> global_root a
  | Index (a, i) ->
    begin match a.e, i.e with
      | Decay b, _ | _, Decay b -> global_root b
      | _ -> None
    end
  | _ -> None

(* The stamps of the words of the variables of the compartment *)
let stamps_size v = Ty.size v.v_ty / 8 + 2

(* [name] is the printed name of the variable *)
let stamps_var =
  let vars = Hashtbl.create 97 in
  fun ~name v ->
    match Hashtbl.find_opt vars v.v_id with
    | Some s -> s
    | None ->
      let s = { v with v_name = prefix ^ "stamps__" ^ name; v_id = fresh_id ();
                       v_ty = Ty.mk (Array (Ty.uint, Some (stamps_size v)));
                       v_storage = (if Boundary.is_external v then Extern else Static) } in
      Hashtbl.add vars v.v_id s;
      s

(* The caches of the array variables, as struct retcon_trail_array: its 3
   pointers and 3 ints, in pointers of the target *)
let array_cache =
  let vars = Hashtbl.create 17 in
  fun v ->
    match Hashtbl.find_opt vars v.v_id with
    | Some c -> c
    | None ->
      let ptr = Ty.size void_ptr in
      let words = 3 + (3 * 4 + ptr - 1) / ptr in
      let c = { v with v_name = prefix ^ "array__" ^ v.v_name; v_id = fresh_id ();
                       v_ty = Ty.mk (Array (void_ptr, Some words));
                       v_storage = (if Boundary.is_external v then Extern else Static) } in
      Hashtbl.add vars v.v_id c;
      c

(* The array variable whose element an lvalue is part of *)
let rec array_root ~arrays e = match e.e with
  | Member (a, _) -> array_root ~arrays a
  | Index (a, _) ->
    begin match (Boundary.strip a).e with
      | Var v when v.v_global -> arrays v
      | _ -> None
    end
  | _ -> None

let var_expr v = Expr.mk v.v_ty (Var v)
let decay e = match e.ty.desc with
  | Array (t, _) -> Expr.mk (Ty.ptr t) (Decay e)
  | _ -> e

(* An lvalue whose contents are logged first; for a bit-field, the
   enclosing structure is logged. [stamped v] is the stamps of variable
   [v], if it has some; [arrays v] the cache of [v] and the size of its
   elements, if it is an array variable. *)
let rec log_lvalue ~stamped ~arrays lv = match lv.e with
  | Member (a, m) when m.m_bitfield <> None ->
    { lv with e = Member (log_lvalue ~stamped ~arrays a, m) }
  | _ ->
    let p = addr lv and n = size_of lv.ty in
    let p = match array_root ~arrays lv, Option.bind (global_root lv) stamped with
      | Some (cache, elt), _ ->
        cast p.ty (Boundary.call_of (Lazy.force log_elt_fn)
                     [cast void_ptr p; n; cast void_ptr (decay (var_expr cache));
                      Expr.mk (Ty.size_t ()) (Const_int (Int64.of_int elt))] void_ptr)
      | None, Some (v, stamps) ->
        cast p.ty (Boundary.call_of (Lazy.force log_in_fn)
                     [cast void_ptr p; n; cast void_ptr (addr (var_expr v)); size_of v.v_ty;
                      decay (var_expr stamps)] void_ptr)
      | None, None -> logged p n
    in
    Expr.mk lv.ty (Deref p)

let is_buffer t = Ty.is_void t || (match t.desc with Int k -> Ty.is_char_kind k | _ -> false)

(* The pointer parameters of a primitive through which it may write *)
let written_pointee ty = match ty.desc with
  | Ptr t when not t.quals.const && not (Ty.is_function t) -> Some t
  | _ -> None

let given p = cast p.ty (Boundary.call_of (Lazy.force give_fn) [cast void_ptr p] void_ptr)

let logged_string p =
  cast p.ty (Boundary.call_of (Lazy.force store_string_fn) [cast void_ptr p] void_ptr)

(* Whether evaluating [e] twice is the same as evaluating it once *)
let rec pure e = match e.e with
  | Const_int _ | Const_float _ | Enum_const _ | String _ | Var _ | Sizeof_vla _
  | Label_addr _ -> true
  | Unop (_, a) | Cast {arg = a; _} | Decay a | Member (a, _) | Addr a | Deref a -> pure a
  | Binop (_, a, b) | Comma (a, b) | Index (a, b) -> pure a && pure b
  | Cond (a, b, c) -> pure a && pure b && pure c
  | Assign _ | Incdec _ | Call _ | Compound_literal _ | Stmt_expr _ | Va_arg _ -> false

(* Variables of the runtime are not compartment state *)
let runtime_object lv = match global_root lv with
  | Some v -> is_runtime v.v_name
  | None -> false

(* An lvalue that is, or is part of, a structure of an untracked tag *)
let rec untracked_lvalue ~untracked lv =
  (match lv.ty.desc with
   | Compound { c_tag = Some tag; _ } -> List.mem tag untracked
   | _ -> false)
  || match lv.e with
  | Member (a, _) -> untracked_lvalue ~untracked a
  | Index (a, _) -> (match a.e with Decay b -> untracked_lvalue ~untracked b | _ -> false)
  | _ -> false

(* An element of a plane of tags (Tag): logged by the runtime with the
   element of its base, which is stored first *)
let plane_element lv = match lv.e with
  | Index (a, _) ->
    (match (Boundary.strip a).e with
     | Var v -> v.v_global && String.starts_with ~prefix:"retcon_tags__" v.v_name
     | _ -> false)
  | _ -> false

(* The thunks of the deferred primitives and of the destructors, by name: they call the
   primitive with the arguments given as unsigned longs *)
let thunk_var =
  let vars = Hashtbl.create 17 in
  fun name ->
    match Hashtbl.find_opt vars name with
    | Some v -> v
    | None ->
      let v = { (runtime_fn ("thunk__" ^ name) Ty.void []) with
                v_ty = Lazy.force thunk_ty; v_storage = Static } in
      Hashtbl.add vars name v;
      v

(* A pointer to the thunk of a primitive *)
let thunk_ptr name =
  let thunk = thunk_var name in
  Expr.mk (Ty.ptr thunk.v_ty) (Decay (var_expr thunk))

let instrument_expr ~annotated ~stamped ~arrays ~unlogged ~untracked ~deferred ~undone
    ~used_thunks (t : Boundary.t) e =
  let unlogged_object lv = match global_root lv with
    | Some v -> unlogged v
    | None -> false in
  let not_logged lv =
    local_object lv || runtime_object lv || unlogged_object lv || plane_element lv
    || (untracked <> [] && untracked_lvalue ~untracked lv) in
  match e.e with
  | Assign (_, lv, _) when not_logged lv -> e
  | Incdec (_, lv) when not_logged lv -> e
  | Assign (op, lv, rhs) when not (local_object lv) ->
    { e with e = Assign (op, log_lvalue ~stamped ~arrays lv, rhs) }
  | Incdec (op, lv) when not (local_object lv) ->
    { e with e = Incdec (op, log_lvalue ~stamped ~arrays lv) }
  | Call (f, args) ->
    begin match (Boundary.strip f).e with
      | Var v when Boundary.is_external v && Hashtbl.mem deferred v.v_name ->
        failwith (Printf.sprintf "a call to the deferred primitive %s is not a statement"
                    v.v_name)
      | Var v when Boundary.is_external v && Hashtbl.mem t.prims v.v_name ->
        let annotated = Option.value (Hashtbl.find_opt annotated v.v_name) ~default:[] in
        let original = Array.of_list args in
        let args = List.mapi (fun i a ->
            match List.assoc_opt i annotated with
            | Some R_give -> given a
            | Some R_read -> a
            | Some (R_write (R_bytes n)) ->
              logged a (Expr.mk (Ty.size_t ()) (Const_int (Int64.of_int n)))
            | Some (R_write R_string) -> logged_string a
            | Some (R_write (R_arg j)) ->
              let n = original.(j) in
              if not (pure n) then
                failwith (Printf.sprintf
                            "a call to %s: the size of a written buffer has side effects"
                            v.v_name);
              logged a (cast (Ty.size_t ()) n)
            | None ->
              match written_pointee a.ty with
              | Some p when not (is_buffer p) && Ty.is_complete p -> logged a (size_of p)
              | _ -> a) args in
        let call = { e with e = Call (f, args) } in
        begin match Hashtbl.find_opt undone v.v_name with
          | Some ((d : var), df) ->
            (* the object, recorded with its destructor *)
            Hashtbl.replace used_thunks d.v_name (d, df);
            cast e.ty (Boundary.call_of (Lazy.force undone_fn)
                         [cast void_ptr call; thunk_ptr d.v_name] void_ptr)
          | None -> call
        end
      | _ -> e
    end
  | _ -> e

(* Primitives that may write buffers of the compartment, of unknown extent *)
let buffer_prims ?(annotations = no_annotations) (t : Boundary.t) =
  let annotated = resolve t annotations in
  Boundary.sorted_prims t |> List.filter_map (fun (name, (p : Boundary.prim)) ->
      let done_ = Option.value (Hashtbl.find_opt annotated name) ~default:[] in
      match p.p_var.v_ty.desc with
      | Func f ->
        let params = List.filteri (fun i (pa : param) ->
            not (List.mem_assoc i done_) &&
            match written_pointee pa.pty with
            | Some p -> is_buffer p
            | None -> false) f.params in
        if params = [] || List.mem name redirected then None
        else Some (name, List.map (fun (pa : param) -> pa.pname) params)
      | _ -> None)

(* Statements *)

let poll () =
  S_if (var_expr (Lazy.force stopping_var),
        S_expr (Boundary.call_of (Lazy.force poll_fn) [] Ty.void), None)

let with_poll s = S_block [poll (); s]

(* Map the statements of a function: remove its static local variables,
   returned in order, add polls if [polling], and replace the statements
   [defer] gives a replacement for *)
let rec map_stmt ~polling ~defer statics s =
  let m = map_stmt ~polling ~defer statics in
  let body s = if polling then with_poll (m s) else m s in
  match s with
  | S_decl ds ->
    let moved = function
      | D_var {var; storage = Static; _} -> var.v_global
      | _ -> false in
    if List.exists moved ds then begin
      (* the tags defined by the declaration, which type its statics, move
         with them *)
      let out, kept = List.partition (fun d -> match d with
          | D_tag _ | D_tag_decl _ -> true
          | d -> moved d) ds in
      statics := List.rev_append out !statics;
      S_decl kept
    end else s
  | S_block ss -> S_block (List.map m ss)
  | S_if (c, a, b) -> S_if (c, m a, Option.map m b)
  | S_while (c, b) -> S_while (c, body b)
  | S_do (b, c) -> S_do (body b, c)
  | S_for f -> S_for { f with init = m f.init; body = body f.body }
  | S_switch (c, b) -> S_switch (c, m b)
  | S_case (c, b) -> S_case (c, m b)
  | S_case_range (a, b, s) -> S_case_range (a, b, m s)
  | S_default b -> S_default (m b)
  | S_label (l, b) -> S_label (l, if polling then with_poll (m b) else m b)
  | S_expr e -> Option.value (defer e) ~default:s
  | S_skip | S_goto _ | S_break | S_continue | S_return _
  | S_goto_computed _ | S_asm _ -> s

let thunk_def (prim : var) (f : func_ty) =
  let thunk = thunk_var prim.v_name in
  let params = List.init 4 (fun i ->
      { v_name = Printf.sprintf "a%d" i; v_id = fresh_id (); v_ty = Lazy.force ulong;
        v_storage = Auto; v_global = false; v_align = None; v_defined = true }) in
  let args = List.mapi (fun i (pa : param) -> cast pa.pty (var_expr (List.nth params i)))
      f.params in
  D_func { var = thunk; storage = Static; spec = no_spec; ty = thunk.v_ty; params;
           body = S_block [S_expr (Boundary.call_of prim args f.ret)] }

(* A call statement of a deferred primitive, made through the runtime *)
let defer_call ~deferred used e =
  let e' = match e.e with
    | Cast { arg; _ } when Ty.is_void e.ty -> arg
    | _ -> e in
  match e'.e with
  | Call (f, args) ->
    begin match (Boundary.strip f).e with
      | Var v when Boundary.is_external v && Hashtbl.mem deferred v.v_name ->
        Hashtbl.replace used v.v_name (Hashtbl.find deferred v.v_name);
        let fp = thunk_ptr v.v_name in
        let args = List.map (cast (Lazy.force ulong)) args in
        let zero = Expr.mk (Lazy.force ulong) (Const_int 0L) in
        let args = args @ List.init (4 - List.length args) (fun _ -> zero) in
        Some (S_expr (Boundary.call_of (Lazy.force defer_fn) (fp :: args) Ty.void))
      | _ -> None
    end
  | _ -> None

let unit_name (tu : Boundary.tu) =
  String.map (fun c -> match c with 'a'..'z' | 'A'..'Z' | '0'..'9' -> c | _ -> '_') tu.name

let register_name tu = prefix ^ "register_" ^ unit_name tu

(* The name of the body of an entry point, wrapped to be interruptible *)
let body_name name = "retcon_body_" ^ name

let is_entry_function (t : Boundary.t) name =
  List.mem name t.entries && not (Boundary.is_variable (Boundary.entry_node t name))

(* Transform a compartment unit, after the rewriting of the boundary: returns
   the new program, and the names of the moved statics and wrapped
   entries *)
let transform ?(annotations = no_annotations) ~polls (t : Boundary.t)
    (tu : Boundary.tu) (p : program) =
  let annotated = resolve t annotations in
  let deferred = resolve_deferred t annotations in
  let undone = resolve_undone t annotations in
  let used_thunks = Hashtbl.create 7 in
  let defer = defer_call ~deferred used_thunks in
  let renamed = Hashtbl.create 17 in
  let p = List.concat_map (function
      | D_func ({var; body; _} as d) ->
        let statics = ref [] in
        let polling = List.mem var.v_name polls in
        let body = map_stmt ~polling ~defer statics body in
        let body = if polling then with_poll body else body in
        let statics = List.rev_map (fun d -> match d with
            | D_var {var = v; _} ->
              Hashtbl.replace renamed v.v_id (var.v_name ^ "__" ^ v.v_name); d
            | _ -> d) !statics in
        statics @ [D_func { d with body }]
      | d -> [d]) p in
  (* the state of the compartment: its variables that are not const *)
  let state = List.filter_map (fun (_, (n : Boundary.node)) ->
      let v = n.n_var in
      let const = match v.v_ty.desc with
        | Array (e, _) -> e.quals.const
        | _ -> v.v_ty.quals.const in
      match Ty.size v.v_ty with
      | size when size > 0 && not const -> Some (n, v)
      | _ | exception Ty.Incomplete -> None)
      (Boundary.state t) in
  let named_snapshots = resolve_snapshots t annotations in
  let is_snapshot (v : var) =
    Hashtbl.mem named_snapshots (Boundary.sym_of v)
    || (match Ty.size v.v_ty with
        | n -> n <= annotations.snapshot_up_to
        | exception Ty.Incomplete -> false) in
  let named_transients = resolve_transients t annotations in
  let is_transient (v : var) = Hashtbl.mem named_transients (Boundary.sym_of v) in
  (* the variables whose stores are not logged *)
  let unlogged v = is_snapshot v || is_transient v in
  let state_vars = Hashtbl.create 97 in
  List.iter (fun ((n : Boundary.node), v) ->
      (* a static variable of another unit is not visible here *)
      if n.n_tu == tu || Boundary.is_external v then
        Hashtbl.replace state_vars (Boundary.sym_of v) v)
    state;
  let used = Hashtbl.create 97 in
  let stamps_var v =
    stamps_var v ~name:(Option.value (Hashtbl.find_opt renamed v.v_id) ~default:v.v_name) in
  let unlogged_state v =
    match Hashtbl.find_opt state_vars (Boundary.sym_of v) with
    | Some v -> unlogged v
    | None -> false in
  let stamped v =
    match Hashtbl.find_opt state_vars (Boundary.sym_of v) with
    | Some v when unlogged v -> None
    | Some v ->
      let s = stamps_var v in
      Hashtbl.replace used s.v_id s;
      Some (v, s)
    | None -> None
  in
  let array_vars = resolve_arrays t annotations in
  let used_caches = Hashtbl.create 17 in
  let arrays v =
    match Hashtbl.find_opt array_vars (Boundary.sym_of v) with
    | Some v ->
      let c = array_cache v in
      Hashtbl.replace used_caches c.v_id c;
      let elt = match v.v_ty.desc with Ptr e -> Ty.size e | _ -> assert false in
      Some (c, elt)
    | None -> None
  in
  let p = Typing.Rewrite.program (instrument_expr ~annotated ~stamped ~arrays ~unlogged:unlogged_state
                                               ~untracked:annotations.untracked ~deferred ~undone
                                               ~used_thunks t) p in
  (* the caches of the array variables defined in this unit, declared in
     the others *)
  let own_caches = Hashtbl.fold (fun _ v acc ->
      match Hashtbl.find_opt t.nodes (Boundary.sym_of v) with
      | Some n when n.n_tu == tu ->
        let c = array_cache v in
        Hashtbl.remove used_caches c.v_id;
        D_var { var = c; storage = (if Boundary.is_external v then Auto else Static);
                spec = no_spec; ty = c.v_ty; init = None } :: acc
      | _ -> acc) array_vars [] in
  let cache_decls = Hashtbl.fold (fun _ c acc -> Boundary.extern_decl c :: acc) used_caches [] in
  (* the stacks whose array variable is defined in this unit, with the
     declarations of their tops defined in the others *)
  let top_decls = ref [] in
  let own_stacks = Hashtbl.fold (fun _ ((v : var), (top : var)) acc ->
      match Hashtbl.find_opt t.nodes (Boundary.sym_of v) with
      | Some n when n.n_tu == tu ->
        (match Hashtbl.find_opt t.nodes (Boundary.sym_of top) with
         | Some n when n.n_tu == tu -> ()
         | _ when Boundary.is_external top -> top_decls := Boundary.extern_decl top :: !top_decls
         | _ -> failwith (Printf.sprintf "annotation stack %s %s: the top is static in another unit"
                            v.v_name top.v_name));
        let elt = match v.v_ty.desc with Ptr e -> e | _ -> assert false in
        S_expr (Boundary.call_of (Lazy.force stack_fn)
                  [cast void_ptr (decay (var_expr (array_cache v)));
                   cast void_ptr (addr (var_expr v)); cast void_ptr (addr (var_expr top));
                   size_of top.v_ty; size_of elt] Ty.void) :: acc
      | _ -> acc) (resolve_stacks t annotations) [] in
  let own_gaps = Hashtbl.fold (fun _ ((v : var), (lo : var), (hi : var)) acc ->
      match Hashtbl.find_opt t.nodes (Boundary.sym_of v) with
      | Some n when n.n_tu == tu ->
        List.iter (fun (b : var) ->
            match Hashtbl.find_opt t.nodes (Boundary.sym_of b) with
            | Some n when n.n_tu == tu -> ()
            | _ when Boundary.is_external b -> top_decls := Boundary.extern_decl b :: !top_decls
            | _ -> failwith (Printf.sprintf "annotation gap %s: the bound %s is static in another unit"
                               v.v_name b.v_name)) [lo; hi];
        let elt = match v.v_ty.desc with Ptr e -> e | _ -> assert false in
        S_expr (Boundary.call_of (Lazy.force gap_fn)
                  [cast void_ptr (addr (var_expr v)); cast void_ptr (addr (var_expr lo));
                   cast void_ptr (addr (var_expr hi)); size_of lo.v_ty; size_of elt] Ty.void) :: acc
      | _ -> acc) (resolve_gaps t annotations) [] in
  (* the registration of the state defined in this unit, with the stamps
     of its variables *)
  let own = List.filter (fun ((n : Boundary.node), _) -> n.n_tu == tu) state in
  (* transient wins over snapshot-up-to *)
  let own_transients, own = List.partition (fun (_, v) -> is_transient v) own in
  let own_snapshots, own = List.partition (fun (_, v) -> is_snapshot v) own in
  let stamps = List.map (fun (_, v) ->
      let s = stamps_var v in
      Hashtbl.remove used s.v_id;
      D_var { var = s; storage = (if Boundary.is_external v then Auto else Static);
              spec = no_spec; ty = s.v_ty; init = None }) own in
  let stamps_decls = Hashtbl.fold (fun _ s acc ->
      Boundary.extern_decl s :: acc) used [] in
  let state = List.map (fun (_, v) ->
      S_expr (Boundary.call_of (Lazy.force region_stamped_fn)
                [cast void_ptr (addr (var_expr v)); size_of v.v_ty;
                 decay (var_expr (stamps_var v))] Ty.void)) own
              @ List.map (fun (_, v) ->
                  S_expr (Boundary.call_of (Lazy.force region_snapshot_fn)
                            [cast void_ptr (addr (var_expr v)); size_of v.v_ty] Ty.void))
                own_snapshots
              @ List.map (fun (_, v) ->
                  S_expr (Boundary.call_of (Lazy.force region_transient_fn)
                            [cast void_ptr (addr (var_expr v)); size_of v.v_ty] Ty.void))
                own_transients
              @ own_stacks @ own_gaps in
  let reg = runtime_fn ("register_" ^ unit_name tu) Ty.void [] in
  let reg = { reg with v_storage = Auto } in
  let register = D_func { var = reg; storage = Auto; spec = no_spec; ty = reg.v_ty;
                          params = []; body = S_block state } in
  let decls = List.map (fun f -> Boundary.extern_decl (Lazy.force f))
      [store_fn; region_fn; poll_fn; give_fn; store_string_fn; store_in_fn;
       region_stamped_fn; region_snapshot_fn; region_transient_fn; stack_fn; gap_fn; defer_fn;
       undone_fn; stopping_var] in
  let rename v =
    match Hashtbl.find_opt renamed v.v_id with
    | Some n -> Some n
    | None when Boundary.is_external v && is_entry_function t v.v_name ->
      Some (body_name v.v_name)
    | None -> None
  in
  let thunks = Hashtbl.fold (fun _ (prim, f) acc -> (prim, f) :: acc) used_thunks []
               |> List.sort (fun ((a : var), _) (b, _) -> compare a.v_name b.v_name) in
  let thunk_decls = List.map (fun (prim, _) ->
      let v = thunk_var prim.v_name in
      D_var { var = v; storage = Static; spec = no_spec; ty = v.v_ty; init = None }) thunks in
  let thunk_defs = List.map (fun (prim, f) -> thunk_def prim f) thunks in
  decls @ stamps @ stamps_decls @ own_caches @ cache_decls @ !top_decls @ thunk_decls @ p
  @ thunk_defs @ [register], rename

(* The fast paths of the stores, printed at the start of each unit. Most
   stores into variables hit a word already logged: the stamp is checked
   inline, without calling the runtime. *)
let preamble () =
  let size = Typing.Cprint.ty_decl (Ty.size_t ()) in
  String.concat "\n" [
    "/* Fast paths of the trail, generated by commode */";
    "extern unsigned int retcon_trail_live_epoch;";
    "#ifndef RETCON_TRAIL_ARENA_BITS";
    "#if __SIZEOF_POINTER__ == 4";
    "#define RETCON_TRAIL_ARENA_BITS 31";
    "#else";
    "#define RETCON_TRAIL_ARENA_BITS 38";
    "#endif";
    "#endif";
    "#ifndef RETCON_TRAIL_ARENA_LIMIT";
    "#if __SIZEOF_POINTER__ == 4";
    "#define RETCON_TRAIL_ARENA_LIMIT ((__SIZE_TYPE__)0xf0000000u)";
    "#else";
    "#define RETCON_TRAIL_ARENA_LIMIT ((__SIZE_TYPE__)1 << RETCON_TRAIL_ARENA_BITS)";
    "#endif";
    "#endif";
    "#ifndef RETCON_TRAIL_GEN_BITS";
    "#define RETCON_TRAIL_GEN_BITS 8";
    "#endif";
    "#if RETCON_TRAIL_GEN_BITS == 8";
    "typedef unsigned char retcon_trail_gen_t;";
    "#else";
    "typedef unsigned short retcon_trail_gen_t;";
    "#endif";
    "extern retcon_trail_gen_t retcon_trail_live_gen;";
    Printf.sprintf "extern void *retcon_trail_store(void *, %s);" size;
    Printf.sprintf "extern void *retcon_trail_store_in(void *, %s, void *, %s, unsigned int *);"
      size size;
    "extern char *retcon_trail_arena;";
    "extern retcon_trail_gen_t *retcon_trail_shadow;";
    "extern char *retcon_trail_stack_lo;";
    Printf.sprintf "extern %s retcon_trail_stack_size;" size;
    Printf.sprintf "static inline void *retcon_trail_log(void *p, %s n)" size;
    "{";
    "  retcon_trail_gen_t e = retcon_trail_live_gen;";
    "  if (e == 0) return p;";
    "  /* one or two words of the arena, stamped in its shadow */";
    Printf.sprintf "  %s d = (%s)p - (%s)retcon_trail_arena;" size size size;
    "  if (d < RETCON_TRAIL_ARENA_LIMIT) {";
    Printf.sprintf "    %s w = d >> 3, v = (d + n - 1) >> 3;" size;
    "    if (v - w <= 1 && retcon_trail_shadow[w] == e && retcon_trail_shadow[v] == e)";
    "      return p;";
    Printf.sprintf "  } else if ((%s)p - (%s)retcon_trail_stack_lo < retcon_trail_stack_size)" size size;
    "    /* the C stack */";
    "    return p;";
    "  return retcon_trail_store(p, n);";
    "}";
    Printf.sprintf
      "static inline void *retcon_trail_log_in(void *p, %s n, void *var, %s size, unsigned int *stamps)"
      size size;
    "{";
    Printf.sprintf "  %s w = (%s)p >> 3;" size size;
    "  if (retcon_trail_live_epoch == 0";
    Printf.sprintf "      || ((((%s)p + n - 1) >> 3) == w" size;
    Printf.sprintf "          && stamps[w - ((%s)var >> 3)] == retcon_trail_live_epoch))" size;
    "    return p;";
    "  return retcon_trail_store_in(p, n, var, size, stamps);";
    "}";
    "struct retcon_trail_array {";
    "  char *start, *end;";
    "  unsigned int *stamps;";
    "  unsigned int fresh;";
    "  int registered;";
    "  int stack;";
    "};";
    (let ptr = Ty.size void_ptr in
     Printf.sprintf "_Static_assert(sizeof(struct retcon_trail_array) <= %d * sizeof(void *), \"the caches of the arrays\");"
       (3 + (3 * 4 + ptr - 1) / ptr));
    Printf.sprintf "extern void *retcon_trail_store_elt(void *, %s, void *, %s);" size size;
    Printf.sprintf "static inline void *retcon_trail_log_elt(void *p, %s n, void *cache, %s elt)"
      size size;
    "{";
    "  struct retcon_trail_array *a = cache;";
    "  char *c = p;";
    "  /* elements of one word in the arena: their stamps are those of the";
    "     words, in its shadow (not for the stacks, whose dead elements are";
    "     not logged) */";
    Printf.sprintf "  if (elt == 8 && !a->stack && (%s)(c - retcon_trail_arena) < RETCON_TRAIL_ARENA_LIMIT)" size;
    "    return retcon_trail_log(p, n);";
    "  if (retcon_trail_live_epoch == 0";
    "      || (c >= a->start && c + n <= a->end";
    "          && (a->fresh == retcon_trail_live_epoch";
    Printf.sprintf "              || ((%s)(c + n - 1 - a->start) / elt == (%s)(c - a->start) / elt"
      size size;
    Printf.sprintf "                  && a->stamps[(%s)(c - a->start) / elt] == retcon_trail_live_epoch))))"
      size;
    "    return p;";
    "  return retcon_trail_store_elt(p, n, cache, elt);";
    "}";
    "";
  ]

(* The registration of all units, and the interruptible entry points *)
let entries_file ?(io = false) ~header oc (t : Boundary.t) =
  let pr fmt = Printf.fprintf oc fmt in
  pr "/* Registration of the state of the compartment and interruptible entry\n   points, generated by commode */\n\n";
  pr "#include <setjmp.h>\n#include \"%s\"\n\n" header;
  pr "extern jmp_buf *retcon_trail_enter(void);\nextern void retcon_trail_leave(void);\nextern int retcon_trail_running(void);\n\n";
  let compartment = List.filter (fun (tu : Boundary.tu) -> tu.compartment) t.tus in
  List.iter (fun tu -> pr "void %s(void);\n" (register_name tu)) compartment;
  if io then pr "void retcon_io_attach(void);\n";
  pr "\nvoid retcon_trail_register_all(void)\n{\n";
  List.iter (fun tu -> pr "  %s();\n" (register_name tu)) compartment;
  if io then pr "  retcon_io_attach();\n";
  pr "}\n";
  List.iter (fun name ->
      if is_entry_function t name then begin
        let n = Boundary.entry_node t name in
        let v = n.n_var in
        let f = match v.v_ty.desc with Func f -> f | _ -> assert false in
        Typing.Cprint.prepare n.n_tu.program;
        let params = List.mapi (fun i (pa : param) ->
            { pa with pname = Some (Printf.sprintf "a%d" i) }) f.params in
        let ty name ret = Typing.Cprint.ty_decl ~name
            (Ty.mk (Func { f with ret; params })) in
        let args = String.concat ", " (List.mapi (fun i _ -> Printf.sprintf "a%d" i) params) in
        let void = Ty.is_void f.ret in
        pr "\nextern %s;\n%s\n{\n" (ty (body_name name) f.ret) (ty name f.ret);
        (* called back by the outside during a call of the compartment, whose
           entry catches the interruptions *)
        if void then
          pr "  if (retcon_trail_running()) {\n    %s(%s);\n    return;\n  }\n"
            (body_name name) args
        else pr "  if (retcon_trail_running())\n    return %s(%s);\n" (body_name name) args;
        pr "  if (setjmp(*retcon_trail_enter()) != 0) {\n    retcon_trail_leave();\n";
        if void then begin
          pr "    return;\n  }\n  %s(%s);\n  retcon_trail_leave();\n" (body_name name) args
        end else begin
          let decl n = Typing.Cprint.ty_decl ~name:n f.ret in
          pr "    %s = {0};\n    return z;\n  }\n" (decl "z");
          pr "  %s = %s(%s);\n  retcon_trail_leave();\n  return r;\n" (decl "r")
            (body_name name) args
        end;
        pr "}\n"
      end)
    t.entries

let report ?annotations oc t =
  let l = buffer_prims ?annotations t in
  Printf.fprintf oc "\nPrimitives that may write compartment buffers of unknown extent, not annotated (%d):\n"
    (List.length l);
  List.iter (fun (name, params) ->
      Printf.fprintf oc "  %s: %s\n" name
        (String.concat ", " (List.map (Option.value ~default:"?") params)))
    l
