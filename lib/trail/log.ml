(* The naive trail: make a kernel backtrackable by logging its mutations.

   Checkpoints are taken, and backtracked to, only when no kernel function
   is running, so only the memory of the kernel needs restoring, not its
   stack. The runtime (runtime/kernel_trail.c) knows this memory as
   regions: the variables of the kernel, which each unit registers, and
   the blocks it allocates. The kernel is transformed so that:
   - a store that may reach this memory, because its target is not a local
     object, first passes the address of its target to the runtime:
     [lhs = rhs] becomes [*(T * )kernel_trail_store(&lhs, sizeof(T)) = rhs];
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
     restorable I/O of the runtime (runtime/kernel_io.c), which the units
     of the outside that do the I/O of the kernel can use too;
   - static local variables are moved to file scope, to be registered;
   - the functions that may run for an unbounded time, given by the user,
     poll a stop flag; when it is set, the running kernel call is
     interrupted: it jumps back to its entry point, which returns.

   Annotations, in a separate file, describe what the analysis cannot
   find. One per line, # starts a comment:
   - [gives PRIM PARAM...]: the blocks passed to the primitive PRIM as
     these parameters leave the kernel, the primitive frees or keeps them;
     backtracking does not free them;
   - [writes PRIM PARAM SIZE]: PRIM writes at most SIZE bytes through
     PARAM, which are logged before the call; SIZE is a number, another
     parameter (whose argument must have no side effects), or [string]:
     the length of the string PARAM points to, with its terminating zero;
   - [reads PRIM PARAM...]: PRIM does not write through these parameters.
   By default, the pointee of a pointer parameter is logged, if it is
   complete and not a buffer (char or void). *)

open Typing.Types

let prefix = "kernel_trail_"
let io_prefix = "kernel_io_"
let is_runtime name =
  String.starts_with ~prefix name || String.starts_with ~prefix:io_prefix name

let redirected = [
  "malloc"; "calloc"; "realloc"; "free"; "strdup"; "strndup";
  "memcpy"; "memmove"; "memset"; "strcpy"; "strncpy"; "strcat"; "strncat";
  "sprintf"; "snprintf"; "vsprintf"; "vsnprintf"; "strftime";
]

(* The stdio and clock functions, redirected to the restorable I/O of the
   runtime (runtime/kernel_io.c), with the variants that have the same
   behavior there *)
let io_functions =
  List.map (fun f -> f, f) [
    "fopen"; "fclose"; "fread"; "fwrite"; "fgetc"; "getc"; "ungetc"; "fgets";
    "fputc"; "putc"; "putchar"; "fputs"; "puts"; "vfprintf"; "fprintf";
    "vprintf"; "printf"; "fflush"; "fseek"; "fseeko"; "ftell"; "ftello";
    "rewind"; "feof"; "ferror"; "clearerr"; "fileno"; "fstat";
    "gettimeofday"; "time"; "clock_gettime";
  ] @ [
    "fopen64", "fopen"; "fseeko64", "fseeko"; "ftello64", "ftello"; "fstat64", "fstat";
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
      | D_var ({var; spec; _} as d) when redirect var != var ->
        D_var { d with var = redirect var; spec = { spec with asm_label = None } }
      | D_func ({var; spec; _} as d) when redirect var != var ->
        D_func { d with var = redirect var; spec = { spec with asm_label = None } }
      | d -> d) p in
  Typing.Rewrite.program (fun e -> match e.e with
      | Var v -> { e with e = Var (redirect v) }
      | _ -> e) p

(* Redirect the I/O of a unit, of the kernel or of its outside, to the
   runtime *)
let redirect_io p =
  redirect (List.map (fun (f, g) -> f, io_prefix ^ g) io_functions) p

(* Redirect the calls of the kernel to the runtime, before the analysis;
   with [io], its I/O too *)
let prepare ?(io = false) (p : program) =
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

(* primitive, parameter, and what the primitive does with it *)
type annotations = (string * string * action) list

let no_annotations = []

let parse_annotations path =
  let l = ref [] in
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
      | ["writes"; prim; param; size] ->
        let size = match int_of_string_opt size with
          | Some n -> Bytes n
          | None when size = "string" -> String
          | None -> Param size in
        add prim (Write size) [param]
      | _ -> failwith (Printf.sprintf "%s:%d: invalid annotation" path (i + 1)));
  List.rev !l

type resolved_size = R_bytes of int | R_arg of int | R_string

type resolved = R_give | R_write of resolved_size | R_read

(* Check the annotations against the primitives: by primitive, the
   indices of the annotated parameters and what is done with them *)
let resolve (t : Boundary.t) (a : annotations) =
  let by_prim = Hashtbl.create 17 in
  List.iter (fun (prim, param, action) ->
      let fail fmt = Printf.ksprintf failwith ("annotation of %s(%s): " ^^ fmt) prim param in
      let f = match Hashtbl.find_opt t.prims prim with
        | None -> fail "not a primitive"
        | Some p -> match p.p_var.v_ty.desc with Func f -> f | _ -> fail "not a function" in
      let index name =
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
    a;
  by_prim

(* Runtime functions used by the transformed kernel *)

let void_ptr = Ty.ptr Ty.void

let runtime_fn name ret params =
  { v_name = prefix ^ name; v_id = fresh_id (); v_storage = Extern; v_global = true;
    v_align = None; v_defined = false;
    v_ty = Ty.mk (Func { ret; params = List.map (fun pty -> { pname = None; pty }) params;
                         proto = true; variadic = false }) }

let store_fn = lazy (runtime_fn "store" void_ptr [void_ptr; Ty.size_t ()])
(* the fast paths, defined by [preamble] *)
let log_fn = lazy (runtime_fn "log" void_ptr [void_ptr; Ty.size_t ()])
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

(* The stamps of the words of the variables of the kernel *)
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

let var_expr v = Expr.mk v.v_ty (Var v)
let decay e = match e.ty.desc with
  | Array (t, _) -> Expr.mk (Ty.ptr t) (Decay e)
  | _ -> e

(* An lvalue whose contents are logged first; for a bit-field, the
   enclosing structure is logged. [stamped v] is the stamps of variable
   [v], if it has some. *)
let rec log_lvalue ~stamped lv = match lv.e with
  | Member (a, m) when m.m_bitfield <> None ->
    { lv with e = Member (log_lvalue ~stamped a, m) }
  | _ ->
    let p = addr lv and n = size_of lv.ty in
    let p = match Option.bind (global_root lv) stamped with
      | Some (v, stamps) ->
        cast p.ty (Boundary.call_of (Lazy.force log_in_fn)
                     [cast void_ptr p; n; cast void_ptr (addr (var_expr v)); size_of v.v_ty;
                      decay (var_expr stamps)] void_ptr)
      | None -> logged p n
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

(* Variables of the runtime are not kernel state *)
let runtime_object lv = match global_root lv with
  | Some v -> is_runtime v.v_name
  | None -> false

let instrument_expr ~annotated ~stamped (t : Boundary.t) e =
  let not_logged lv = local_object lv || runtime_object lv in
  match e.e with
  | Assign (_, lv, _) when not_logged lv -> e
  | Incdec (_, lv) when not_logged lv -> e
  | Assign (op, lv, rhs) when not (local_object lv) ->
    { e with e = Assign (op, log_lvalue ~stamped lv, rhs) }
  | Incdec (op, lv) when not (local_object lv) ->
    { e with e = Incdec (op, log_lvalue ~stamped lv) }
  | Call (f, args) ->
    begin match (Boundary.strip f).e with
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
        { e with e = Call (f, args) }
      | _ -> e
    end
  | _ -> e

(* Primitives that may write buffers of the kernel, of unknown extent *)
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
   returned in order, and add polls if [polling] *)
let rec map_stmt ~polling statics s =
  let m = map_stmt ~polling statics in
  let body s = if polling then with_poll (m s) else m s in
  match s with
  | S_decl ds ->
    S_decl (List.filter (function
        | D_var {var; storage = Static; _} as d when var.v_global ->
          statics := d :: !statics; false
        | _ -> true) ds)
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
  | S_skip | S_expr _ | S_goto _ | S_break | S_continue | S_return _
  | S_goto_computed _ | S_asm _ -> s

let unit_name (tu : Boundary.tu) =
  String.map (fun c -> match c with 'a'..'z' | 'A'..'Z' | '0'..'9' -> c | _ -> '_')
    (Filename.remove_extension (Filename.basename tu.path))

let register_name tu = prefix ^ "register_" ^ unit_name tu

(* The name of the body of an entry point, wrapped to be interruptible *)
let body_name name = "kernel_body_" ^ name

let is_entry_function (t : Boundary.t) name =
  List.mem name t.entries && not (Boundary.is_variable (Boundary.entry_node t name))

(* Transform a kernel unit, after the rewriting of the boundary: returns
   the new program, and the names of the moved statics and wrapped
   entries *)
let transform ?(annotations = no_annotations) ~polls (t : Boundary.t)
    (tu : Boundary.tu) (p : program) =
  let annotated = resolve t annotations in
  let renamed = Hashtbl.create 17 in
  let p = List.concat_map (function
      | D_func ({var; body; _} as d) ->
        let statics = ref [] in
        let polling = List.mem var.v_name polls in
        let body = map_stmt ~polling statics body in
        let body = if polling then with_poll body else body in
        let statics = List.rev_map (fun d -> match d with
            | D_var {var = v; _} ->
              Hashtbl.replace renamed v.v_id (var.v_name ^ "__" ^ v.v_name); d
            | _ -> d) !statics in
        statics @ [D_func { d with body }]
      | d -> [d]) p in
  (* the state of the kernel: its variables that are not const *)
  let state = List.filter_map (fun (_, (n : Boundary.node)) ->
      let v = n.n_var in
      let const = match v.v_ty.desc with
        | Array (e, _) -> e.quals.const
        | _ -> v.v_ty.quals.const in
      match Ty.size v.v_ty with
      | size when size > 0 && not const -> Some (n, v)
      | _ | exception Ty.Incomplete -> None)
      (Boundary.state t) in
  let state_vars = Hashtbl.create 97 in
  List.iter (fun ((n : Boundary.node), v) ->
      (* a static variable of another unit is not visible here *)
      if n.n_tu == tu || Boundary.is_external v then
        Hashtbl.replace state_vars (Boundary.sym_of v) v)
    state;
  let used = Hashtbl.create 97 in
  let stamps_var v =
    stamps_var v ~name:(Option.value (Hashtbl.find_opt renamed v.v_id) ~default:v.v_name) in
  let stamped v =
    match Hashtbl.find_opt state_vars (Boundary.sym_of v) with
    | Some v ->
      let s = stamps_var v in
      Hashtbl.replace used s.v_id s;
      Some (v, s)
    | None -> None
  in
  let p = Typing.Rewrite.program (instrument_expr ~annotated ~stamped t) p in
  (* the registration of the state defined in this unit, with the stamps
     of its variables *)
  let own = List.filter (fun ((n : Boundary.node), _) -> n.n_tu == tu) state in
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
                 decay (var_expr (stamps_var v))] Ty.void)) own in
  let reg = runtime_fn ("register_" ^ unit_name tu) Ty.void [] in
  let reg = { reg with v_storage = Auto } in
  let register = D_func { var = reg; storage = Auto; spec = no_spec; ty = reg.v_ty;
                          params = []; body = S_block state } in
  let decls = List.map (fun f -> Boundary.extern_decl (Lazy.force f))
      [store_fn; region_fn; poll_fn; give_fn; store_string_fn; store_in_fn;
       region_stamped_fn; stopping_var] in
  let rename v =
    match Hashtbl.find_opt renamed v.v_id with
    | Some n -> Some n
    | None when Boundary.is_external v && is_entry_function t v.v_name ->
      Some (body_name v.v_name)
    | None -> None
  in
  decls @ stamps @ stamps_decls @ p @ [register], rename

(* The fast paths of the stores, printed at the start of each unit. Most
   stores into variables hit a word already logged: the stamp is checked
   inline, without calling the runtime. *)
let preamble () =
  let size = Typing.Cprint.ty_decl (Ty.size_t ()) in
  String.concat "\n" [
    "/* Fast paths of the trail, generated by commode */";
    "extern unsigned int kernel_trail_live_epoch;";
    Printf.sprintf "extern void *kernel_trail_store(void *, %s);" size;
    Printf.sprintf "extern void *kernel_trail_store_in(void *, %s, void *, %s, unsigned int *);"
      size size;
    Printf.sprintf "static inline void *kernel_trail_log(void *p, %s n)" size;
    "{";
    "  return kernel_trail_live_epoch ? kernel_trail_store(p, n) : p;";
    "}";
    Printf.sprintf
      "static inline void *kernel_trail_log_in(void *p, %s n, void *var, %s size, unsigned int *stamps)"
      size size;
    "{";
    Printf.sprintf "  %s w = (%s)p >> 3;" size size;
    "  if (kernel_trail_live_epoch == 0";
    Printf.sprintf "      || ((((%s)p + n - 1) >> 3) == w" size;
    Printf.sprintf "          && stamps[w - ((%s)var >> 3)] == kernel_trail_live_epoch))" size;
    "    return p;";
    "  return kernel_trail_store_in(p, n, var, size, stamps);";
    "}";
    "";
  ]

(* The registration of all units, and the interruptible entry points *)
let entries_file ?(io = false) ~header oc (t : Boundary.t) =
  let pr fmt = Printf.fprintf oc fmt in
  pr "/* Registration of the state of the kernel and interruptible entry\n   points, generated by commode */\n\n";
  pr "#include <setjmp.h>\n#include \"%s\"\n\n" header;
  pr "extern jmp_buf *kernel_trail_enter(void);\nextern void kernel_trail_leave(void);\n\n";
  let kernel = List.filter (fun (tu : Boundary.tu) -> tu.kernel) t.tus in
  List.iter (fun tu -> pr "void %s(void);\n" (register_name tu)) kernel;
  if io then pr "void kernel_io_attach(void);\n";
  pr "\nvoid kernel_trail_register_all(void)\n{\n";
  List.iter (fun tu -> pr "  %s();\n" (register_name tu)) kernel;
  if io then pr "  kernel_io_attach();\n";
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
        pr "  if (setjmp(*kernel_trail_enter()) != 0) {\n    kernel_trail_leave();\n";
        if void then begin
          pr "    return;\n  }\n  %s(%s);\n  kernel_trail_leave();\n" (body_name name) args
        end else begin
          let decl n = Typing.Cprint.ty_decl ~name:n f.ret in
          pr "    %s = {0};\n    return z;\n  }\n" (decl "z");
          pr "  %s = %s(%s);\n  kernel_trail_leave();\n  return r;\n" (decl "r")
            (body_name name) args
        end;
        pr "}\n"
      end)
    t.entries

let report ?annotations oc t =
  let l = buffer_prims ?annotations t in
  Printf.fprintf oc "\nPrimitives that may write kernel buffers of unknown extent, not annotated (%d):\n"
    (List.length l);
  List.iter (fun (name, params) ->
      Printf.fprintf oc "  %s: %s\n" name
        (String.concat ", " (List.map (Option.value ~default:"?") params)))
    l
