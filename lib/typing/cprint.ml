(* Printing of the typed IR as C source that can be compiled again.

   Unlike [Print], which shows what the typer understood, the output of this
   printer is meant to be fed back to a C compiler (GCC or Clang, in gnu11
   mode) for the target the program was elaborated for: sizeof, alignof and
   offsetof have been folded to constants, and declarations coming from
   system headers are printed like any other declaration, so the output is
   self-contained.

   - Implicit conversions are omitted by default, since the compiler inserts
     them again; with [~explicit_casts:true] the scalar ones are printed.
   - Untagged structs, unions and enums get a reserved tag, except anonymous
     members, which are printed inline.
   - Parameters of type va_list are printed as [__builtin_va_list]: after
     adjustment their type is a pointer to a structure that cannot be named.
   - Statements that have no direct textual representation are adjusted:
     braces are added against dangling elses, an empty statement follows a
     label that precedes a declaration, and a [for] whose initial
     declaration is not a single variable is wrapped in a block. *)

open Types

type config = {
  explicit_casts: bool;
  (* new names of variables and functions; a renamed declaration loses its
     asm label *)
  rename: var -> string option;
  (* new names of the tags (and of the untagged types), typedefs and enum
     constants, by the names they would have *)
  rename_tag: string -> string option;
  rename_typedef: string -> string option;
  rename_enum_const: string -> string option;
  (* enum constants printed as their values, outside of their definitions *)
  enum_values: bool;
  (* untagged types without a typedef or member to be named after, named
     after their contents: the same in all the units that define them *)
  stable_anonymous: bool;
}

let default_config = {
  explicit_casts = false; rename = (fun _ -> None);
  rename_tag = (fun _ -> None); rename_typedef = (fun _ -> None);
  rename_enum_const = (fun _ -> None);
  enum_values = false; stable_anonymous = false;
}

let current = ref default_config

let name_of v = match !current.rename v with
  | Some n -> n
  | None -> v.v_name

let label_of v label = match !current.rename v with
  | Some _ -> None
  | None -> label

(* Tags of untagged structs, unions and enums, by id *)
let anonymous : (int, string) Hashtbl.t = Hashtbl.create 7
let used_tags : (string, unit) Hashtbl.t = Hashtbl.create 7

(* Ids of untagged structs and unions used as anonymous members *)
let anonymous_members : (int, unit) Hashtbl.t = Hashtbl.create 7

let fresh_tag base =
  let rec loop n =
    let name = if n = 0 then base else Printf.sprintf "%s_%d" base n in
    if Hashtbl.mem used_tags name then loop (n + 1)
    else (Hashtbl.add used_tags name (); name)
  in
  loop 0

let anonymous_name ?hint id =
  match Hashtbl.find_opt anonymous id with
  | Some n -> n
  | None ->
    let n = fresh_tag (match hint with
        | Some h -> "__anon_" ^ h
        | None -> "__anon") in
    Hashtbl.add anonymous id n;
    n

let renamed f n = Option.value (f n) ~default:n

(* The name of an untagged type after its contents *)
let contents_name contents =
  String.sub (Digest.to_hex (Digest.string contents)) 0 12

(* The tag of a struct or union, as printed *)
let compound_tag c =
  renamed !current.rename_tag (match c.c_tag with
      | Some tag -> tag
      | None when !current.stable_anonymous && not (Hashtbl.mem anonymous c.c_id) ->
        let members = match c.c_layout with
          | Some l -> string_of_int l.size :: List.map (fun m ->
              Option.value m.m_name ~default:"" ^ ":" ^ string_of_int m.m_offset) l.members
          | None -> [] in
        anonymous_name ~hint:(contents_name (String.concat "," (Print.struct_or_union c.c_kind :: members)))
          c.c_id
      | None -> anonymous_name c.c_id)

let compound_name c = Print.struct_or_union c.c_kind ^ " " ^ compound_tag c

let enum_name e =
  "enum " ^
  renamed !current.rename_tag (match e.e_tag with
      | Some tag -> tag
      | None when !current.stable_anonymous && not (Hashtbl.mem anonymous e.e_id) ->
        let consts = List.map (fun (c, v) -> c ^ "=" ^ Int64.to_string v)
            (Option.value e.e_consts ~default:[]) in
        anonymous_name ~hint:(contents_name (String.concat "," ("enum" :: consts))) e.e_id
      | None -> anonymous_name e.e_id)

let space_before = Print.space_before
let with_quals = Print.with_quals
let quals_words = Print.quals_words

let attributes = function
  | [] -> ""
  | attrs -> "__attribute__((" ^ String.concat ", " attrs ^ "))"

let attributes_before attrs = match attributes attrs with "" -> "" | s -> s ^ " "
let attributes_after attrs = match attributes attrs with "" -> "" | s -> " " ^ s

(* The builtin structure of x86-64 va_list, which has no name in C *)
let is_va_list_tag t = match t.desc with
  | Compound {c_tag = Some "__va_list_tag"; _} -> true
  | _ -> false

let rec printable t = match t.desc with
  | _ when t.alias <> None -> true
  | Ptr t' -> not (is_va_list_tag t') && printable t'
  | Array (t', _) | Vla (t', _) -> printable t'
  | Func f -> printable f.ret && List.for_all (fun p -> printable p.pty) f.params
  | _ -> true

(* Ordinary identifiers in scope at the current point of the output. A
   typedef name is printed only if it still denotes the same type there: it
   can be shadowed by a variable or an enumeration constant, or be used
   before a tag definition moved by the typer. Otherwise the type it stands
   for is printed. *)
type binding =
  | B_typedef of ty
  | B_ordinary

let scopes : (string, binding) Hashtbl.t list ref = ref [Hashtbl.create 997]

let bind name b =
  if name <> "" then Hashtbl.replace (List.hd !scopes) name b

let rec lookup name = function
  | [] -> None
  | s :: rest ->
    match Hashtbl.find_opt s name with
    | Some b -> Some b
    | None -> lookup name rest

let in_scope f =
  scopes := Hashtbl.create 7 :: !scopes;
  Fun.protect f ~finally:(fun () -> scopes := List.tl !scopes)

(* Builtin typedefs, such as __builtin_va_list, are never declared *)
let alias_visible name t =
  match lookup name !scopes with
  | Some (B_typedef t') -> Ty.compatible_unqual t' t
  | Some B_ordinary -> false
  | None -> true

(* Typedef names that are keywords for GCC, such as _Float32: the typer
   approximates them by standard types, which are printed instead *)
let is_keyword_name n = List.mem_assoc n Elab.builtin_float_types

let is_keyword_typedef t = match t.alias with
  | Some (n, _) -> is_keyword_name n
  | None -> false

(* Precedence levels, as in [Print] *)
let p_comma = Print.p_comma
let p_assign = Print.p_assign
let p_cond = Print.p_cond
let p_unary = Print.p_unary
let p_postfix = Print.p_postfix
let p_primary = Print.p_primary

let float_literal kind f =
  let suffix = match kind with Float -> "f" | Double -> "" | Ldouble -> "l" in
  if Float.is_nan f then
    p_postfix, Printf.sprintf "__builtin_nan%s(\"\")" suffix
  else if Float.is_integer f || Float.abs f <> Float.infinity then
    (if Float.sign_bit f then p_unary else p_primary), Print.float_literal kind f
  else
    let inf = Printf.sprintf "__builtin_inf%s()" suffix in
    if f > 0.0 then p_postfix, inf else p_unary, "-" ^ inf

(* Types are printed by building the declarator inside-out. In parameter
   position ([~param:true]), a pointer to the builtin va_list structure is
   printed as va_list itself, which is adjusted to the same type. *)
let rec ty_decl ?(param=false) ?(name="") ty =
  let alias = match ty.alias with
    | Some (n, q) when quals_included q ty.quals ->
      let extra = { const = ty.quals.const && not q.const;
                    volatile = ty.quals.volatile && not q.volatile;
                    restrict = ty.quals.restrict && not q.restrict;
                    atomic = ty.quals.atomic && not q.atomic } in
      Some (with_quals extra (renamed !current.rename_typedef n))
    | _ -> None
  in
  match alias, ty.desc with
  | Some _, _ when is_keyword_typedef ty
                 || not (alias_visible (fst (Option.get ty.alias)) ty) ->
    ty_decl ~param ~name { ty with alias = None }
  | Some base, _ -> base ^ space_before name
  | None, Ptr t when param && is_va_list_tag t ->
    with_quals ty.quals "__builtin_va_list" ^ space_before name
  | None, Ptr t ->
    let inner =
      "*" ^ String.concat " " (quals_words ty.quals) ^
      (if ty.quals <> no_quals && name <> "" then " " else "") ^ name
    in
    let inner = match t.desc, t.alias with
      | (Array _ | Vla _ | Func _), None -> "(" ^ inner ^ ")"
      | _ -> inner
    in
    ty_decl ~name:inner t
  | None, Array (t, n) ->
    let n = match n with Some n -> string_of_int n | None -> "" in
    ty_decl ~name:(name ^ "[" ^ n ^ "]") t
  | None, Vla (t, n) ->
    let n = match n with Some n -> expr p_assign n | None -> "*" in
    ty_decl ~name:(name ^ "[" ^ n ^ "]") t
  | None, Func f ->
    ty_decl ~name:(name ^ "(" ^ params f ^ ")") f.ret
  | None, _ -> with_quals ty.quals (base_type ty) ^ space_before name

and base_type ty =
  match ty.desc with
  | Void -> "void"
  | Bool -> "_Bool"
  | Int k -> Print.int_kind_name k
  | Real k -> Print.float_kind_name k
  | Complex k -> "_Complex " ^ Print.float_kind_name k
  | Enum e -> enum_name e
  | Compound c when c.c_tag = None && Hashtbl.mem anonymous_members c.c_id ->
    (* only reachable through the member that defines it *)
    String.concat "\n" (compound_definition 0 c)
  | Compound c -> compound_name c
  | Ptr _ | Array _ | Vla _ | Func _ -> assert false

(* Parameters of a function type outside of a definition; an old-style
   function type has no parameter list. *)
and params f =
  if not f.proto then ""
  else match f.params with
    | [] -> if f.variadic then "..." else "void"
    | ps ->
      String.concat ", "
        (List.map (fun p -> ty_decl ~param:true ?name:p.pname p.pty) ps
         @ (if f.variadic then ["..."] else []))

and ty t = ty_decl t

(* Expressions *)

and expr ctx e =
  let level, s = expr_ e in
  if level < ctx then "(" ^ s ^ ")" else s

and expr_ e =
  match e.e with
  | Const_int v -> int_const e.ty v
  | Const_float (_, Some s) -> p_primary, s
  | Const_float (f, None) ->
    let k = match e.ty.desc with Real k | Complex k -> k | _ -> Double in
    float_literal k f
  | Enum_const (_, v) when !current.enum_values -> int_const e.ty v
  | Enum_const (name, _) -> p_primary, renamed !current.rename_enum_const name
  | String (k, units) -> p_primary, Print.string_literal k units
  | Var v -> p_primary, name_of v
  | Decay e -> expr_ e
  | Unop (op, arg) ->
    let sym = match op with
      | Neg -> "-" | Plus -> "+" | Bitnot -> "~" | Lognot -> "!"
    in
    p_unary, Print.prefix sym (expr p_unary arg)
  | Binop (op, l, r) ->
    let sym, lvl = Print.binop_info op in
    (* parenthesize where GCC suggests it (-Wparentheses): when mixing
       bitwise, shift, comparison and logical operators, and for arithmetic
       inside a bitwise or shift operator *)
    let operand ctx e =
      let level, s = expr_ e in
      let confusing = match (strip_implicit e).e with
        | Binop _ ->
          level <> lvl &&
          (lvl = 4 && level = 5                      (* && inside || *)
           || lvl <= 5 && level >= 6 && level <= 8   (* bitwise inside logical *)
           || lvl >= 6 && lvl <= 8 && level >= 4     (* anything inside bitwise *)
           || lvl = 11 && level >= 12)               (* arithmetic inside shift *)
        | _ -> false
      in
      if level < ctx || confusing then "(" ^ s ^ ")" else s
    in
    lvl, operand lvl l ^ " " ^ sym ^ " " ^ operand (lvl + 1) r
  | Assign (op, l, r) ->
    let sym = match op with
      | None -> "="
      | Some op -> fst (Print.binop_info op) ^ "="
    in
    p_assign, expr p_unary l ^ " " ^ sym ^ " " ^ expr p_assign r
  | Incdec (op, arg) ->
    begin match op with
      | Pre_inc -> p_unary, "++" ^ expr p_unary arg
      | Pre_dec -> p_unary, "--" ^ expr p_unary arg
      | Post_inc -> p_postfix, expr p_postfix arg ^ "++"
      | Post_dec -> p_postfix, expr p_postfix arg ^ "--"
    end
  | Cast {implicit = true; arg} when not (print_implicit e.ty) -> expr_ arg
  | Cast {arg; _} ->
    p_unary, "(" ^ ty e.ty ^ ")" ^ expr p_unary arg
  | Cond (c, t, f) ->
    p_cond, expr (p_cond + 1) c ^ " ? " ^ expr p_comma t ^ " : " ^ expr p_cond f
  | Comma (l, r) ->
    p_comma, expr p_comma l ^ ", " ^ expr p_assign r
  | Member (base, m) ->
    let rec skip_anonymous base = match base.e with
      | Member (base', {m_name = None; _}) -> skip_anonymous base'
      | _ -> base
    in
    let field = match m.m_name with
      | Some n -> n
      | None -> invalid_arg "Cprint: access to an anonymous member"
    in
    begin match (skip_anonymous base).e with
      | Deref p -> p_postfix, expr p_postfix p ^ "->" ^ field
      | _ -> p_postfix, expr p_postfix (skip_anonymous base) ^ "." ^ field
    end
  | Addr arg -> p_unary, Print.prefix "&" (expr p_unary arg)
  | Deref arg -> p_unary, "*" ^ expr p_unary arg
  | Index (a, i) -> p_postfix, expr p_postfix a ^ "[" ^ expr p_comma i ^ "]"
  | Call (f, args) ->
    p_postfix,
    expr p_postfix f ^ "(" ^ String.concat ", " (List.map (expr p_assign) args) ^ ")"
  | Sizeof_vla t -> p_unary, "sizeof(" ^ ty t ^ ")"
  | Compound_literal i ->
    let i = match i with I_expr _ -> "{ " ^ init i ^ " }" | _ -> init i in
    p_postfix, "(" ^ ty e.ty ^ ")" ^ i
  | Stmt_expr stmts ->
    let lines = in_scope (fun () -> List.concat_map (stmt_lines 0) stmts) in
    p_primary, "({ " ^ String.concat " " (List.map String.trim lines) ^ " })"
  | Label_addr l -> p_unary, "&&" ^ l
  | Va_arg arg ->
    p_postfix, "__builtin_va_arg(" ^ expr p_assign arg ^ ", " ^ ty e.ty ^ ")"

and int_const ty v =
  let min_signed suffix = Printf.sprintf "(-9223372036854775807%s - 1)" suffix in
  match ty.desc with
  | Int Int when v = -2147483648L -> p_primary, "(-2147483647 - 1)"
  | Int (Long | Llong as k) when v = Int64.min_int ->
    p_primary, min_signed (if k = Long then "L" else "LL")
  | Int (Int | Uint | Long | Ulong | Llong | Ullong) ->
    (if v < 0L && Ty.is_signed ty then p_unary else p_primary),
    Print.int_literal ty v
  | _ ->
    (* char, short, _Bool, enums and pointers have no literals *)
    p_unary, "(" ^ ty_decl (Ty.unqual ty) ^ ")" ^
             (if v < 0L then "(" ^ Int64.to_string v ^ ")" else Int64.to_string v)

(* A condition; an assignment gets extra parentheses (-Wparentheses) *)
and condition e =
  match (strip_implicit e).e with
  | Assign _ -> "(" ^ expr p_comma e ^ ")"
  | _ -> expr p_comma e

and print_implicit t =
  !current.explicit_casts && Ty.is_scalar t && printable t

and strip_implicit e =
  match e.e with
  | Cast {implicit = true; arg} when not (print_implicit e.ty) -> strip_implicit arg
  | Decay e -> strip_implicit e
  | _ -> e

(* Initializers: array elements are positional when they follow each other,
   members are designated. Members of anonymous members are designated
   directly. *)
and init = function
  | I_expr e -> expr p_assign e
  | I_array [] | I_struct [] -> "{}"
  | I_array elts ->
    let next = ref 0 in
    let elt (i, v) =
      let d = if i = !next then "" else Printf.sprintf "[%d] = " i in
      next := i + 1;
      d ^ init v
    in
    "{ " ^ String.concat ", " (List.map elt elts) ^ " }"
  | I_struct fields ->
    let rec flatten (m, v) = match m.m_name, v with
      | None, I_struct fields -> List.concat_map flatten fields
      | _ -> [m, v]
    in
    let field (m, v) = match m.m_name with
      | Some n -> "." ^ n ^ " = " ^ init v
      | None -> init v
    in
    "{ " ^ String.concat ", " (List.map field (List.concat_map flatten fields)) ^ " }"

(* Declarations *)

and storage = function
  | Auto -> ""
  | Register -> "register "
  | Static -> "static "
  | Extern -> "extern "

and spec_prefix ?(attrs=true) storage_class spec =
  (if attrs then attributes_before spec.attrs else "") ^
  storage storage_class ^
  (if spec.thread_local then "_Thread_local " else "") ^
  (if spec.inline then "inline " else "") ^
  (if spec.noreturn then "_Noreturn " else "") ^
  (match spec.alignas with Some n -> Printf.sprintf "_Alignas(%d) " n | None -> "")

and asm_label = function
  | None -> ""
  | Some ss -> " __asm__(" ^ String.concat " " ss ^ ")"

and indent n s = String.make (2 * n) ' ' ^ s

and member_lines n m =
  let name = Option.value m.m_name ~default:"" in
  let align = match m.m_align with
    | Some a -> Printf.sprintf "_Alignas(%d) " a
    | None -> ""
  in
  let width = match m.m_bitfield with
    | Some bf -> Printf.sprintf " : %d" bf.bit_width
    | None -> ""
  in
  let line = align ^ ty_decl ~name m.m_ty ^ width ^ attributes_after m.m_attrs ^ ";" in
  (* an inline definition spans several lines *)
  List.mapi (fun i l -> if i = 0 then indent n l else l)
    (String.split_on_char '\n' (indent_continuation n line))

(* Re-indent the lines of an inline definition after the first one *)
and indent_continuation n s =
  match String.split_on_char '\n' s with
  | [] | [_] -> s
  | first :: rest -> String.concat "\n" (first :: List.map (indent n) rest)

and compound_definition n c =
  let head = Print.struct_or_union c.c_kind ^
             space_before (attributes c.c_attrs) ^
             (match c.c_tag with
              | None when Hashtbl.mem anonymous_members c.c_id -> ""
              | _ -> " " ^ compound_tag c) in
  match c.c_layout with
  | None -> [indent n head]
  | Some l ->
    indent n (head ^ " {")
    :: List.concat_map (member_lines (n + 1)) l.members
    @ [indent n "}"]

and tag_lines n t =
  match t.desc with
  | Compound c when c.c_tag = None && Hashtbl.mem anonymous_members c.c_id -> []
  | Compound c ->
    begin match compound_definition n c with
      | [] -> []
      | lines ->
        let rec last = function
          | [l] -> [l ^ ";"]
          | l :: rest -> l :: last rest
          | [] -> []
        in
        last lines
    end
  | Enum e ->
    begin match e.e_consts with
      | None -> [indent n (enum_name e ^ ";")]
      | Some consts ->
        let value v =
          if v = Int64.min_int then "(-9223372036854775807LL - 1)"
          else Int64.to_string v
        in
        let head = indent n (enum_name e ^ " {") in
        List.iter (fun (c, _) -> bind c B_ordinary) consts;
        head
        :: List.map (fun (c, v) -> indent (n + 1) (Printf.sprintf "%s = %s,"
                                                      (renamed !current.rename_enum_const c) (value v)))
          consts
        @ [indent n "};"]
    end
  | _ -> assert false

and decl_lines n = function
  | D_var {var; storage; spec; ty; init = i} ->
    (* the scope of an identifier starts after its declarator *)
    let name = name_of var in
    let decl = spec_prefix storage spec ^ ty_decl ~name ty ^
               asm_label (label_of var spec.asm_label) ^ attributes_after spec.decl_attrs in
    bind name B_ordinary;
    let i = match i with
      | None -> ""
      | Some i -> " = " ^ init i
    in
    [indent n (decl ^ i ^ ";")]
  | D_typedef {name; _} when is_keyword_name name -> []
  | D_typedef {name; ty; attrs} ->
    let line = indent n ("typedef " ^ ty_decl ~name:(renamed !current.rename_typedef name) ty
                         ^ attributes_after attrs ^ ";") in
    bind name (B_typedef ty);
    [line]
  | D_tag t -> tag_lines n t
  | D_tag_decl t -> [indent n (ty_decl t ^ ";")]
  | D_static_assert -> []
  | D_asm ss -> [indent n ("__asm__(" ^ String.concat " " ss ^ ");")]
  | D_func {var; storage; spec; ty = fty; params; body} ->
    let f = match fty.desc with
      | Func f -> f
      | _ -> invalid_arg "Cprint: function definition without function type"
    in
    let names = List.map (fun v -> v.v_name) params in
    let header, kr_decls =
      if f.proto then
        let f = { f with params = List.map2 (fun p v ->
            { p with pname = Some v.v_name }) f.params params } in
        ty_decl ~name:(name_of var) { fty with desc = Func f }, []
      else
        (* old-style definition: identifier list, then parameter declarations *)
        let name = name_of var ^ "(" ^ String.concat ", " names ^ ")" in
        ty_decl ~name f.ret,
        List.map (fun v -> indent n (ty_decl ~param:true ~name:v.v_name v.v_ty ^ ";"))
          params
    in
    (* attributes are not allowed after the declarator of a definition *)
    let attrs = attributes_before (spec.attrs @ spec.decl_attrs) in
    let first = indent n (attrs ^ spec_prefix ~attrs:false storage spec ^ header) in
    bind (name_of var) B_ordinary;
    let body = in_scope (fun () ->
        List.iter (fun v -> bind v.v_name B_ordinary) params;
        stmt_lines n body) in
    first :: kr_decls @ body

(* Statements *)

(* Whether a statement ends with an [if] without [else], that would capture
   a following [else] *)
and open_if = function
  | S_if (_, _, None) -> true
  | S_if (_, _, Some s) | S_while (_, s) | S_for {body = s; _} | S_switch (_, s)
  | S_label (_, s) | S_case (_, s) | S_default s | S_case_range (_, _, s) -> open_if s
  | _ -> false

and stmt_lines n s =
  let sub s = match s with
    | S_block _ -> stmt_lines n s
    | _ -> stmt_lines (n + 1) s
  in
  let then_branch t = if open_if t then stmt_lines n (S_block [t]) else sub t in
  match s with
  | S_skip -> [indent n ";"]
  | S_expr e -> [indent n (expr p_comma e ^ ";")]
  | S_decl ds -> List.concat_map (decl_lines n) ds
  | S_block ss ->
    let body = in_scope (fun () -> List.concat_map (stmt_lines (n + 1)) ss) in
    indent n "{" :: body @ [indent n "}"]
  | S_if (c, t, None) ->
    indent n ("if (" ^ condition c ^ ")") :: sub t
  | S_if (c, t, Some (S_if _ as f)) ->
    indent n ("if (" ^ condition c ^ ")") :: then_branch t
    @ (match stmt_lines n f with
        | first :: rest -> (indent n "else " ^ String.trim first) :: rest
        | [] -> assert false)
  | S_if (c, t, Some f) ->
    indent n ("if (" ^ condition c ^ ")") :: then_branch t
    @ indent n "else" :: sub f
  | S_while (c, body) ->
    indent n ("while (" ^ condition c ^ ")") :: sub body
  | S_do (body, c) ->
    indent n "do" :: sub body @ [indent n ("while (" ^ condition c ^ ");")]
  | S_for {init = S_decl ds; cond; step; body}
    when (match ds with [D_var _] -> false | _ -> true) ->
    (* only a single declaration can be printed in the header *)
    stmt_lines n (S_block [S_decl ds; S_for {init = S_skip; cond; step; body}])
  | S_for {init; cond; step; body} ->
    in_scope @@ fun () ->
    let init = match init with
      | S_skip -> ";"
      | s -> String.concat " " (List.map String.trim (stmt_lines 0 s))
    in
    let opt = function None -> "" | Some e -> " " ^ expr p_comma e in
    let cond = match cond with None -> "" | Some c -> " " ^ condition c in
    let step = opt step in
    let header = indent n (Printf.sprintf "for (%s%s;%s)" init cond step) in
    header :: sub body
  | S_switch (e, body) ->
    indent n ("switch (" ^ expr p_comma e ^ ")") :: sub body
  | S_case (e, body) ->
    indent n ("case " ^ expr p_cond e ^ ":") :: label_body n body
  | S_default body ->
    indent n "default:" :: label_body n body
  | S_label (l, body) ->
    indent n (l ^ ":") :: label_body (n - 1) body
  | S_goto l -> [indent n ("goto " ^ l ^ ";")]
  | S_goto_computed e -> [indent n ("goto *" ^ expr p_unary e ^ ";")]
  | S_case_range (lo, hi, body) ->
    indent n ("case " ^ expr p_cond lo ^ " ... " ^ expr p_cond hi ^ ":")
    :: label_body n body
  | S_asm a -> [indent n (asm a)]
  | S_break -> [indent n "break;"]
  | S_continue -> [indent n "continue;"]
  | S_return None -> [indent n "return;"]
  | S_return (Some e) -> [indent n ("return " ^ expr p_comma e ^ ";")]

and asm a =
  let operand o =
    (match o.a_name with Some nm -> "[" ^ nm ^ "] " | None -> "")
    ^ String.concat " " o.a_constraint ^ "(" ^ expr p_comma o.a_expr ^ ")"
  in
  let section f = Option.map (fun l -> String.concat ", " (List.map f l)) in
  let sections =
    List.rev [section operand a.a_outputs; section operand a.a_inputs;
              section (String.concat " ") a.a_clobbers;
              section Fun.id a.a_labels]
  in
  let rec trim = function None :: rest -> trim rest | l -> l in
  let sections = List.rev_map (function
      | Some s when s <> "" -> " : " ^ s
      | _ -> " :") (trim sections) in
  String.concat " " ("__asm__" :: a.a_qualifiers)
  ^ "(" ^ String.concat " " a.a_template ^ String.concat "" sections ^ ");"

(* A label must be followed by a statement, not a declaration *)
and label_body n body =
  match body with
  | S_case _ | S_case_range _ | S_default _ | S_label _ -> stmt_lines (n + 1) body
  | S_decl _ -> indent (n + 1) ";" :: stmt_lines (n + 1) body
  | _ -> stmt_lines (n + 1) body

(* Prepass: find the untagged structs and unions used as anonymous members,
   and name the other untagged types after the typedef that immediately
   follows their definition, if any. *)

let rec scan_decls ds =
  let rec loop = function
    | D_tag t :: (D_typedef {name; ty = {desc; alias = None; _}; _} :: _ as rest) ->
      begin match t.desc, desc with
        | Compound c, Compound c' when c.c_tag = None && c.c_id = c'.c_id ->
          ignore (anonymous_name ~hint:name c.c_id)
        | Enum e, Enum e' when e.e_tag = None && e.e_id = e'.e_id ->
          ignore (anonymous_name ~hint:name e.e_id)
        | _ -> ()
      end;
      scan_tag t;
      loop rest
    | d :: rest -> scan_decl d; loop rest
    | [] -> ()
  in
  loop ds

and scan_decl = function
  | D_tag t | D_tag_decl t -> scan_tag t
  | D_func {body; _} -> scan_stmt body
  | D_var _ | D_typedef _ | D_static_assert | D_asm _ -> ()

and scan_tag t =
  begin match t.desc with
    | Compound {c_tag = Some tag; _} | Enum {e_tag = Some tag; _} ->
      Hashtbl.replace used_tags tag ()
    | _ -> ()
  end;
  match t.desc with
  | Compound ({c_layout = Some l; _} as outer) ->
    (* an untagged type of a named member is named after the member, so
       that the name is the same in all the units that define it *)
    let outer_name = match outer.c_tag with
      | Some tag -> Some tag
      | None -> Option.map (fun n ->
          let p = "__anon_" in
          if String.starts_with ~prefix:p n
          then String.sub n (String.length p) (String.length n - String.length p) else n)
          (Hashtbl.find_opt anonymous outer.c_id) in
    let rec element ty = match ty.desc with
      | Array (t, _) | Vla (t, _) when ty.alias = None -> element t
      | _ -> ty in
    List.iter (fun m -> match m.m_name, m.m_ty.desc with
        | None, Compound ({c_tag = None; _} as c) ->
          Hashtbl.replace anonymous_members c.c_id ()
        | Some name, _ ->
          let ty = element m.m_ty in
          begin match outer_name, ty.alias, ty.desc with
            | Some o, None, Compound {c_tag = None; c_id; _}
            | Some o, None, Enum {e_tag = None; e_id = c_id; _} ->
              if not (Hashtbl.mem anonymous c_id) then
                ignore (anonymous_name ~hint:(o ^ "_" ^ name) c_id)
            | _ -> ()
          end
        | _ -> ())
      l.members
  | _ -> ()

and scan_stmt = function
  | S_decl ds -> scan_decls ds
  | S_block ss -> List.iter scan_stmt ss
  | S_if (_, t, f) -> scan_stmt t; Option.iter scan_stmt f
  | S_while (_, s) | S_do (s, _) | S_switch (_, s) | S_case (_, s)
  | S_default s | S_label (_, s) | S_case_range (_, _, s) -> scan_stmt s
  | S_for {init; body; _} -> scan_stmt init; scan_stmt body
  | S_skip | S_expr _ | S_goto _ | S_break | S_continue | S_return _
  | S_goto_computed _ | S_asm _ -> ()

let reset () =
  scopes := [Hashtbl.create 997];
  Hashtbl.reset anonymous;
  Hashtbl.reset used_tags;
  Hashtbl.reset anonymous_members

(* Prepare to print declarations of [p], in order *)
let prepare ?(config = default_config) (p : program) =
  reset ();
  current := config;
  (* the tags used anywhere must be known before naming untagged types *)
  List.iter (function D_tag t | D_tag_decl t -> scan_tag t | _ -> ()) p;
  scan_decls p

let program ?(config = default_config) oc (p : program) =
  prepare ~config p;
  List.iter (fun d ->
      List.iter (fun l -> output_string oc l; output_char oc '\n')
        (decl_lines 0 d))
    p
