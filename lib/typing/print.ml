(* Printing of the typed IR as C-like source.

   Every conversion is made explicit: implicit conversions are printed as
   casts, sizeof/alignof are replaced by their value, and struct layouts are
   given in comments. *)

open Types

(* Untagged structs, unions and enums are numbered by order of definition *)
let anonymous = Hashtbl.create 7

let reset () = Hashtbl.reset anonymous

let anonymous_name id =
  match Hashtbl.find_opt anonymous id with
  | Some n -> Printf.sprintf "<anonymous%d>" n
  | None -> "<anonymous>"

let name_anonymous id =
  if not (Hashtbl.mem anonymous id) then
    Hashtbl.add anonymous id (Hashtbl.length anonymous + 1)

let quals_words q =
  List.filter_map (fun (b, s) -> if b then Some s else None)
    [q.const, "const"; q.volatile, "volatile";
     q.restrict, "restrict"; q.atomic, "_Atomic"]

let with_quals q s =
  String.concat " " (quals_words q @ [s])

let int_kind_name = function
  | Char -> "char"
  | Schar -> "signed char"
  | Uchar -> "unsigned char"
  | Short -> "short"
  | Ushort -> "unsigned short"
  | Int -> "int"
  | Uint -> "unsigned int"
  | Long -> "long"
  | Ulong -> "unsigned long"
  | Llong -> "long long"
  | Ullong -> "unsigned long long"

let float_kind_name = function
  | Float -> "float"
  | Double -> "double"
  | Ldouble -> "long double"

let struct_or_union = function
  | Struct -> "struct"
  | Union -> "union"

let compound_name c =
  struct_or_union c.c_kind ^ " " ^
  match c.c_tag with
  | Some tag -> tag
  | None -> anonymous_name c.c_id

let enum_name e =
  "enum " ^
  match e.e_tag with
  | Some tag -> tag
  | None -> anonymous_name e.e_id

let space_before = function
  | "" -> ""
  | s -> " " ^ s

(* Precedence levels *)
let p_comma = 1
let p_assign = 2
let p_cond = 3
let p_unary = 14
let p_postfix = 15
let p_primary = 16

let binop_info = function
  | Lor -> "||", 4
  | Land -> "&&", 5
  | Bor -> "|", 6
  | Bxor -> "^", 7
  | Band -> "&", 8
  | Eq -> "==", 9 | Ne -> "!=", 9
  | Lt -> "<", 10 | Gt -> ">", 10 | Le -> "<=", 10 | Ge -> ">=", 10
  | Shl -> "<<", 11 | Shr -> ">>", 11
  | Add -> "+", 12 | Sub -> "-", 12
  | Mul -> "*", 13 | Div -> "/", 13 | Mod -> "%", 13

let string_literal (kind : string_kind) units =
  let buf = Buffer.create 16 in
  Buffer.add_string buf (match kind with
      | Narrow -> ""
      | Wide -> "L"
      | Utf16 -> "u"
      | Utf32 -> "U");
  Buffer.add_char buf '"';
  (* after a hexadecimal escape, a hexadecimal digit must start a new
     literal *)
  let after_hex = ref false in
  List.iter (fun c ->
      let ch = Char.unsafe_chr (c land 0xFF) in
      if !after_hex && c < 128 && (match ch with
          | '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false) then
        Buffer.add_string buf "\" \"";
      after_hex := false;
      match ch with
      | '\n' when c < 128 -> Buffer.add_string buf "\\n"
      | '\t' when c < 128 -> Buffer.add_string buf "\\t"
      | '\r' when c < 128 -> Buffer.add_string buf "\\r"
      | '\\' when c < 128 -> Buffer.add_string buf "\\\\"
      | '"' when c < 128 -> Buffer.add_string buf "\\\""
      | ' ' .. '~' when c < 128 -> Buffer.add_char buf ch
      | _ when kind = Narrow -> Printf.bprintf buf "\\%03o" (c land 0xFF)
      | _ -> Printf.bprintf buf "\\x%x" c; after_hex := true)
    units;
  Buffer.add_char buf '"';
  Buffer.contents buf

let float_literal kind f =
  let s =
    if Float.is_integer f && Float.abs f < 1e16 then
      Printf.sprintf "%.1f" f
    else if Float.is_nan f then "(0.0/0.0)"
    else if f = Float.infinity then "(1.0/0.0)"
    else if f = Float.neg_infinity then "(-1.0/0.0)"
    else
      let rec shortest p =
        let s = Printf.sprintf "%.*g" p f in
        if p >= 17 || float_of_string s = f then s else shortest (p + 1)
      in
      shortest 1
  in
  s ^ match kind with
  | Float -> "f"
  | Double -> ""
  | Ldouble -> "L"

let int_literal ty v =
  match ty.desc with
  | Int Uint -> Printf.sprintf "%LuU" v
  | Int Long -> Printf.sprintf "%LdL" v
  | Int Ulong -> Printf.sprintf "%LuUL" v
  | Int Llong -> Printf.sprintf "%LdLL" v
  | Int Ullong -> Printf.sprintf "%LuULL" v
  | Int (Uchar | Ushort) -> Printf.sprintf "%Lu" v
  | _ -> Printf.sprintf "%Ld" v

(* Types are printed by building the declarator inside-out *)
let rec ty_decl ?(name="") ty =
  let alias = match ty.alias with
    | Some (n, q) when quals_included q ty.quals ->
      let extra = { const = ty.quals.const && not q.const;
                    volatile = ty.quals.volatile && not q.volatile;
                    restrict = ty.quals.restrict && not q.restrict;
                    atomic = ty.quals.atomic && not q.atomic } in
      Some (with_quals extra n)
    | _ -> None
  in
  match alias with
  | Some base -> base ^ space_before name
  | None ->
    match ty.desc with
    | Ptr t ->
      let inner =
        "*" ^ String.concat " " (quals_words ty.quals) ^
        (if ty.quals <> no_quals && name <> "" then " " else "") ^ name
      in
      let inner = match t.desc, t.alias with
        | (Array _ | Vla _ | Func _), None -> "(" ^ inner ^ ")"
        | _ -> inner
      in
      ty_decl ~name:inner t
    | Array (t, n) ->
      let n = match n with Some n -> string_of_int n | None -> "" in
      ty_decl ~name:(name ^ "[" ^ n ^ "]") t
    | Vla (t, n) ->
      let n = match n with Some n -> expr p_assign n | None -> "*" in
      ty_decl ~name:(name ^ "[" ^ n ^ "]") t
    | Func f ->
      ty_decl ~name:(name ^ "(" ^ params f ^ ")") f.ret
    | _ ->
      let base = match ty.desc with
        | Void -> "void"
        | Bool -> "_Bool"
        | Int k -> int_kind_name k
        | Real k -> float_kind_name k
        | Complex k -> "_Complex " ^ float_kind_name k
        | Enum e -> enum_name e
        | Compound c -> compound_name c
        | Ptr _ | Array _ | Vla _ | Func _ -> assert false
      in
      with_quals ty.quals base ^ space_before name

and params f =
  if not f.proto then
    String.concat ", " (List.filter_map (fun p -> p.pname) f.params)
  else match f.params with
    | [] -> if f.variadic then "..." else "void"
    | ps ->
      String.concat ", "
        (List.map (fun p -> ty_decl ?name:p.pname p.pty) ps
         @ (if f.variadic then ["..."] else []))

and ty t = ty_decl t

and expr ctx e =
  let level, s = expr_ e in
  if level < ctx then "(" ^ s ^ ")" else s

and expr_ e =
  match e.e with
  | Const_int v when v < 0L && not (Ty.is_signed e.ty) ->
    p_primary, int_literal e.ty v
  | Const_int v ->
    (if v < 0L then p_unary else p_primary), int_literal e.ty v
  | Const_float (_, Some s) -> p_primary, s
  | Const_float (f, None) ->
    let k = match e.ty.desc with Real k -> k | _ -> Double in
    (if f < 0.0 then p_unary else p_primary), float_literal k f
  | Enum_const (name, _) -> p_primary, name
  | String (k, units) -> p_primary, string_literal k units
  | Var v -> p_primary, v.v_name
  | Decay e -> expr_ e
  | Unop (op, arg) ->
    let sym = match op with
      | Neg -> "-" | Plus -> "+" | Bitnot -> "~" | Lognot -> "!"
    in
    p_unary, prefix sym (expr p_unary arg)
  | Binop (op, l, r) ->
    let sym, lvl = binop_info op in
    (* keep parentheses when mixing bitwise, shift and logical operators *)
    let operand ctx e =
      let level, s = expr_ e in
      let confusing = match e.e with
        | Binop _ -> level <> lvl && level >= 4 && level <= 11 && lvl <= 11
        | _ -> false
      in
      if level < ctx || confusing then "(" ^ s ^ ")" else s
    in
    lvl, operand lvl l ^ " " ^ sym ^ " " ^ operand (lvl + 1) r
  | Assign (op, l, r) ->
    let sym = match op with
      | None -> "="
      | Some op -> fst (binop_info op) ^ "="
    in
    p_assign, expr p_unary l ^ " " ^ sym ^ " " ^ expr p_assign r
  | Incdec (op, arg) ->
    begin match op with
      | Pre_inc -> p_unary, "++" ^ expr p_unary arg
      | Pre_dec -> p_unary, "--" ^ expr p_unary arg
      | Post_inc -> p_postfix, expr p_postfix arg ^ "++"
      | Post_dec -> p_postfix, expr p_postfix arg ^ "--"
    end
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
    let field = Option.value m.m_name ~default:"<anonymous>" in
    begin match (skip_anonymous base).e with
      | Deref p -> p_postfix, expr p_postfix p ^ "->" ^ field
      | _ -> p_postfix, expr p_postfix (skip_anonymous base) ^ "." ^ field
    end
  | Addr arg -> p_unary, "&" ^ expr p_unary arg
  | Deref arg -> p_unary, "*" ^ expr p_unary arg
  | Index (a, i) -> p_postfix, expr p_postfix a ^ "[" ^ expr p_comma i ^ "]"
  | Call (f, args) ->
    p_postfix,
    expr p_postfix f ^ "(" ^ String.concat ", " (List.map (expr p_assign) args) ^ ")"
  | Sizeof_vla t -> p_unary, "sizeof(" ^ ty t ^ ")"
  | Compound_literal i ->
    p_postfix, "(" ^ ty e.ty ^ ")" ^ init i
  | Stmt_expr stmts ->
    p_primary,
    "({ " ^ String.concat " " (List.concat_map (stmt_lines 0) stmts) ^ " })"
  | Label_addr l -> p_unary, "&&" ^ l
  | Va_arg arg ->
    p_postfix, "__builtin_va_arg(" ^ expr p_assign arg ^ ", " ^ ty e.ty ^ ")"

and prefix sym operand =
  (* avoid printing "- -x" as "--x" *)
  if operand <> "" && (operand.[0] = sym.[0]) && (sym = "-" || sym = "+")
  then sym ^ " " ^ operand
  else sym ^ operand

and init = function
  | I_expr e -> expr p_assign e
  | I_array [] | I_struct [] -> "{}"
  | I_array elts ->
    "{ " ^ String.concat ", "
      (List.map (fun (i, v) -> Printf.sprintf "[%d] = %s" i (init v)) elts)
    ^ " }"
  | I_struct fields ->
    "{ " ^ String.concat ", "
      (List.map (fun (m, v) -> match m.m_name with
           | Some n -> "." ^ n ^ " = " ^ init v
           | None -> init v)
          fields)
    ^ " }"

and storage = function
  | Auto -> ""
  | Register -> "register "
  | Static -> "static "
  | Extern -> "extern "

and var_decl ?(storage_class=Auto) ?ty v =
  let align = match v.v_align with
    | Some n -> Printf.sprintf "_Alignas(%d) " n
    | None -> ""
  in
  storage storage_class ^ align ^
  ty_decl ~name:v.v_name (Option.value ty ~default:v.v_ty)

and indent n s = String.make (2 * n) ' ' ^ s

and member_line m =
  let name = Option.value m.m_name ~default:"" in
  match m.m_bitfield with
  | None ->
    Printf.sprintf "%s; /* offset %d */" (ty_decl ~name m.m_ty) m.m_offset
  | Some bf ->
    Printf.sprintf "%s : %d; /* offset %d, bit %d */"
      (ty_decl ~name m.m_ty) bf.bit_width m.m_offset bf.bit_offset

and tag_lines n t =
  match t.desc with
  | Compound c ->
    if c.c_tag = None then name_anonymous c.c_id;
    begin match c.c_layout with
      | None -> [indent n (compound_name c ^ ";")]
      | Some l ->
        indent n (Printf.sprintf "%s { /* size %d, align %d */"
                    (compound_name c) l.size l.align)
        :: List.map (fun m -> indent (n + 1) (member_line m)) l.members
        @ [indent n "};"]
    end
  | Enum e ->
    if e.e_tag = None then name_anonymous e.e_id;
    begin match e.e_consts with
      | None -> [indent n (enum_name e ^ ";")]
      | Some consts ->
        indent n (enum_name e ^ " {")
        :: List.map (fun (c, v) -> indent (n + 1) (Printf.sprintf "%s = %Ld," c v))
          consts
        @ [indent n "};"]
    end
  | _ -> assert false

and decl_lines n = function
  | D_var {var; storage; ty; init = None; _} ->
    [indent n (var_decl ~storage_class:storage ~ty var ^ ";")]
  | D_var {var; storage; ty; init = Some i; _} ->
    [indent n (var_decl ~storage_class:storage ~ty var ^ " = " ^ init i ^ ";")]
  | D_typedef {name; ty = t; _} ->
    [indent n ("typedef " ^ ty_decl ~name {t with alias = None} ^ ";")]
  | D_tag t -> tag_lines n t
  | D_tag_decl t -> [indent n (ty t ^ ";")]
  | D_static_assert -> []
  | D_asm ss -> [indent n ("__asm__(" ^ String.concat " " ss ^ ");")]
  | D_func {var = v; body; _} ->
    indent n (var_decl ~storage_class:v.v_storage v) :: stmt_lines n body

and stmt_lines n s =
  let sub s = match s with
    | S_block _ -> stmt_lines n s
    | _ -> stmt_lines (n + 1) s
  in
  match s with
  | S_skip -> [indent n ";"]
  | S_expr e -> [indent n (expr p_comma e ^ ";")]
  | S_decl ds -> List.concat_map (decl_lines n) ds
  | S_block ss ->
    indent n "{" :: List.concat_map (stmt_lines (n + 1)) ss @ [indent n "}"]
  | S_if (c, t, None) ->
    indent n ("if (" ^ expr p_comma c ^ ")") :: sub t
  | S_if (c, t, Some (S_if _ as f)) ->
    indent n ("if (" ^ expr p_comma c ^ ")") :: sub t
    @ (match stmt_lines n f with
        | first :: rest -> (indent n "else " ^ String.trim first) :: rest
        | [] -> assert false)
  | S_if (c, t, Some f) ->
    indent n ("if (" ^ expr p_comma c ^ ")") :: sub t
    @ indent n "else" :: sub f
  | S_while (c, body) ->
    indent n ("while (" ^ expr p_comma c ^ ")") :: sub body
  | S_do (body, c) ->
    indent n "do" :: sub body @ [indent n ("while (" ^ expr p_comma c ^ ");")]
  | S_for {init; cond; step; body} ->
    let init = match init with
      | S_skip -> ";"
      | s -> String.concat " " (List.map String.trim (stmt_lines 0 s))
    in
    let opt = function None -> "" | Some e -> expr p_comma e in
    indent n (Printf.sprintf "for (%s %s; %s)" init (opt cond) (opt step))
    :: sub body
  | S_switch (e, body) ->
    indent n ("switch (" ^ expr p_comma e ^ ")") :: sub body
  | S_case (e, body) ->
    indent n ("case " ^ expr p_cond e ^ ":") :: label_body n body
  | S_default body ->
    indent n "default:" :: label_body n body
  | S_label (l, body) ->
    indent n (l ^ ":") :: stmt_lines n body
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
    (match o.a_name with Some n -> "[" ^ n ^ "] " | None -> "")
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

and label_body n body =
  match body with
  | S_case _ | S_case_range _ | S_default _ | S_label _ -> stmt_lines n body
  | _ -> stmt_lines (n + 1) body

let program oc (p : program) =
  reset ();
  List.iter (fun d ->
      List.iter (fun l -> output_string oc l; output_char oc '\n')
        (decl_lines 0 d))
    p
