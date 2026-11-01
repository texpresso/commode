(* Randomized test of the pretty-printer: random syntax trees, built without
   regard to precedence like a program transformation would, must parse back
   to the same tree after printing. *)

open Ast.Defs
open Ast.Preast
open C11parser

let range = { Utils.startp = Lexing.dummy_pos; endp = Lexing.dummy_pos }
let mk t = { t; p = range }

let pick l = List.nth l (Random.int (List.length l))
let attributes () =
  if Random.int 3 = 0 then [mk (`Gnu_Attribute [mk "packed", None])] else []
let list n f = List.init (Random.int (n + 1)) (fun _ -> f ())
let list1 n f = f () :: list (n - 1) f
let option f = if Random.bool () then Some (f ()) else None

(* [T] is a typedef name, [a], [b], [c] are variables, [x], [y], [z] are
   declared names *)
let var () = mk (pick ["a"; "b"; "c"])
let declared () = mk (pick ["x"; "y"; "z"])

let type_qualifiers () = list 2 (fun () -> mk (pick [`const; `volatile; `restrict]))

let rec expression d : expression =
  let sub () = expression (d - 1) in
  if d <= 0 then
    mk (match Random.int 4 with
        | 0 -> Expression_constant (mk (Cst_integer (pick ["0"; "1"; "42u"])))
        | 1 -> Expression_constant (mk (pick [Cst_char "'c'"; Cst_decimal_float "1.5"]))
        | 2 -> Expression_string (list1 2 (fun () -> mk (Str_literal "\"s\"")))
        | _ -> Expression_var (var ()))
  else
    mk (match Random.int 21 with
        | 0 -> Expression_index (sub (), sub ())
        | 1 -> Expression_call (sub (), list 2 sub)
        | 2 -> Expression_dot (sub (), mk "m")
        | 3 -> Expression_arrow (sub (), mk "m")
        | 4 | 5 ->
          Expression_unary_op
            (mk (pick [`U_pre_inc; `U_pre_dec; `U_post_inc; `U_post_dec;
                       `U_address_of; `U_dereference; `U_plus; `U_minus;
                       `U_bitwise_negation; `U_logical_negation]), sub ())
        | 6 | 7 | 8 | 9 ->
          Expression_binary_op
            (mk (pick [`B_multiply; `B_divise; `B_modulus; `B_add; `B_subtract;
                       `B_shift_left; `B_shift_right; `R_less; `R_greater;
                       `R_less_or_equal; `R_greater_or_equal; `R_equal;
                       `R_not_equal; `B_bitwise_and; `B_bitwise_xor;
                       `B_bitwise_or; `R_logical_and; `R_logical_or]),
             sub (), sub ())
        | 10 -> Expression_conditional { cond = sub (); then_ = sub (); else_ = sub () }
        | 11 -> Expression_cast (type_name (d - 1), sub ())
        | 12 -> Expression_initializer (type_name (d - 1), list1 2 (fun () -> initializer_ (d - 1)))
        | 13 -> Expression_comma (sub (), sub ())
        | 14 | 15 ->
          Expression_assignment
            (sub (), mk (pick [None; Some `B_add; Some `B_shift_left; Some `B_bitwise_xor]),
             sub ())
        | 16 -> Expression_sizeof_expr (sub ())
        | 17 -> Expression_sizeof_type (type_name (d - 1))
        | 18 -> Expression_alignof_type (type_name (d - 1))
        | 19 ->
          pick [Expression_label_address (declared ());
                Expression_va_arg (sub (), type_name (d - 1));
                Expression_offsetof
                  (type_name (d - 1), mk "m",
                   list 2 (fun () -> mk (if Random.bool () then Design_dot (mk "n")
                                         else Design_index (sub ()))));
                Expression_statement_extension
                  (mk (Statement_compound [mk (Statement_expression (sub ()))]))]
        | _ ->
          Expression_generic_selection
            (sub (),
             list1 2 (fun () ->
                 mk (if Random.int 3 = 0
                     then Generic_association_default (range, sub ())
                     else Generic_association_type (type_name (d - 1), sub ()))))
       )

and initializer_ d : initializer_ =
  let designator () =
    mk (match Random.int 3 with
        | 0 -> Design_dot (mk "m")
        | 1 -> Design_index (expression (d - 1))
        | _ -> Design_range (expression (d - 1), expression (d - 1)))
  in
  mk { init_designator = list 2 designator;
       init_expr = mk (if d > 0 && Random.int 3 = 0
                       then Init_list (list1 2 (fun () -> initializer_ (d - 1)))
                       else Init_expr (expression (d - 1))) }

and specifiers : 'a. (unit -> 'a node) -> int -> 'a node specifiers = fun spec d ->
  let typ =
    if Random.bool () then
      Ts_nonunique (list1 2 (fun () ->
          mk (pick [Tsnu_unsigned; Tsnu_long; Tsnu_int; Tsnu__int128])))
    else
      Ts_unique (mk (match Random.int 7 with
          | 0 -> Tsu_void
          | 1 -> Tsu_typedef (mk "T")
          | 2 -> Tsu__Atomic (type_name (d - 1))
          | 3 -> Tsu_struct (mk (Struct_ref (mk `Struct, attributes (), mk "S")))
          | 4 -> Tsu_typeof_expr (expression (d - 1))
          | 5 -> Tsu_typeof_type (type_name (d - 1))
          | _ -> Tsu_enum (mk (Enum_name (attributes (), mk "E")))))
  in
  { sp_before = list 1 spec; sp_type = typ; sp_after = list 1 spec }

and type_name d : type_name =
  let qual () = mk (pick [`const; `volatile]) in
  mk (Type_name (specifiers qual d,
                 if d > 0 then option (fun () -> abstract_declarator (d - 1)) else None))

and pointer () =
  Pointer (range, type_qualifiers (), if Random.int 3 = 0 then Some (pointer ()) else None)

and array_declarator d =
  match Random.int 4 with
  | 0 -> Array_simple (type_qualifiers ())
  | 1 -> Array_expr (type_qualifiers (), expression d)
  | 2 -> Array_static_expr (range, type_qualifiers (), expression d)
  | _ -> Array_star (type_qualifiers (), range)

and parameter_type_list d =
  let params = list 2 (fun () -> parameter_declaration d) in
  if params <> [] && Random.int 3 = 0
  then Parameters_variadic (params, range)
  else Parameters_fixed params

and parameter_declaration d =
  let spec () = mk (pick [`const; `register]) in
  let specs = specifiers spec d in
  mk (if Random.bool ()
      then Parameter_named (specs, declarator d)
      else Parameter_abstract (specs, option (fun () -> abstract_declarator d)))

and abstract_declarator d : abstract_declarator =
  let sub () = abstract_declarator (d - 1) in
  if d <= 0 then mk (Abstract_declarator_pointer (pointer (), None))
  else
    mk (match Random.int 3 with
        | 0 -> Abstract_declarator_pointer (pointer (), option sub)
        | 1 -> Abstract_declarator_array (option sub, array_declarator (d - 1))
        | _ -> Abstract_declarator_function (option sub, parameter_type_list (d - 1)))

and declarator d =
  let sub () = declarator (d - 1) in
  if d <= 0 then Declarator_identifier (declared ())
  else
    match Random.int 6 with
    | 0 -> Declarator_identifier (declared ())
    | 1 -> Declarator_pointer (pointer (), sub ())
    | 2 -> Declarator_array (sub (), array_declarator (d - 1))
    | 3 -> Declarator_function (sub (), parameter_type_list (d - 1))
    | 4 -> Declarator_attributes
             (sub (), list1 1 (fun () ->
                  mk (`Gnu_Attribute [mk "aligned", Some [expression 0]])))
    | _ -> Declarator_attributes (sub (), [mk (`Gnu_Asm [expression 0])])

let declaration d =
  let spec () = mk (pick [`static; `const; `inline;
                          `Gnu_Attribute [mk "unused", None]]) in
  mk (Declaration_var
        (specifiers spec d,
         list 2 (fun () ->
             mk (declarator d,
                 option (fun () -> mk (Init_expr (expression d)))))))

let asm d =
  let strings () = list1 2 (fun () -> mk (Str_literal "\"r\"")) in
  let operand () =
    mk { asm_name = option declared; asm_constraint = strings ();
         asm_expr = expression d } in
  (* sections are present up to the last one *)
  let n = Random.int 5 in
  let section i f = if i < n then Some (list 2 f) else None in
  Statement_asm {
    asm_qualifiers = list 2 (fun () -> mk (pick [`volatile; `inline; `goto]));
    asm_template = strings ();
    asm_outputs = section 0 operand;
    asm_inputs = section 1 operand;
    asm_clobbers = section 2 strings;
    asm_labels = section 3 declared;
  }

let rec ends_with_if_without_else (s : statement) =
  match s.t with
  | Statement_if {else_ = None; _} -> true
  | Statement_if {else_ = Some s; _} | Statement_while {body = s; _}
  | Statement_for {body = s; _} | Statement_for_decl {body = s; _}
  | Statement_switch {body = s; _} | Statement_default {body = s; _}
  | Statement_label {body = s; _} | Statement_case {body = s; _}
  | Statement_case_range {body = s; _} ->
    ends_with_if_without_else s
  | _ -> false

let rec statement d : statement =
  let sub () = statement (d - 1) in
  let expr () = expression d in
  if d <= 0 then mk (Statement_expression (expr ()))
  else
    mk (match Random.int 14 with
        | 0 -> Statement_label { name = declared (); attrs = attributes (); body = sub () }
        | 1 ->
          if Random.bool () then Statement_case { case = expr (); body = sub () }
          else Statement_case_range { low = expr (); high = expr (); body = sub () }
        | 2 ->
          let rec then_ () =
            let s = sub () in
            if ends_with_if_without_else s then then_ () else s
          in
          let then_ = then_ () in
          Statement_if { cond = expr (); then_; else_ = Some (sub ()) }
        | 3 -> Statement_if { cond = expr (); then_ = sub (); else_ = None }
        | 4 -> Statement_switch { scrutinee = expr (); body = sub () }
        | 5 -> Statement_skip
        | 6 -> Statement_while { cond = expr (); body = sub () }
        | 7 -> Statement_do_while { body = sub (); cond = expr () }
        | 8 -> Statement_for { pre = option expr; cond = option expr;
                               post = option expr; body = sub () }
        | 9 -> Statement_for_decl { decl = declaration (d - 1); cond = option expr;
                                    post = option expr; body = sub () }
        | 10 ->
          Statement_compound
            (list 3 (fun () ->
                 match Random.int 6 with
                 | 0 | 1 -> mk (Statement_declaration (declaration (d - 1)))
                 | 2 -> mk (Statement_attribute [mk (`Gnu_Attribute [mk "fallthrough", None])])
                 | _ -> sub ()))
        | 11 -> Statement_return (option expr)
        | 12 -> pick [Statement_break; Statement_continue; Statement_goto (declared ());
                      Statement_goto_computed (expr ()); asm d]
        | _ -> Statement_expression (expr ()))

let program d : translation_unit =
  let typedef =
    mk (Top_declaration
          (mk (Declaration_typedef
                 ({ sp_before = []; sp_type = Ts_nonunique [mk Tsnu_int]; sp_after = [] },
                  [mk (Declarator_identifier (mk "T"), None)]))))
  in
  let func =
    mk (Top_function_definition
          (Function_definition
             ({ sp_before = []; sp_type = Ts_unique (mk Tsu_void); sp_after = [] },
              Declarator_function (Declarator_identifier (mk "f"), Parameters_fixed []),
              [], mk (Statement_compound [statement d]))))
  in
  let enum =
    mk (Top_declaration (mk (Declaration_var (
        { sp_before = []; sp_after = [];
          sp_type = Ts_unique (mk (Tsu_enum (mk (Enum_definition {
              attrs = attributes (); name = option (fun () -> mk "E");
              members = list1 2 (fun () ->
                  mk (mk "K", attributes (), option (fun () -> expression 1))) }))))
        }, []))))
  in
  let empty_struct =
    mk (Top_declaration (mk (Declaration_var (
        { sp_before = []; sp_after = [];
          sp_type = Ts_unique (mk (Tsu_struct (mk (Struct_def (mk `Struct, [], None, [])))))
        }, []))))
  in
  [typedef; mk (Top_declaration (declaration d)); enum; empty_struct;
   mk (Top_asm [mk (Str_literal "\"nop\"")]); func]

let print ast =
  let b = Buffer.create 1024 in
  PPrint.ToBuffer.pretty 0.9 80 b (Ast.Pprinter.translation_unit_file ast);
  Buffer.contents b

let parse text =
  let lexbuf = Lexing.from_string text in
  snd @@ Context.with_context [] @@ fun () ->
  let lex_state = Lex_state.make Lexer.lexer in
  match Parser.translation_unit_file (Lex_state.lexer lex_state) lexbuf with
  | ast -> Some ast
  | exception Parser.Error -> None

let () =
  Random.init (try int_of_string Sys.argv.(1) with _ -> 42);
  let failures = ref 0 in
  for i = 1 to 20000 do
    let ast = program (1 + i mod 7) in
    let text = print ast in
    let error =
      match parse text with
      | None -> Some "parse error"
      | Some ast' when not (equal_translation_unit ast ast') ->
        Some ("different tree, reprinted as:\n" ^ print ast')
      | Some _ -> None
    in
    Option.iter (fun msg ->
        incr failures;
        if !failures <= 5 then
          Printf.printf "Program %d:\n%s\n%s\n\n" i text msg)
      error
  done;
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
