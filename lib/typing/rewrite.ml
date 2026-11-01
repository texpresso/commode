(* Bottom-up rewriting of the expressions of a program *)

open Types

let rec expr f e =
  let sub = expr f in
  let e' = match e.e with
    | Const_int _ | Const_float _ | Enum_const _ | String _ | Var _
    | Sizeof_vla _ | Label_addr _ -> e.e
    | Unop (op, a) -> Unop (op, sub a)
    | Binop (op, a, b) -> Binop (op, sub a, sub b)
    | Assign (op, a, b) -> Assign (op, sub a, sub b)
    | Incdec (op, a) -> Incdec (op, sub a)
    | Cast c -> Cast { c with arg = sub c.arg }
    | Decay a -> Decay (sub a)
    | Cond (a, b, c) -> Cond (sub a, sub b, sub c)
    | Comma (a, b) -> Comma (sub a, sub b)
    | Member (a, m) -> Member (sub a, m)
    | Addr a -> Addr (sub a)
    | Deref a -> Deref (sub a)
    | Index (a, b) -> Index (sub a, sub b)
    | Call (g, args) -> Call (sub g, List.map sub args)
    | Compound_literal i -> Compound_literal (init f i)
    | Stmt_expr ss -> Stmt_expr (List.map (stmt f) ss)
    | Va_arg a -> Va_arg (sub a)
  in
  f { e with e = e' }

and init f = function
  | I_expr e -> I_expr (expr f e)
  | I_array l -> I_array (List.map (fun (i, v) -> i, init f v) l)
  | I_struct l -> I_struct (List.map (fun (m, v) -> m, init f v) l)

and decl f = function
  | D_var d -> D_var { d with init = Option.map (init f) d.init }
  | D_func d -> D_func { d with body = stmt f d.body }
  | (D_typedef _ | D_tag _ | D_tag_decl _ | D_static_assert | D_asm _) as d -> d

and stmt f s =
  let e = expr f and s' = stmt f in
  match s with
  | S_skip | S_goto _ | S_break | S_continue | S_return None -> s
  | S_expr x -> S_expr (e x)
  | S_return (Some x) -> S_return (Some (e x))
  | S_goto_computed x -> S_goto_computed (e x)
  | S_decl ds -> S_decl (List.map (decl f) ds)
  | S_block ss -> S_block (List.map s' ss)
  | S_if (c, t, el) -> S_if (e c, s' t, Option.map s' el)
  | S_while (c, b) -> S_while (e c, s' b)
  | S_do (b, c) -> S_do (s' b, e c)
  | S_for {init; cond; step; body} ->
    S_for {init = s' init; cond = Option.map e cond; step = Option.map e step;
           body = s' body}
  | S_switch (c, b) -> S_switch (e c, s' b)
  | S_case (c, b) -> S_case (e c, s' b)
  | S_case_range (a, b, body) -> S_case_range (e a, e b, s' body)
  | S_default b -> S_default (s' b)
  | S_label (l, b) -> S_label (l, s' b)
  | S_asm a ->
    let operand o = { o with a_expr = e o.a_expr } in
    S_asm { a with a_outputs = Option.map (List.map operand) a.a_outputs;
                   a_inputs = Option.map (List.map operand) a.a_inputs }

let program f p = List.map (decl f) p
