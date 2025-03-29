open Ast.Defs
open Ast.Preast

(*module Tast = struct
  open Strongenv
  open Flat

  module rec Syntax : sig
    type ('w, 'ns) path = ('w, 'ns) Context.ident
    type ('w1, 'w2, 'ns) binder = ('w1, 'w2, 'ns) Context.binder

    type ns_name = Namespace.Name.p
    type ns_tag = Namespace.Tag.p

    type 'w name =
      |

        (*| Ty_var of ('w, ns_typ) path
          | Ty_arr of 'w typ * 'w typ
          | Ty_forall : ('w1, 'w2, ns_typ) binder * 'w2 typ -> 'w1 typ*)

    type 'w term =
      | Te_var of ('w, ns_term) path
      | Te_lam : ('w1, 'w2, ns_term) binder * 'w2 term -> 'w1 term
      | Te_app of 'w term * 'w term
      | Te_LAM : ('w1, 'w2, ns_typ) binder * 'w2 term -> 'w1 term
      | Te_APP of 'w term * 'w typ
  end = Syntax

  and Namespace : sig
    module Name : World.INDEXED with type 'w t = 'w Syntax.var
    module Tag : World.INDEXED with type 'w t = 'w Syntax.tag

    type 'a t =
      | Name : Name.p t
      | Tag : Tag.p t

    include Witness.ORDERED with type 'a t := 'a t
  end = struct
    module Name = World.Indexed0(struct type 'a t = 'a Syntax.typ end)
    module Tag = World.Indexed0(struct type 'a t = 'a Syntax.term end)
    type 'a t =
      | Name : Name.p t
      | Tag : Tag.p t

    let compare (type a b) (a : a t) (b : b t) : (a, b) Witness.order =
      match a, b with
      | Name , Name -> Eq
      | Tag , Tag -> Eq
      | Tag , Name -> Lt
      | Name , Tag -> Gt
  end

  and Context : CONTEXT with type 'a namespace = 'a Namespace.t =
    Make_context(Namespace)

  let id_equal id1 id2 =
    match Context.Ident.compare id1 id2 with
    | Eq -> true
    | Lt | Gt -> false

  type ('w, 'a) ident = ('w, 'a) Context.ident

  let retract_equiv (type w1 w2 w1' w2')
      (w1 : w1 world) (w1' : w1' world) (s1 : (w1, w1') Witness.sub)
      (w2 : w2 world) (w2' : w2' world) (s2 : (w2, w2') Witness.sub)
      (equiv : ((w1', 'a) ident * (w2', 'a) ident) list)
    : ((w1, 'a) ident * (w2, 'a) ident) list
    =
    List.filter_map (fun (id1, id2) ->
        match
          Context.Ident.retract w1 w1' s1 id1,
          Context.Ident.retract w2 w2' s2 id2
        with
        | Some id1, Some id2 -> Some (id1, id2)
        | _, _ -> None
      ) equiv

  let extend_equiv (type w1 w2 w1' w2')
      (s1 : (w1, w1') Witness.sub) (s2 : (w2, w2') Witness.sub)
      (equiv : ((w1, 'a) ident * (w2, 'a) ident) list)
    : ((w1', 'a) ident * (w2', 'a) ident) list
    =
    let (module Sub1) = s1 in
    let Refl = Sub1.eq in
    let (module Sub2) = s2 in
    let Refl = Sub2.eq in
    (equiv
     :  ((w1, 'a) ident * (w2, 'a) ident) list
     :> ((w1', 'a) ident * (w2', 'a) ident) list)

  let rec alpha_eq_typ : type wa wb.
    ((wa, Syntax.ns_typ) Context.ident *
     (wb, Syntax.ns_typ) Context.ident) list ->
    wa Syntax.typ -> wb Syntax.typ -> bool
    = fun equiv ty1 ty2 ->
      match ty1, ty2 with
      | Ty_arr (t1l, t1r), Ty_arr (t2l, t2r) ->
        alpha_eq_typ equiv t1l t2l && alpha_eq_typ equiv t1r t2r
      | Ty_var id1, Ty_var id2 ->
        List.exists
          (fun (id1', id2') -> id_equal id1 id1' && id_equal id2 id2')
          equiv
      | Ty_forall (b1, t1'), Ty_forall (b2, t2') ->
        let Context.Binder (l1, id1, pv1) = b1 in
        let Context.Binder (l2, id2, pv2) = b2 in
        let World.Unpack (wa0, wa0wa, v1) = World.unpack (World.source l1) pv1 in
        let World.Unpack (wb0, wb0wb, v2) = World.unpack (World.source l2) pv2 in
        let tv1 = Namespace.Type.unpack wa0 v1 in
        let tv2 = Namespace.Type.unpack wb0 v2 in
        alpha_eq_typ
          (retract_equiv
             wa0 (World.source l1) wa0wa
             wb0 (World.source l2) wb0wb
             equiv)
          tv1 tv2 &&
        alpha_eq_typ
          ((id1, id2) :: extend_equiv (World.sub l1) (World.sub l2) equiv)
          t1' t2'

      | (Ty_arr _ | Ty_var _ | Ty_forall _),
        (Ty_arr _ | Ty_var _ | Ty_forall _) ->
        false

  end*)

module Pretast = struct

  [@@@ocaml.warning "-30"]

  type int_ty =
    | BOOL
    | CHAR
    | SHORT
    | INT
    | LONG
    | UCHAR
    | USHORT
    | UINT
    | ULONG

  type float_ty =
    | SINGLE
    | DOUBLE
    | LDOUBLE

  type struct_or_union =
    | Struct
    | Union

  type ty_ =
    | TY_VOID
    | TY_NUM of int_ty
    | TY_FLOAT of float_ty
    | TY_ENUM
    | TY_PTR of ty
    | TY_FUNC of {
        return: ty;
        params: ty list;
        is_variadic: bool;
      }
    | TY_ARRAY of ty * int
    | TY_VLA of { len: expr; size: var }
    | TY_STRUCT of {
        kind: struct_or_union;
        members: member list;
        is_flexible: bool;
        is_packed: bool;
      }

  and ty = {
    desc: ty_;
    align: int;
    size: int;
    is_atomic: bool;
    origin: ty option;
  }

  and member = {
    ty: ty;
    name: string;
    index: int;
    align: int;
    offset: int;
    bitfield: bitfield option;
  }

  and bitfield = {
    bit_offset: int;
    bit_width: int;
  }

  and expr = {
    desc: expr_;
    ty: ty option;
  }

  and bin_op =
    | BIN_ADD
    | BIN_SUB
    | BIN_MUL
    | BIN_DIV
    | BIN_MOD
    | BIN_BITAND
    | BIN_BITOR
    | BIN_BITXOR
    | BIN_LOGOR
    | BIN_LOGAND
    | BIN_SHL
    | BIN_SHR

  and rel_op =
    | REL_EQ
    | REL_NE
    | REL_LT
    | REL_LE

  and un_op =
    | UN_NEG
    | UN_BITNOT

  and expr_ =
    | Integer of int64
    | Float of float
    | Bin_op of bin_op * expr * expr
    | Rel_op of rel_op * expr * expr
    | Un_op of un_op * expr
    | Cast of expr * ty
    | Assign of expr * expr
    | Var of var
    | Vla_ptr of var
    | Cond of { cond_: expr; then_: expr; else_: expr }
    | Comma of expr * expr
    | Member of expr * member
    | Addr of expr
    | Deref of expr
    | Stmt of stmt list * expr
    | Label_val
    | Cas of {addr: expr; old_: expr; new_: expr}
    | Exch of expr * expr
    | Call of expr * expr list

  and stmt = {
    desc: stmt_;
  }

  and stmt_ =
    | St_return of expr
    | St_if of { cond_: expr; then_: stmt; else_: stmt }
    | St_for
    | St_do
    | St_switch
    | St_case
    | St_block of stmt list
    | St_goto
    | St_goto_expr
    | St_label
    | St_label_val
    | St_expr
    | St_vla_ptr
    | St_memzero
    | St_asm

   (* | ND_COMMA     (* , *)
      | ND_MEMBER    (* . (struct member access) *)
      | ND_ADDR      (* unary & *)
      | ND_DEREF     (* unary * *)
      | ND_NOT       (* ! *)
      | ND_BITNOT    (* ~ *)
      | ND_LOGAND    (* && *)
      | ND_LOGOR     (* || *)
      | ND_RETURN    (* "return" *)
      | ND_IF        (* "if" *)
      | ND_FOR       (* "for" or "while" *)
      | ND_DO        (* "do" *)
      | ND_SWITCH    (* "switch" *)
      | ND_CASE      (* "case" *)
      | ND_BLOCK     (* { ... } *)
      | ND_GOTO      (* "goto" *)
      | ND_GOTO_EXPR (* "goto" labels-as-values *)
      | ND_LABEL     (* Labeled statement *)
      | ND_LABEL_VAL (* [GNU] Labels-as-values *)
      | ND_FUNCALL   (* Function call *)
      | ND_EXPR_STMT (* Expression statement *)
      | ND_STMT_EXPR (* Statement expression *)
      | ND_VAR       (* Variable *)
      | ND_VLA_PTR   (* VLA designator *)
      | ND_CAST      (* Type cast *)
      | ND_MEMZERO   (* Zero-clear a stack variable *)
      | ND_ASM       (* "asm" *)
      | ND_CAS       (* Atomic compare-and-swap *)
      | ND_EXCH      (* Atomic exchange *)
   *)

  and var = { ty: ty }

  let mk_ty ?origin ?(is_atomic=false) ~align ~size desc =
    { desc; align; size; is_atomic; origin }

  let ty_void = mk_ty ~align:1
  let ty_bool = ()
  let ty_char = ()
  let ty_short = ()
  let ty_int = ()
  let ty_long = ()
  let ty_uchar = ()
  let ty_ushort = ()
  let ty_uint = ()
  let ty_ulong = ()
  let ty_float = ()
  let ty_double = ()
  let ty_ldouble = ()

  let ty_void    = mk_ty TY_VOID       ~align:1 ~size:1
  let ty_bool    = mk_ty (TY_NUM BOOL) ~align:1 ~size:1

  let ty_char    = mk_ty (TY_NUM CHAR)  ~align:1 ~size:1
  let ty_short   = mk_ty (TY_NUM SHORT) ~align:2 ~size:2
  let ty_int     = mk_ty (TY_NUM INT)   ~align:4 ~size:4
  let ty_long    = mk_ty (TY_NUM LONG)  ~align:8 ~size:8

  let ty_uchar   = mk_ty (TY_NUM UCHAR)  ~align:1 ~size:1
  let ty_ushort  = mk_ty (TY_NUM USHORT) ~align:2 ~size:2
  let ty_uint    = mk_ty (TY_NUM UINT)   ~align:4 ~size:4
  let ty_ulong   = mk_ty (TY_NUM ULONG)  ~align:8 ~size:8

  let ty_float   = mk_ty (TY_FLOAT SINGLE)  ~align:4 ~size:4
  let ty_double  = mk_ty (TY_FLOAT DOUBLE)  ~align:8 ~size:8
  let ty_ldouble = mk_ty (TY_FLOAT LDOUBLE) ~align:16 ~size:16

  let is_integer (ty : ty) = match ty.desc with TY_NUM _ -> true | _ -> false

  let pointer_to ty =
    mk_ty ~size:8 ~align:8 (TY_PTR ty)

  let pointer_base (ty : ty) =
    match ty.desc with
    | TY_PTR ty | TY_ARRAY (ty, _) -> Some ty
    | _ -> None

  let is_unsigned ty =
    match ty.desc with
    | TY_NUM (UCHAR | USHORT | UINT | ULONG) | TY_PTR _ ->
      true
    | _ -> false

  let common_type ty1 ty2 =
    match ty1.desc, ty2.desc with
    | (TY_PTR ty | TY_ARRAY (ty, _)), _ ->
      pointer_to ty
    | TY_FUNC _, _ ->
      pointer_to ty1
    | _, TY_FUNC _ ->
      pointer_to ty2
    | TY_FLOAT LDOUBLE, _ | _, TY_FLOAT LDOUBLE ->
      ty_ldouble
    | TY_FLOAT DOUBLE, _ | _, TY_FLOAT DOUBLE ->
      ty_double
    | TY_FLOAT SINGLE, _ | _, TY_FLOAT SINGLE ->
      ty_float
    | _ ->
      let ty1 = if ty1.size < 4 then ty_int else ty1 in
      let ty2 = if ty2.size < 4 then ty_int else ty2 in
      if ty1.size < ty2.size then
        ty2
      else if ty1.size > ty2.size then
        ty1
      else if is_unsigned ty2 then
        ty2
      else
        ty1

  let rec reconstruct (expr : expr) =
    match expr.ty with
    | Some ty -> (expr, ty)
    | None ->
      let mk ty desc : expr * ty = ({ty = Some ty; desc}, ty) in
      match expr.desc with
      | Integer _ ->
        let ty = ty_int in
        mk ty expr.desc

      | Bin_op (op, lhs, rhs) ->
        let lhs, rhs, ty =
          match op with
          | BIN_LOGOR | BIN_LOGAND ->
            let lhs, _ = reconstruct lhs in
            let rhs, _ = reconstruct rhs in
            (lhs, rhs, ty_int)
          | BIN_SHL | BIN_SHR ->
            let lhs, ty = reconstruct lhs in
            let rhs, _ = reconstruct rhs in
            (lhs, rhs, ty)
          | _ -> arith_conv lhs rhs
        in
        mk ty (Bin_op (op, lhs, rhs))

      | Un_op (op, arg) ->
        let arg, argt = reconstruct arg in
        let arg, ty = match op with
          | UN_NEG ->
            let ty = common_type ty_int argt in
            (mk_cast arg ty, ty)
          | UN_BITNOT -> (arg, argt)
        in
        mk ty (Un_op (op, arg))

      | Assign (lhs, rhs) ->
        let lhs, ty = reconstruct lhs in
        let rhs =
          match ty.desc with
          | TY_ARRAY  _ -> failwith "not an lvalue"
          | TY_STRUCT _ -> fst (reconstruct rhs)
          |           _ -> mk_cast rhs ty
        in
        mk ty (Assign (lhs, rhs))

      | Rel_op (op, lhs, rhs) ->
        let lhs, rhs, _ty = arith_conv lhs rhs in
        mk ty_int (Rel_op (op, lhs, rhs))

      | Var v ->
        mk v.ty (Var v)

      | Vla_ptr v ->
        mk v.ty (Vla_ptr v)

      | Cast (e, t) ->
        mk t (Cast (e, t))

      | Cond { cond_; then_; else_ } ->
        let cond_, _ = reconstruct cond_ in
        let then_, then_t = reconstruct then_ in
        let else_, else_t = reconstruct else_ in
        let then_, else_, ty =
          match then_t.desc, else_t.desc with
          | TY_VOID, _ | _, TY_VOID ->
            (then_, else_, ty_void)
          | _ -> arith_conv then_ else_
        in
        mk ty (Cond {cond_; then_; else_})

      | Comma (lhs, rhs) ->
        let lhs, _ = reconstruct lhs in
        let rhs, ty = reconstruct rhs in
        mk ty (Comma (lhs, rhs))

      | Member (lhs, member) ->
        let lhs, _ = reconstruct lhs in
        mk member.ty (Member (lhs, member))

      | Addr arg ->
        let arg, argt = reconstruct arg in
        let ty = match argt.desc with TY_ARRAY (ty, _) -> ty | _ -> argt in
        mk (pointer_to ty) (Addr arg)

      | Deref arg ->
        let arg, argt = reconstruct arg in
        let ty = match pointer_base argt with
          | None ->
            failwith "invalid pointer dereference"
          | Some {desc = TY_VOID; _} ->
            failwith "dereferencing a void pointer"
          | Some ty -> ty
        in
        mk ty (Deref arg)

      | Stmt (stmts, expr) ->
        let stmts = List.map reconstruct_stmt stmts in
        let expr, ty = reconstruct expr in
        mk ty (Stmt (stmts, expr))

      | Label_val ->
        mk (pointer_to ty_void) Label_val

      | Cas {addr; old_; new_} ->
        let addr, addrt = reconstruct addr in
        let old_, old_t = reconstruct old_ in
        let new_, _     = reconstruct new_ in
        begin match addrt.desc with
          | TY_PTR _ -> ()
          | _ -> failwith "pointer expected"
        end;
        begin match old_t.desc with
          | TY_PTR _ -> ()
          | _ -> failwith "pointer expected"
        end;
        mk ty_bool (Cas {addr; old_; new_})

      | Exch (lhs, rhs) ->
        let lhs, pty = reconstruct lhs in
        let rhs, _ = reconstruct rhs in
        let ty = match pty.desc with
          | TY_PTR base -> base
          | _ -> failwith "pointer expected"
        in
        mk ty (Exch (lhs, rhs))

  and mk_cast expr ty : expr =
    let expr, _ = reconstruct expr in
    {desc = Cast (expr, ty); ty = Some ty}

  and arith_conv lhs rhs =
    let lhs, lhst = reconstruct lhs in
    let rhs, rhst = reconstruct rhs in
    let ty = common_type lhst rhst in
    (mk_cast lhs ty, mk_cast rhs ty, ty)

  and reconstruct_stmt (stmt : stmt) =
    let mk desc : stmt = {desc} in
    match stmt.desc with
    | St_return expr -> mk (St_return (fst (reconstruct expr)))
    | St_if { cond_: expr; then_: stmt; else_: stmt } ->
      let cond_, _ = reconstruct cond_ in
      let then_ = reconstruct_stmt then_ in
      let else_ = reconstruct_stmt else_ in
      mk (St_if {cond_; then_; else_})
    | St_for ->
      mk St_for
    | St_do ->
      mk St_do
    | St_switch ->
      mk St_switch
    | St_case ->
      mk St_case
    | St_block stmts ->
      mk (St_block (List.map reconstruct_stmt stmts))
    | St_goto ->
      mk St_goto
    | St_goto_expr ->
      mk St_goto_expr
    | St_label ->
      mk St_label
    | St_label_val ->
      mk St_label_val
    | St_expr ->
      mk St_expr
    | St_vla_ptr ->
      mk St_vla_ptr
    | St_memzero ->
      mk St_memzero
    | St_asm ->
      mk St_asm
end

(*and statement_ =
  | Statement_label of { name: identifier; body: statement }
  | Statement_case of { case: expression; body: statement }
  | Statement_default of { default: position; body: statement }
  | Statement_if of { cond: expression; then_: statement; else_: statement option }
  | Statement_switch of { scrutinee: expression; body: statement }
  | Statement_skip
  | Statement_expression of expression
  | Statement_while of { cond: expression; body: statement }
  | Statement_do_while of { body: statement; cond: expression }
  | Statement_for of { pre: expression option;
                       cond: expression option;
                       post: expression option;
                       body: statement;
                     }
  | Statement_for_decl of { decl: declaration;
                            cond: expression option;
                            post: expression option;
                            body: statement;
                          }
  | Statement_compound of statement list
  | Statement_goto of identifier
  | Statement_continue
  | Statement_break
  | Statement_return of expression option
  | Statement_declaration of declaration

and expression = expression_ node
and expression_ =
  | Expression_var of identifier
  | Expression_constant of constant node
  | Expression_string of string_literal node list
  | Expression_generic_selection of expression * generic_association list
  | Expression_index of expression * expression
  | Expression_call of expression * expression list
  | Expression_dot of expression * identifier
  | Expression_arrow of expression * identifier
  | Expression_unary_op of unary_op node * expression
  | Expression_binary_op of binary_op node * expression * expression
  | Expression_relation_op of relation_op node * expression * expression
  | Expression_conditional of { cond: expression; then_: expression; else_: expression}
  | Expression_cast of type_name * expression
  | Expression_initializer of type_name * initializer_ list
  | Expression_comma of expression * expression
  | Expression_assignment of expression * binary_op option node * expression
  | Expression_sizeof_expr of expression
  | Expression_sizeof_type of type_name
  | Expression_alignof_type of type_name

and generic_association = generic_association_ node
and generic_association_ =
  | Generic_association_type of type_name * expression
  | Generic_association_default of position * expression

and initializer_ = initializer__ node
and initializer__ = {
  init_designator: designator list;
  init_expr: init_expr;
}

and init_expr = init_expr_ node
and init_expr_ =
  | Init_expr of expression
  | Init_list of initializer_ list

and designator = designator_ node
and designator_ =
  | Design_dot of identifier
  | Design_index of expression

and identifier = identifier_ node
and identifier_ = string

and type_name = type_name_ node
and type_name_ =
  Type_name of type_specifier * specifier_qualifier list * abstract_declarator option

let declaration_static_assert _position (Static_assert (_expression, _slns)) =
  failwith "TODO"

let declaration_var _position _declaration_specifiers _declaration_items =
  failwith "TODO"

let declaration_typedef _position _declaration_specifiers _declaration_items =
  failwith "TODO"

let declaration {p; t} = match t with
  | Declaration_static_assert sa -> declaration_static_assert p sa
  | Declaration_var (ds, di) -> declaration_var ds di
  | Declaration_typedef (ds, di) -> declaration_typedef ds di

let declaration_item {p = _position; t = (_declarator, _init) } =
  failwith "TODO"

let translation_unit _tds =
  failwith "TODO"

let top_function_definition _position _fd =
  failwith "TODO"

let top_declaration _position _d =
  failwith "TODO"

let top_declaration {p; t} = match t with
  | Top_function_definition fd -> top_function_definition p fd
  | Top_declaration d -> top_declaration p d

and enum_specifier = enum_specifier_ node
and enum_specifier_ =
  | Enum_name of identifier
  | Enum_definition of {
      name: identifier option;
      members: (identifier * expression option) node list;
    }

and struct_specifier = struct_specifier_ node
and struct_specifier_ =
  | Struct_ref of struct_or_union * identifier
  | Struct_def of struct_or_union * identifier option * struct_declaration list

and struct_or_union = [ `Struct | `Union ] node

and struct_declaration =
  | Struct_assert of static_assert
  | Struct_declaration of type_specifier * specifier_qualifier list * struct_declarator list

and struct_declarator =
  | Field_declarator of declarator
  | Field_width of declarator option * expression

and specifier_qualifier =
  [ type_qualifier | (expression, type_name) alignment_specifier ] node

and parameter_type_list =
  | Parameters_fixed of parameter_declaration list
  | Parameters_variadic of parameter_declaration list * position

and parameter_declaration = parameter_declaration_ node
and parameter_declaration_ =
  | Parameter_named of declaration_specifiers * declarator
  | Parameter_abstract of declaration_specifiers * abstract_declarator option

and abstract_declarator = abstract_declarator_ node
and abstract_declarator_ =
  | Abstract_declarator_array of abstract_declarator option * array_declarator
  | Abstract_declarator_function of abstract_declarator option * parameter_type_list
  | Abstract_declarator_pointer of pointer * abstract_declarator option

and atomic_type_specifier = atomic_type_specifier_ node
and atomic_type_specifier_ =
  | Atomic_type of type_name

and type_qualifiers = type_qualifier node list

and pointer =
  Pointer of position * type_qualifiers * pointer option

and declarator =
  | Declarator_identifier of identifier
  | Declarator_array of declarator * array_declarator
  | Declarator_function of declarator * parameter_type_list
  | Declarator_other of declarator * identifier list
  | Declarator_pointer of pointer * declarator

and array_declarator =
  | Array_simple of type_qualifiers
  | Array_expr of type_qualifiers * expression
  | Array_static_expr of position * type_qualifiers * expression
  | Array_star of type_qualifiers * position

and declaration_specifiers =
  type_specifier * declaration_specifier list

and declaration_specifier = [
  | storage_class_specifier
  | type_qualifier
  | function_specifier
  | (expression, type_name) alignment_specifier
] node

and type_specifier =
  | Ts_unique of type_specifier_unique
  | Ts_nonunique of type_specifier_nonunique list

and type_specifier_unique = type_specifier_unique_ node
and type_specifier_unique_ =
  | Tsu_void
  | Tsu__Bool
  | Tsu__Atomic of type_name
  | Tsu_struct of struct_specifier
  | Tsu_enum of enum_specifier
  | Tsu_typedef of identifier

and type_specifier_nonunique = type_specifier_nonunique_ node
and type_specifier_nonunique_ =
  | Tsnu_char
  | Tsnu_short
  | Tsnu_int
  | Tsnu_long
  | Tsnu_float
  | Tsnu_double
  | Tsnu_signed
  | Tsnu_unsigned
  | Tsnu__Complex

and function_definition =
    Function_definition of
      declaration_specifiers * declarator * declaration list * statement
*)
