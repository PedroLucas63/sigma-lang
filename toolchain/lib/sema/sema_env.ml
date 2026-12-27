open Sigma_common
open Sigma_diagnostics
open Sigma_syntax

type const_kind =
  | NotConst
  | DeepConst
  | ShallowConst

type symbol_info = {
  ty : Ty.t;
  decl_span : Span.t;
  is_const : bool;
  const_kind : const_kind;
  is_ref_param : bool;
  const_int : int64 option;
}

type env = (string, symbol_info) Hashtbl.t

type user_field = {
  uf_name : string;
  uf_idx : int;
  uf_ty : Ty.t;
  uf_vis : Ast.visibility;
  uf_get : Ast.visibility option;
  uf_set : Ast.visibility option;
  uf_init : Ast.visibility option;
  uf_custom_get : string option;
  uf_custom_set : string option;
  uf_custom_init : string option;
  uf_has_slot : bool;
  uf_default : Typed_ast.expr option;
}

type user_method = {
  um_name : string;
  um_mangled : string;
  um_vis : Ast.visibility;
  um_is_static : bool;
  um_mod : Ast.method_modifier;
  um_params : Ty.fun_param list;
  um_param_names : string list;
  um_defaults : (int * Typed_ast.expr) list;
  um_ret : Ty.t;
  um_mutates_this : bool;
}

type user_ctor_param = {
  ucp_name : string;
  ucp_ty : Ty.t;
  ucp_default : Typed_ast.expr option;
}

type user_ctor = {
  uc_mangled : string;
  uc_vis : Ast.visibility;
  uc_params : user_ctor_param list;
  uc_is_primary : bool;
}

type user_type_info = {
  ut_kind : Ty.user_type_kind;
  ut_mod : Ast.type_modifier;
  ut_vis : Ast.visibility;
  ut_name : string;
  ut_span : Span.t;
  ut_parent : string option;
  ut_implements : string list;
  ut_fields : user_field list;
  ut_ctors : user_ctor list;
  ut_methods : user_method list;
}

let current_type_ctx : (string * Ty.user_type_kind * bool) option ref = ref None
let in_ctor : bool ref = ref false
let in_prop_accessor : (string * string * int * Ty.t) option ref = ref None

type export_kind =
  | ExpVal of {
      exp_mangled : string;
      exp_ty : Ty.t;
      exp_param_names : string list option;
    }
  | ExpType of {
      exp_mangled_type : string;
      exp_info : user_type_info;
    }
  | ExpGenericType of Ast.type_decl
  | ExpBuiltinIo of string

type loaded_module = {
  mod_id : int;
  mod_key : string;
  mod_prefix : string;
  mod_exports : (string, Ast.visibility * export_kind) Hashtbl.t;
  mod_stmts : (string list * Typed_ast.stmt) list;
  mod_deps : (string, string list) Hashtbl.t;
  mod_used : (string, unit) Hashtbl.t;
}

let module_cache : (string, loaded_module) Hashtbl.t = Hashtbl.create 16
let module_load_order : loaded_module list ref = ref []
let import_stack : string list ref = ref []
let next_mod_id : int ref = ref 0
let top_vis_map : (string, Ast.visibility) Hashtbl.t = Hashtbl.create 16
let module_aliases : (string, loaded_module) Hashtbl.t = Hashtbl.create 16
let lazy_imports : (string, loaded_module * string * export_kind) Hashtbl.t = Hashtbl.create 16

let vis_to_string = function
  | Ast.VisPublic -> "pub"
  | Ast.VisProtected -> "prot"
  | Ast.VisPrivate -> "priv"
  | Ast.VisInternal -> "pkg"

let is_vis_accessible = function
  | Ast.VisPublic | Ast.VisInternal -> true
  | Ast.VisProtected | Ast.VisPrivate -> false

let is_vis_accessible_in_type (target_type : string) (vis : Ast.visibility) : bool =
  match vis with
  | Ast.VisPublic | Ast.VisInternal -> true
  | Ast.VisProtected ->
    (match !current_type_ctx with
     | Some (cur_t, _, _)
       when cur_t = target_type
         || String.starts_with ~prefix:(target_type ^ ".") cur_t
         || !Ty.class_subtype_hook cur_t target_type -> true
     | _ -> false)
  | Ast.VisPrivate ->
    (match !current_type_ctx with
     | Some (cur_t, _, _)
       when cur_t = target_type || String.starts_with ~prefix:(target_type ^ ".") cur_t -> true
     | _ -> false)

let user_types : (string, user_type_info) Hashtbl.t = Hashtbl.create 16
let enum_variants : (string, (string * string) list) Hashtbl.t = Hashtbl.create 16

type fun_ret_ctx =
  | RetNone
  | RetExplicit of Ty.t
  | RetInferred of Ty.t option ref

type active_loop = {
  loop_id : int;
  label : (string * Span.t) option;
}

type hooks = {
  check_expr : env -> Ast.expr -> (Typed_ast.expr, Diagnostic.t) result;
  check_expr_any : env -> Ast.expr -> (Typed_ast.expr, Diagnostic.t) result;
  check_call :
    env ->
    Ast.expr ->
    Typed_ast.expr ->
    Ty.fun_param list ->
    Ty.t ->
    Ast.expr ->
    Ast.call_arg list ->
    (Typed_ast.expr, Diagnostic.t) result;
  check_collection_items :
    env -> Ast.collection_item list -> ((Typed_ast.collection_item * Ty.t list) list, Diagnostic.t) result;
  check_index_access :
    env -> span:Span.t -> Ast.expr -> Ast.expr -> (Typed_ast.expr * Typed_ast.expr * Ty.t, Diagnostic.t) result;
  check_lvalue :
    env ->
    for_op:string ->
    Ast.lvalue ->
    (Typed_ast.lvalue * Ty.t * string, Diagnostic.t) result;
  check_stmt :
    env ->
    string list ref ->
    active_loop list ->
    int ref ->
    Ast.stmt ->
    (Typed_ast.stmt, Diagnostic.t list) result;
  check_program : Ast.program -> (Typed_ast.program, Diagnostic.t list) result;
}

let current_fun : fun_ret_ctx ref = ref RetNone
let fn_outer : (string, unit) Hashtbl.t option ref = ref None
let root_scope_ref : string list ref option ref = ref None
let current_scope_vars : string list ref option ref = ref None
let next_lambda_id : int ref = ref 0

let fun_param_names : (Span.t, string list) Hashtbl.t = Hashtbl.create 16
let var_param_names : (string, string list) Hashtbl.t = Hashtbl.create 16
let expr_param_names : (Span.t, string list) Hashtbl.t = Hashtbl.create 16
let fun_param_defaults : (Span.t, (int * Typed_ast.expr) list) Hashtbl.t = Hashtbl.create 16
let var_param_defaults : (string, (int * Typed_ast.expr) list) Hashtbl.t = Hashtbl.create 16
let expr_param_defaults : (Span.t, (int * Typed_ast.expr) list) Hashtbl.t = Hashtbl.create 16

type fun_overload = {
  fo_name : string;
  fo_mangled : string;
  fo_decl_span : Span.t;
  fo_params : Ty.fun_param list;
  fo_param_names : string list;
  fo_defaults : (int * Typed_ast.expr) list;
  fo_ret : Ty.t;
}

let fun_overloads : (string, fun_overload list) Hashtbl.t = Hashtbl.create 16

let register_expr_call_meta (span : Span.t) (pnames : string list)
    (defaults : (int * Typed_ast.expr) list) : unit =
  Hashtbl.replace expr_param_names span pnames;
  if defaults <> [] then Hashtbl.replace expr_param_defaults span defaults

let register_fun_call_meta (span : Span.t) (pnames : string list)
    (defaults : (int * Typed_ast.expr) list) : unit =
  Hashtbl.replace fun_param_names span pnames;
  if defaults <> [] then Hashtbl.replace fun_param_defaults span defaults

let copy_var_call_meta (env : env) ~(from_expr : Ast.expr) ~(to_name : string) : unit =
  let set_opt tbl key = function Some v -> Hashtbl.replace tbl key v | None -> Hashtbl.remove tbl key in
  match from_expr.desc with
  | Ast.ExprIdent orig_name ->
    (match Hashtbl.find_opt var_param_names orig_name with
     | Some pnames ->
       Hashtbl.replace var_param_names to_name pnames;
       set_opt var_param_defaults to_name (Hashtbl.find_opt var_param_defaults orig_name)
     | None ->
       (match Hashtbl.find_opt env orig_name with
        | Some info ->
          set_opt var_param_names to_name (Hashtbl.find_opt fun_param_names info.decl_span);
          set_opt var_param_defaults to_name (Hashtbl.find_opt fun_param_defaults info.decl_span)
        | None ->
          Hashtbl.remove var_param_names to_name;
          Hashtbl.remove var_param_defaults to_name))
  | _ ->
    set_opt var_param_names to_name (Hashtbl.find_opt expr_param_names from_expr.span);
    set_opt var_param_defaults to_name (Hashtbl.find_opt expr_param_defaults from_expr.span)

let is_intrinsic_fn : (string -> bool) ref = ref (fun _ -> false)

let find_conflict (env : env) (name : string) : symbol_info option =
  if !is_intrinsic_fn name then
    Some { ty = Ty.Void; decl_span = Span.dummy; is_const = true; const_kind = DeepConst; is_ref_param = false; const_int = None }
  else
    match Hashtbl.find_opt env name with
  | None -> None
  | Some prev ->
    (match !fn_outer with
     | Some outer when Hashtbl.mem outer name ->
       Hashtbl.remove outer name;
       None
     | _ -> Some prev)

let check_loop_label (loop_stack : active_loop list) (label : (string * Span.t) option)
    : Diagnostic.t option =
  match label with
  | None -> None
  | Some (lbl, lbl_span) ->
    (match
       List.find_opt
         (fun al ->
           match al.label with
           | Some (prev_lbl, _) -> prev_lbl = lbl
           | None -> false)
         loop_stack
     with
     | None -> None
     | Some { label = Some (_, prev_sp); _ } ->
       Some
         (Diagnostic.error
            ~hint:(Printf.sprintf "previously defined on an enclosing loop at %s" (Span.to_string prev_sp))
            ~code:"E0103"
            ~span:lbl_span
            (Printf.sprintf "loop label '%s' is already defined on an enclosing loop" lbl))
     | Some _ -> None)
