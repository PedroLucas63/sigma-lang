open Sigma_sema
open Codegen_c_ctx

type owned_kind =
  | OwnedObj
  | OwnedFn

type owned_var = {
  ov_name : string;
  ov_kind : owned_kind;
}

type scope = {
  sc_loop_id : int option;
  mutable sc_vars : owned_var list;
}

let scopes : scope list ref = ref []

let reset () = scopes := []

let push_scope ?loop_id () =
  scopes := { sc_loop_id = loop_id; sc_vars = [] } :: !scopes

let pop_scope () =
  match !scopes with
  | [] -> []
  | sc :: rest ->
    scopes := rest;
    sc.sc_vars

let owned_kind_of_ty = function
  | Ty.Tuple _ | Ty.Array _ | Ty.DynArray _ | Ty.User _ | Ty.WildcardUser _ -> Some OwnedObj
  | Ty.Fun _ -> Some OwnedFn
  | _ -> None

let is_fresh_alloc_expr (e : Typed_ast.expr) : bool =
  match e.desc with
  | Typed_ast.TExprTuple _
  | Typed_ast.TExprArray _
  | Typed_ast.TExprStructInit _
  | Typed_ast.TExprLambda _
  | Typed_ast.TExprBinary (Sigma_syntax.Ast.BinAdd, _, _) ->
    (match e.ty with
     | Ty.Tuple _ | Ty.Array _ | Ty.DynArray _ | Ty.User _ | Ty.Fun _ -> true
     | _ -> false)
  | Typed_ast.TExprBinary (Sigma_syntax.Ast.BinMul, _, _) ->
    (match e.ty with
     | Ty.Array _ | Ty.DynArray _ -> true
     | _ -> false)
  | _ -> false

let wrap_retain (ty : Ty.t) (e : Typed_ast.expr) (c_expr : string) : string =
  match owned_kind_of_ty ty with
  | None -> c_expr
  | Some OwnedObj ->
    if is_fresh_alloc_expr e then c_expr
    else Printf.sprintf "sgm_obj_retain(%s)" c_expr
  | Some OwnedFn ->
    if is_fresh_alloc_expr e then c_expr
    else Printf.sprintf "sgm_fn_retain(%s)" c_expr

let wrap_retain_raw (ty : Ty.t) (c_expr : string) : string =
  match owned_kind_of_ty ty with
  | None -> c_expr
  | Some OwnedObj -> Printf.sprintf "sgm_obj_retain(%s)" c_expr
  | Some OwnedFn -> Printf.sprintf "sgm_fn_retain(%s)" c_expr

let register_local (name : string) (ty : Ty.t) : unit =
  match !scopes, owned_kind_of_ty ty with
  | sc :: _, Some ov_kind when not (Hashtbl.mem current_boxed name) ->
    sc.sc_vars <- { ov_name = name; ov_kind } :: sc.sc_vars
  | _ -> ()

let is_tracked_local (name : string) : bool =
  List.exists (fun sc -> List.exists (fun ov -> ov.ov_name = name) sc.sc_vars) !scopes

let emit_release_var (buf : Buffer.t) (indent : string) (ov : owned_var) : unit =
  let cname = mangle_ident ov.ov_name in
  match ov.ov_kind with
  | OwnedObj -> Buffer.add_string buf (Printf.sprintf "%ssgm_obj_release(%s);\n" indent cname)
  | OwnedFn -> Buffer.add_string buf (Printf.sprintf "%ssgm_fn_release(%s);\n" indent cname)

let emit_release_list ?(skip = []) (buf : Buffer.t) (indent : string) (vars : owned_var list) : unit =
  List.iter
    (fun ov ->
      if not (List.mem ov.ov_name skip) then emit_release_var buf indent ov)
    vars

let emit_pop_scope (buf : Buffer.t) (indent : string) : unit =
  emit_release_list buf indent (pop_scope ())

let emit_release_all_scopes ?(skip = []) (buf : Buffer.t) (indent : string) : unit =
  List.iter (fun sc -> emit_release_list ~skip buf indent sc.sc_vars) !scopes

let rec collect_returned_idents (e : Typed_ast.expr) : string list =
  match e.desc with
  | Typed_ast.TExprIdent x -> [ x ]
  | Typed_ast.TExprTuple items | Typed_ast.TExprArray items ->
    List.concat_map
      (function Typed_ast.TItemExpr it | Typed_ast.TItemSpread it -> collect_returned_idents it)
      items
  | Typed_ast.TExprStructInit { tsi_args; _ } ->
    List.concat_map collect_returned_idents tsi_args
  | Typed_ast.TExprTernary (_, t, f) ->
    collect_returned_idents t @ collect_returned_idents f
  | Typed_ast.TExprField (b, _, _) -> collect_returned_idents b
  | Typed_ast.TExprIndex (b, _) -> collect_returned_idents b
  | _ -> []

let emit_release_to_loop (buf : Buffer.t) (indent : string) (target_loop_id : int) : unit =
  let rec go = function
    | [] -> ()
    | sc :: rest ->
      emit_release_list buf indent sc.sc_vars;
      (match sc.sc_loop_id with
       | Some id when id = target_loop_id -> ()
       | _ -> go rest)
  in
  go !scopes
