open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env
open Sema_generics
open Sema_generics_inst

let split_variadic_targs (tps : Ast.type_param list) (tys : Ty.t list) : Ty.t list * Ty.t list =
  let has_var = List.exists (fun (tp : Ast.type_param) -> tp.tp_variadic) tps in
  if has_var then
    let non_var_n = List.length (List.filter (fun (tp : Ast.type_param) -> not tp.tp_variadic) tps) in
    let var_tys = if List.length tys > non_var_n then List.filteri (fun i _ -> i >= non_var_n) tys else [] in
    let fixed = List.filteri (fun i _ -> i < non_var_n) tys in
    (fixed, var_tys)
  else (tys, [])

let infer_arg_types hooks env (args : Ast.call_arg list) : (Ty.t list, Diagnostic.t) result =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | (a : Ast.call_arg) :: rest ->
      (match a.arg_mode with
       | Ast.ArgOutVar { var_type = Some te; _ } ->
         (match Sema_types.resolve_type_expr te None with
          | Error e -> Error e
          | Ok ty -> loop (ty :: acc) rest)
       | Ast.ArgOutVar { var_name; var_span; var_type = None } ->
         Error
           (Diagnostic.error ~code:"E0141" ~span:var_span
              (Printf.sprintf "cannot infer type for 'out var %s'; specify 'out var %s: <type>' or explicit type arguments '<...>'"
                 var_name var_name))
       | Ast.ArgVal | Ast.ArgRef | Ast.ArgOut ->
         (match hooks.check_expr env a.arg_value with
          | Error e -> Error e
          | Ok te -> loop (te.ty :: acc) rest))
  in
  loop [] args

let check_generic_fun_call hooks (env : env) (call_expr : Ast.expr) (name : string)
    (explicit_targs : Ast.type_expr list option) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result =
  match Hashtbl.find_opt generic_funs name with
  | None ->
    Error (Diagnostic.error ~code:"E0102" ~span:call_expr.span (Printf.sprintf "generic function '%s' not found" name))
  | Some fd ->
    let targs_res =
      match explicit_targs with
      | Some tes ->
        Result.map (split_variadic_targs fd.fd_type_params) (resolve_type_args_no_wildcard tes)
      | None ->
        (match infer_arg_types hooks env args with
         | Error e -> Error e
         | Ok arg_tys -> infer_call_type_args call_expr.span fd.fd_type_params fd.fd_params arg_tys)
    in
    match targs_res with
    | Error e -> Error e
    | Ok (targs, var_tys) ->
      (match instantiate_fun hooks env call_expr.span name targs var_tys with
       | Error e -> Error e
       | Ok (mangled, Ty.Fun (ptys, ret)) ->
         let callee_e : Ast.expr = { Ast.desc = Ast.ExprIdent mangled; span = call_expr.span } in
         let tcallee : Typed_ast.expr = { Typed_ast.desc = Typed_ast.TExprIdent mangled; ty = Ty.Fun (ptys, ret); span = call_expr.span } in
         hooks.check_call env call_expr tcallee ptys ret callee_e args
       | Ok (_, other) ->
         Error (Diagnostic.error ~code:"E0112" ~span:call_expr.span (Printf.sprintf "cannot call '%s'" (Ty.to_string other))))

let check_generic_method_call hooks (env : env) (call_expr : Ast.expr) (base : Ast.expr)
    (mname : string) (explicit_targs : Ast.type_expr list option) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result option =
  let owner_opt =
    match Sema_nested_types.type_path_of_expr env base with
    | Some id when Option.is_some (Sema_nested_types.lookup_user_type id) ->
      Option.map (fun (info : user_type_info) -> info.ut_name) (Sema_nested_types.lookup_user_type id)
    | _ ->
      (match hooks.check_expr env base with
       | Ok tbase -> (match tbase.ty with Ty.User (_, owner) -> Some owner | _ -> None)
       | Error _ -> None)
  in
  match owner_opt with
  | None -> None
  | Some owner ->
    (match Hashtbl.find_opt generic_methods (owner, mname) with
     | None -> None
     | Some md ->
       let targs_res =
         match explicit_targs with
         | Some tes ->
           Result.map (split_variadic_targs md.md_fun.fd_type_params) (resolve_type_args_no_wildcard tes)
         | None ->
           (match infer_arg_types hooks env args with
            | Error e -> Error e
            | Ok arg_tys -> infer_call_type_args call_expr.span md.md_fun.fd_type_params md.md_fun.fd_params arg_tys)
       in
       let res =
         match targs_res with
         | Error e -> Error e
         | Ok (targs, var_tys) ->
           (match instantiate_method hooks env call_expr.span owner mname targs var_tys with
            | Error e -> Error e
            | Ok mangled_m ->
              let callee' : Ast.expr = { Ast.desc = Ast.ExprField (base, mangled_m); span = call_expr.span } in
              (match Sema_methods.try_check_method_call hooks env ~span:call_expr.span ~call_expr ~callee:callee' base mangled_m args with
               | Some r -> r
               | None ->
                 (match hooks.check_expr env callee' with
                  | Error e -> Error e
                  | Ok tcallee ->
                    (match tcallee.ty with
                     | Ty.Fun (ptys, ret) -> hooks.check_call env call_expr tcallee ptys ret callee' args
                     | other ->
                       Error (Diagnostic.error ~code:"E0112" ~span:call_expr.span
                                (Printf.sprintf "cannot call a value of type '%s'" (Ty.to_string other)))))))
       in
       Some res)

let check_generic_new hooks (env : env) ~(span : Span.t) ~(is_ctor : bool)
    (name : string) (targs : Ast.type_expr list) (args : Ast.call_arg list) (inits : Ast.call_arg list option)
    : (Typed_ast.expr, Diagnostic.t) result =
  (match Hashtbl.find_opt lazy_imports name with
   | Some (m, orig_sym, ExpType _) -> Sema_modules.mark_used m orig_sym
   | _ -> ());
  match Sema_nested_types.lookup_generic_type name with
  | None -> Sema_user_types.check_new_expr hooks env ~span ~is_ctor name args inits
  | Some td ->
    let effective_name = td.Ast.td_name in
    let targs_res =
      if targs <> [] then resolve_type_args_no_wildcard targs
      else infer_new_type_args hooks env span td args
    in
    match targs_res with
    | Error e -> Error e
    | Ok resolved_targs ->
      (match instantiate_type hooks env span effective_name resolved_targs with
       | Error e -> Error e
       | Ok (Ty.User (_, mangled)) ->
         Sema_user_types.check_new_expr hooks env ~span ~is_ctor mangled args inits
       | Ok _ ->
         Error (Diagnostic.error ~code:"E0141" ~span "failed to instantiate generic type"))

let vis_str = function
  | Ast.VisPublic -> "pub" | Ast.VisInternal -> "pkg"
  | Ast.VisProtected -> "prot" | Ast.VisPrivate -> "priv"

let check_qualified_new hooks (env : env) ~(span : Span.t) ~(is_ctor : bool)
    (name : string) (targs : Ast.type_expr list) (args : Ast.call_arg list) (inits : Ast.call_arg list option)
    : (Typed_ast.expr, Diagnostic.t) result =
  if Option.is_some (Sema_nested_types.lookup_user_type name)
     || Option.is_some (Sema_nested_types.lookup_generic_type name) then
    check_generic_new hooks env ~span ~is_ctor name targs args inits
  else
  match String.split_on_char '.' name with
  | mod_alias :: (_ :: _ as rest_parts) ->
    let member = String.concat "." rest_parts in
    (match Hashtbl.find_opt module_aliases mod_alias with
     | None ->
       Error (Diagnostic.error ~code:"E0101" ~span (Printf.sprintf "unknown module or type '%s'" name))
     | Some m ->
       (match Hashtbl.find_opt m.mod_exports member with
        | Some (vis, _) when not (Sema_modules.is_exported_vis vis) ->
          Error (Diagnostic.error ~code:"E0130" ~span
                   (Printf.sprintf "symbol '%s' in module '%s' is %s and inaccessible"
                      member mod_alias (vis_str vis)))
        | Some (_, ExpType { exp_info; _ }) ->
          Sema_modules.mark_used m member;
          if not (Hashtbl.mem user_types exp_info.ut_name) then
            Hashtbl.replace user_types exp_info.ut_name exp_info;
          check_generic_new hooks env ~span ~is_ctor exp_info.ut_name targs args inits
        | Some (_, ExpGenericType td) ->
          Sema_modules.mark_used m member;
          if not (Hashtbl.mem generic_types td.Ast.td_name) then
            Hashtbl.replace generic_types td.Ast.td_name td;
          check_generic_new hooks env ~span ~is_ctor td.Ast.td_name targs args inits
        | Some (_, (ExpVal _ | ExpBuiltinIo _)) ->
          Error (Diagnostic.error ~code:"E0101" ~span
                   (Printf.sprintf "'%s' is not a type and cannot be instantiated with 'new'" name))
        | None ->
          (match Hashtbl.find_opt generic_types member with
           | Some td ->
             let vis = Option.value ~default:Ast.VisPrivate td.Ast.td_vis in
             if Sema_modules.is_exported_vis vis then begin
               Sema_modules.mark_used m member;
               check_generic_new hooks env ~span ~is_ctor member targs args inits
             end else
               Error (Diagnostic.error ~code:"E0130" ~span
                        (Printf.sprintf "symbol '%s' in module '%s' is %s and inaccessible"
                           member mod_alias (vis_str vis)))
           | None ->
             Error (Diagnostic.error ~code:"E0130" ~span
                      (Printf.sprintf "module '%s' has no symbol named '%s'" mod_alias member)))))
  | _ ->
    (match Hashtbl.find_opt lazy_imports name with
     | Some (m, orig_sym, ExpType _) -> Sema_modules.mark_used m orig_sym
     | _ -> ());
    check_generic_new hooks env ~span ~is_ctor name targs args inits
