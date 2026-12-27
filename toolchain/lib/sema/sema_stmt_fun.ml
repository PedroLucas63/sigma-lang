open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env
open Sema_types
open Sema_captures

let check_return_stmt hooks (env : env) (s_span : Span.t) (eo : Ast.expr option)
    : (Typed_ast.stmt, Diagnostic.t list) result =
  let ret_err msg hint span = Error [ Diagnostic.error ~hint ~code:"E0111" ~span msg ] in
  match !current_fun with
  | RetNone ->
    ret_err "'return' used outside of a function"
      "'return' can only appear inside the body of a 'fn' or 'act'" s_span
  | RetExplicit ret_ty ->
    (match eo with
     | None ->
       if !in_ctor then
         (match !current_type_ctx with
          | Some (tname, kind, false) ->
            let this_e =
              { Typed_ast.desc = Typed_ast.TExprIdent "self"; ty = Ty.User (kind, tname); span = s_span }
            in
            Ok { Typed_ast.desc = Typed_ast.TStmtReturn (Some this_e); span = s_span }
          | _ -> Ok { Typed_ast.desc = Typed_ast.TStmtReturn None; span = s_span })
       else if ret_ty = Ty.Void then Ok { Typed_ast.desc = Typed_ast.TStmtReturn None; span = s_span }
       else
         ret_err
           (Printf.sprintf "'return' without a value in a function returning '%s'" (Ty.to_string ret_ty))
           "provide a value, e.g. 'return <expr>;'" s_span
     | Some e ->
       if ret_ty = Ty.Void then
         ret_err "an 'act' cannot return a value" "use 'return;' or declare a 'fn' with a return type" e.span
       else
         (match hooks.check_expr env e with
          | Error err -> Error [ err ]
          | Ok te ->
            let compat =
              Ty.equal te.ty ret_ty
              || (match ret_ty with Ty.Nullable inner -> Ty.equal te.ty inner || te.ty = Ty.Null | _ -> false)
            in
            if compat then
              Ok { Typed_ast.desc = Typed_ast.TStmtReturn (Some te); span = s_span }
            else
              ret_err
                (Printf.sprintf "type mismatch in 'return': expected '%s', found '%s'"
                   (Ty.to_string ret_ty) (Ty.to_string te.ty))
                "the returned value must have exactly the declared return type" te.span))
  | RetInferred r_ref ->
    (match eo with
     | None ->
       ret_err "'return' without a value in an anonymous 'fn'"
         "provide a value, e.g. 'return <expr>;', or use 'act(...) => ...' for a void procedure" s_span
     | Some e ->
       (match hooks.check_expr env e with
        | Error err -> Error [ err ]
        | Ok te ->
          (match !r_ref with
           | None ->
             r_ref := Some te.ty;
             Ok { Typed_ast.desc = Typed_ast.TStmtReturn (Some te); span = s_span }
           | Some prev_ty ->
             if Ty.equal te.ty prev_ty then
               Ok { Typed_ast.desc = Typed_ast.TStmtReturn (Some te); span = s_span }
             else
               ret_err
                 (Printf.sprintf "type mismatch in 'return': expected '%s', found '%s'"
                    (Ty.to_string prev_ty) (Ty.to_string te.ty))
                 "all 'return' branches in an anonymous 'fn' must return the exact same type" te.span)))

let check_fun_decl hooks (env : env) (scope_vars : string list ref) (next_loop_id : int ref)
    (s_span : Span.t) (fd : Ast.fun_decl) : (Typed_ast.stmt, Diagnostic.t list) result =
  if fd.fd_type_params <> [] then begin
    match Sema_generics.check_duplicate_type_params fd.fd_type_params with
    | Error e -> Error [ e ]
    | Ok () ->
      Hashtbl.replace Sema_generics.generic_funs fd.fd_name fd;
      Ok { Typed_ast.desc = Typed_ast.TStmtBlock []; span = s_span }
  end else
  let existing_fos = Option.value ~default:[] (Hashtbl.find_opt fun_overloads fd.fd_name) in
  let is_overload, conflict_errs =
    match find_conflict env fd.fd_name with
    | None -> (false, [])
    | Some prev ->
      if List.exists (fun fo -> fo.fo_decl_span = prev.decl_span) existing_fos then (true, [])
      else
        (false,
         [
           Diagnostic.error
             ~hint:(Printf.sprintf "previously declared at %s" (Span.to_string prev.decl_span))
             ~code:"E0103" ~span:fd.fd_name_span
             (Printf.sprintf "'%s' is already declared in this scope" fd.fd_name);
         ])
  in
  match resolve_fun_signature fd with
  | Error es -> Error (conflict_errs @ es)
  | Ok (params, ret) ->
    if conflict_errs <> [] then Error conflict_errs
    else
      match check_param_defaults hooks env fd.fd_params params with
      | Error es -> Error es
      | Ok defaults ->
        let params_ty = List.map (fun (tp : Typed_ast.typed_param) -> { Ty.pty = tp.tp_ty; pmode = tp.tp_mode }) params in
        let pnames = List.map (fun (tp : Typed_ast.typed_param) -> tp.tp_name) params in
        let ov_errs =
          if not is_overload then []
          else
            List.filter_map
              (fun fo -> Sema_overload.check_pair_conflict ~span:fd.fd_name_span ~name:fd.fd_name (params_ty, defaults) (fo.fo_params, fo.fo_defaults))
              existing_fos
        in
        if ov_errs <> [] then Error ov_errs
        else begin
        let emit_name =
          if is_overload then Printf.sprintf "__sgm_fn_%s__%s" fd.fd_name (Sema_overload.sig_key params_ty)
          else fd.fd_name
        in
        let fo =
          { fo_name = fd.fd_name; fo_mangled = emit_name; fo_decl_span = fd.fd_name_span;
            fo_params = params_ty; fo_param_names = pnames; fo_defaults = defaults; fo_ret = ret }
        in
        Hashtbl.replace fun_overloads fd.fd_name (if is_overload then existing_fos @ [ fo ] else [ fo ]);
        let fty = Ty.Fun (params_ty, ret) in
        Hashtbl.replace env emit_name
          { ty = fty; decl_span = fd.fd_name_span; is_const = true; const_kind = DeepConst; is_ref_param = false; const_int = None };
        scope_vars := emit_name :: !scope_vars;
        register_fun_call_meta fd.fd_name_span pnames defaults;
      let body_env : env = Hashtbl.copy env in
      let outer : (string, unit) Hashtbl.t = Hashtbl.create 16 in
      Hashtbl.iter (fun k _ -> Hashtbl.replace outer k ()) env;
      let saved_fun = !current_fun in
      let saved_outer = !fn_outer in
      current_fun := RetExplicit ret;
      fn_outer := Some outer;
      List.iter2
        (fun (p : Ast.fun_param) (tp : Typed_ast.typed_param) ->
          Hashtbl.remove outer tp.tp_name;
          let is_const = tp.tp_mode = Ty.ParamVal in
          let const_kind = if is_const then ShallowConst else NotConst in
          let is_ref_param = tp.tp_mode = Ty.ParamRef || tp.tp_mode = Ty.ParamOut in
          Hashtbl.replace body_env tp.tp_name
            { ty = tp.tp_ty; decl_span = p.param_span; is_const; const_kind; is_ref_param; const_int = None })
        fd.fd_params params;
      let body_scope = ref [] in
      let tbody = ref [] in
      let berrs = ref [] in
      List.iter
        (fun sub ->
          match hooks.check_stmt body_env body_scope [] next_loop_id sub with
          | Ok ts -> tbody := ts :: !tbody
          | Error es -> berrs := List.rev_append es !berrs)
        fd.fd_body;
      current_fun := saved_fun;
      fn_outer := saved_outer;
      match List.rev !berrs with
      | _ :: _ as errors -> Error errors
      | [] ->
        let tbody = List.rev !tbody in
        let out_errs = Sema_out_check.check_fun fd.fd_name fd.fd_name_span params tbody in
        if out_errs <> [] then Error out_errs
        else if ret <> Ty.Void && not (List.exists stmt_always_returns tbody) then
          Error
            [
              Diagnostic.error
                ~hint:"add a 'return <expr>;' on every path that reaches the end of the function"
                ~code:"E0111" ~span:fd.fd_name_span
                (Printf.sprintf "function '%s' may reach its end without returning a value" fd.fd_name);
            ]
        else
          match compute_captures env params emit_name tbody with
          | Error es -> Error es
          | Ok captures ->
            Ok
              {
                Typed_ast.desc =
                  Typed_ast.TStmtFunDecl
                    {
                      Typed_ast.tf_name = emit_name;
                      tf_name_span = fd.fd_name_span;
                      tf_params = params;
                      tf_ret = ret;
                      tf_captures = captures;
                      tf_body = tbody;
                    };
                span = s_span;
              }
    end
