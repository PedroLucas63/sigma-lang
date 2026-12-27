open Sigma_common
open Sigma_diagnostics
open Sigma_sema

type var_usage = {
  name : string;
  span : Span.t;
  mutable used : bool;
}

let current_decl_order : var_usage list ref ref = ref (ref [])

let rec mark_expr_usage tbl (e : Typed_ast.expr) =
  match e.desc with
  | Typed_ast.TExprObjCall { toc_recv; toc_arg; _ } ->
    mark_expr_usage tbl toc_recv;
    Option.iter (mark_expr_usage tbl) toc_arg
  | Typed_ast.TExprCoalesce (l, r) -> mark_expr_usage tbl l; mark_expr_usage tbl r
  | Typed_ast.TExprNullField { tnf_recv; _ } -> mark_expr_usage tbl tnf_recv
  | Typed_ast.TExprAs { tas_expr; _ } -> mark_expr_usage tbl tas_expr
  | Typed_ast.TExprInt _
  | Typed_ast.TExprFloat _
  | Typed_ast.TExprDouble _
  | Typed_ast.TExprDecimal _
  | Typed_ast.TExprBool _
  | Typed_ast.TExprChar _
  | Typed_ast.TExprString _
  | Typed_ast.TExprNull -> ()
  | Typed_ast.TExprInterp parts ->
    List.iter
      (function
        | Typed_ast.TInterpLit _ -> ()
        | Typed_ast.TInterpExpr (ie, _) -> mark_expr_usage tbl ie)
      parts
  | Typed_ast.TExprIntrinsic (_, args) ->
    List.iter (fun (a : Typed_ast.typed_call_arg) -> mark_expr_usage tbl a.tca_expr) args
  | Typed_ast.TExprIdent name ->
    (match Hashtbl.find_opt tbl name with
     | Some u -> u.used <- true
     | None -> ())
  | Typed_ast.TExprTuple items | Typed_ast.TExprArray items ->
    List.iter
      (function
        | Typed_ast.TItemExpr sub | Typed_ast.TItemSpread sub ->
          mark_expr_usage tbl sub)
      items
  | Typed_ast.TExprIndex (target, idx) ->
    mark_expr_usage tbl target;
    mark_expr_usage tbl idx
  | Typed_ast.TExprCall { callee; args; _ } ->
    mark_expr_usage tbl callee;
    List.iter (fun (a : Typed_ast.typed_call_arg) -> mark_expr_usage tbl a.tca_expr) args
  | Typed_ast.TExprStructInit { tsi_args; _ } ->
    List.iter (mark_expr_usage tbl) tsi_args
  | Typed_ast.TExprNewWithInits { nwi_ctor; nwi_inits } ->
    mark_expr_usage tbl nwi_ctor; List.iter (fun (_, e) -> mark_expr_usage tbl e) nwi_inits
  | Typed_ast.TExprField (base, _, _) | Typed_ast.TExprIfaceGetProp { tig_recv = base; _ }
  | Typed_ast.TExprIs { tis_expr = base; _ } | Typed_ast.TExprCast { tcast_expr = base; _ } ->
    mark_expr_usage tbl base
  | Typed_ast.TExprIfaceCall { tic_recv; tic_args; _ } ->
    mark_expr_usage tbl tic_recv;
    List.iter (fun (a : Typed_ast.typed_call_arg) -> mark_expr_usage tbl a.tca_expr) tic_args
  | Typed_ast.TExprUnary (_, sub) ->
    mark_expr_usage tbl sub
  | Typed_ast.TExprBinary (_, lhs, rhs) | Typed_ast.TExprSeq (lhs, rhs) ->
    mark_expr_usage tbl lhs;
    mark_expr_usage tbl rhs
  | Typed_ast.TExprChainCmp (e1, _, e2, _, e3)
  | Typed_ast.TExprTernary (e1, e2, e3) ->
    mark_expr_usage tbl e1;
    mark_expr_usage tbl e2;
    mark_expr_usage tbl e3
  | Typed_ast.TExprAssign (lval, op, rhs) ->
    (match lval with
     | Typed_ast.TLValIdent name ->
       if op <> Sigma_syntax.Ast.AssignEq then begin
         match Hashtbl.find_opt tbl name with
         | Some u -> u.used <- true
         | None -> ()
       end
     | Typed_ast.TLValIndex (target, idx) ->
       mark_expr_usage tbl target;
       mark_expr_usage tbl idx
     | Typed_ast.TLValField (target, _, _) | Typed_ast.TLValIfaceProp (target, _, _) ->
       mark_expr_usage tbl target);
    mark_expr_usage tbl rhs
  | Typed_ast.TExprIncDec (_, lval) ->
    (match lval with
     | Typed_ast.TLValIdent name ->
       (match Hashtbl.find_opt tbl name with
        | Some u -> u.used <- true
        | None -> ())
     | Typed_ast.TLValIndex (target, idx) ->
       mark_expr_usage tbl target;
       mark_expr_usage tbl idx
     | Typed_ast.TLValField (target, _, _) | Typed_ast.TLValIfaceProp (target, _, _) ->
       mark_expr_usage tbl target)
  | Typed_ast.TExprLambda fd ->
    let saved = Hashtbl.copy tbl in
    List.iter (fun (tp : Typed_ast.typed_param) -> Hashtbl.remove tbl tp.tp_name) fd.tf_params;
    List.iter (lint_stmt tbl !current_decl_order) fd.tf_body;
    Hashtbl.iter (fun k v -> if not (Hashtbl.mem tbl k) then Hashtbl.replace tbl k v) saved

and lint_stmt tbl decl_order (s : Typed_ast.stmt) =
  match s.desc with
  | Typed_ast.TStmtVarDecl v ->
    mark_expr_usage tbl v.init;
    if not (String.starts_with ~prefix:"_" v.name) then begin
      let u = { name = v.name; span = v.name_span; used = false } in
      Hashtbl.replace tbl v.name u;
      decl_order := u :: !decl_order
    end
  | Typed_ast.TStmtDestruct d ->
    mark_expr_usage tbl d.init;
    List.iter
      (fun (bind : Typed_ast.destruct_binding) ->
        match bind.name with
        | None -> ()
        | Some name ->
          if not (String.starts_with ~prefix:"_" name) then begin
            let u = { name; span = bind.name_span; used = false } in
            Hashtbl.replace tbl name u;
            decl_order := u :: !decl_order
          end)
      d.bindings
  | Typed_ast.TStmtBlock stmts ->
    let block_vars = ref [] in
    List.iter
      (fun (sub : Typed_ast.stmt) ->
        match sub.desc with
        | Typed_ast.TStmtVarDecl v -> block_vars := v.name :: !block_vars
        | Typed_ast.TStmtDestruct d ->
          List.iter
            (fun (bind : Typed_ast.destruct_binding) ->
              match bind.name with
              | Some name -> block_vars := name :: !block_vars
              | None -> ())
            d.bindings
        | _ -> ())
      stmts;
    List.iter (lint_stmt tbl decl_order) stmts;
    List.iter (Hashtbl.remove tbl) !block_vars
  | Typed_ast.TStmtIf { cond; then_branch; else_branch } ->
    mark_expr_usage tbl cond;
    lint_stmt tbl decl_order then_branch;
    Option.iter (lint_stmt tbl decl_order) else_branch
  | Typed_ast.TStmtThrow e -> mark_expr_usage tbl e
  | Typed_ast.TStmtRethrow -> ()
  | Typed_ast.TStmtTry { ttry_body; ttry_handlers; ttry_finally } ->
    List.iter (lint_stmt tbl decl_order) ttry_body;
    List.iter (fun (h : Typed_ast.typed_exn_handler) -> List.iter (lint_stmt tbl decl_order) h.teh_body) ttry_handlers;
    Option.iter (List.iter (lint_stmt tbl decl_order)) ttry_finally
  | Typed_ast.TStmtWhile { cond; body; _ } ->
    mark_expr_usage tbl cond;
    lint_stmt tbl decl_order body
  | Typed_ast.TStmtFor { init; cond; step; body; _ } ->
    let loop_vars =
      match init with
      | Typed_ast.TForInitVarDecl v ->
        lint_stmt tbl decl_order { Typed_ast.desc = Typed_ast.TStmtVarDecl v; span = s.span };
        [ v.name ]
      | Typed_ast.TForInitDestruct d ->
        lint_stmt tbl decl_order { Typed_ast.desc = Typed_ast.TStmtDestruct d; span = s.span };
        List.filter_map (fun (bind : Typed_ast.destruct_binding) -> bind.name) d.bindings
      | Typed_ast.TForInitExpr e ->
        mark_expr_usage tbl e;
        []
    in
    mark_expr_usage tbl cond;
    mark_expr_usage tbl step;
    lint_stmt tbl decl_order body;
    List.iter (Hashtbl.remove tbl) loop_vars
  | Typed_ast.TStmtForeach { head; collection; body; _ } ->
    mark_expr_usage tbl collection;
    let loop_vars =
      match head with
      | Typed_ast.TForeachVar { name = None; _ } -> []
      | Typed_ast.TForeachVar { name = Some name; name_span; _ } ->
        if not (String.starts_with ~prefix:"_" name) then begin
          let u = { name; span = name_span; used = false } in
          Hashtbl.replace tbl name u;
          decl_order := u :: !decl_order
        end;
        [ name ]
      | Typed_ast.TForeachDestruct { bindings; _ } ->
        List.iter
          (fun (bind : Typed_ast.destruct_binding) ->
            match bind.name with
            | None -> ()
            | Some name ->
              if not (String.starts_with ~prefix:"_" name) then begin
                let u = { name; span = bind.name_span; used = false } in
                Hashtbl.replace tbl name u;
                decl_order := u :: !decl_order
              end)
          bindings;
        List.filter_map (fun (bind : Typed_ast.destruct_binding) -> bind.name) bindings
    in
    lint_stmt tbl decl_order body;
    List.iter (Hashtbl.remove tbl) loop_vars
  | Typed_ast.TStmtBreak _ | Typed_ast.TStmtContinue _ -> ()
  | Typed_ast.TStmtAssert { actual; expected; message } ->
    mark_expr_usage tbl actual;
    mark_expr_usage tbl expected;
    Option.iter (mark_expr_usage tbl) message
  | Typed_ast.TStmtAssertError { message; _ } ->
    Option.iter (mark_expr_usage tbl) message
  | Typed_ast.TStmtFunDecl fd ->
    let saved = Hashtbl.copy tbl in
    List.iter (fun (tp : Typed_ast.typed_param) -> Hashtbl.remove tbl tp.tp_name) fd.tf_params;
    List.iter (lint_stmt tbl decl_order) fd.tf_body;
    (* Restaura entradas escondidas por parâmetros/locais da função. *)
    Hashtbl.iter (fun k v -> if not (Hashtbl.mem tbl k) then Hashtbl.replace tbl k v) saved
  | Typed_ast.TStmtTypeDecl tud ->
    List.iter
      (fun fd -> lint_stmt tbl decl_order { Typed_ast.desc = Typed_ast.TStmtFunDecl fd; span = s.span })
      tud.tud_methods
  | Typed_ast.TStmtMultiAssign { tma_targets; tma_rhs } ->
    mark_expr_usage tbl tma_rhs;
    List.iter
      (function
        | Typed_ast.TTargetDiscard | Typed_ast.TTargetLVal (Typed_ast.TLValIdent _, _) -> ()
        | Typed_ast.TTargetLVal (Typed_ast.TLValIndex (t, i), _) ->
          mark_expr_usage tbl t;
          mark_expr_usage tbl i
        | Typed_ast.TTargetLVal ((Typed_ast.TLValField (t, _, _) | Typed_ast.TLValIfaceProp (t, _, _)), _) ->
          mark_expr_usage tbl t)
      tma_targets
  | Typed_ast.TStmtReturn eo ->
    Option.iter (mark_expr_usage tbl) eo
  | Typed_ast.TStmtExpr e ->
    mark_expr_usage tbl e
  | Typed_ast.TStmtExtern _ -> ()

let lint_program (prog : Typed_ast.program) : Diagnostic.t list =
  let tbl : (string, var_usage) Hashtbl.t = Hashtbl.create 16 in
  let decl_order = ref [] in
  current_decl_order := decl_order;
  List.iter (lint_stmt tbl decl_order) prog;
  List.rev !decl_order
  |> List.filter_map (fun u ->
       if not u.used then
         Some
           (Diagnostic.warning
              ~hint:(Printf.sprintf "prefix with underscore '_%s' if intentional, or use 'println(%s);'" u.name u.name)
              ~code:"W0001"
              ~span:u.span
              (Printf.sprintf "unused variable '%s'" u.name))
       else None)
