open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let binop_to_op_name = function
  | Ast.BinAdd -> Some "__op_add"
  | Ast.BinSub -> Some "__op_sub"
  | Ast.BinMul -> Some "__op_mul"
  | Ast.BinDiv -> Some "__op_div"
  | Ast.BinIntDiv -> Some "__op_idiv"
  | Ast.BinMod -> Some "__op_mod"
  | Ast.BinPow -> Some "__op_pow"
  | Ast.BinEq -> Some "__op_eq"
  | Ast.BinNe -> Some "__op_ne"
  | Ast.BinLt -> Some "__op_lt"
  | Ast.BinGt -> Some "__op_gt"
  | Ast.BinLe -> Some "__op_le"
  | Ast.BinGe -> Some "__op_ge"
  | _ -> None

let assign_op_to_op_name = function
  | Ast.AssignAdd -> Some "__op_add_assign"
  | Ast.AssignSub -> Some "__op_sub_assign"
  | Ast.AssignMul -> Some "__op_mul_assign"
  | Ast.AssignDiv -> Some "__op_div_assign"
  | Ast.AssignIntDiv -> Some "__op_idiv_assign"
  | Ast.AssignMod -> Some "__op_mod_assign"
  | Ast.AssignPow -> Some "__op_pow_assign"
  | _ -> None

let match_methods (cands : (string * user_method) list) (arg_tys : Ty.t list)
    : [`None | `One of string * user_method | `Ambiguous] =
  let exact =
    List.filter
      (fun (_, m) ->
        List.length m.um_params = List.length arg_tys
        && List.for_all2 (fun (p : Ty.fun_param) t -> Ty.equal p.pty t) m.um_params arg_tys)
      cands
  in
  match exact with
  | [ x ] -> `One x
  | _ :: _ :: _ -> `Ambiguous
  | [] ->
    let compat =
      List.filter
        (fun (_, m) ->
          List.length m.um_params = List.length arg_tys
          && List.for_all2 (fun (p : Ty.fun_param) t -> Ty.is_compatible ~expected:p.pty ~actual:t) m.um_params arg_tys)
        cands
    in
    (match compat with
     | [] -> `None
     | [ x ] -> `One x
     | _ :: _ :: _ -> `Ambiguous)

let make_op_call ~span ~(is_static : bool) (tname : string) (m : user_method) (args : Typed_ast.expr list)
    : (Typed_ast.expr, Diagnostic.t) result =
  if not (is_vis_accessible_in_type tname m.um_vis) then
    Error (Diagnostic.error ~code:"E0124" ~span
             (Printf.sprintf "cannot invoke %s operator of '%s'" (vis_to_string m.um_vis) tname))
  else
    let callee_ty = Ty.Fun (m.um_params, m.um_ret) in
    let callee = { Typed_ast.desc = Typed_ast.TExprIdent m.um_mangled; ty = callee_ty; span } in
    let targs =
      if is_static then
        List.mapi (fun i e -> { Typed_ast.tca_idx = i; tca_mode = Ty.ParamVal; tca_is_out_var = false; tca_is_this = false; tca_expr = e }) args
      else
        match args with
        | this_e :: rest ->
          { Typed_ast.tca_idx = 0; tca_mode = Ty.ParamVal; tca_is_out_var = false; tca_is_this = true; tca_expr = this_e }
          :: List.mapi (fun i e -> { Typed_ast.tca_idx = i + 1; tca_mode = Ty.ParamVal; tca_is_out_var = false; tca_is_this = false; tca_expr = e }) rest
        | [] -> []
    in
    Ok { Typed_ast.desc = Typed_ast.TExprCall { callee; args = targs; full = true }; ty = m.um_ret; span }

let collect_static_ops (ty : Ty.t) (op_name : string) : (string * user_method) list =
  match ty with
  | Ty.User (_, tname) ->
    (match Hashtbl.find_opt user_types tname with
     | Some info ->
       List.filter_map (fun m -> if m.um_is_static && m.um_name = op_name then Some (tname, m) else None) info.ut_methods
     | None -> [])
  | _ -> []

let make_lambda_call ~span name params ret body args =
  let id = !next_lambda_id in
  incr next_lambda_id;
  let p_tys = List.map (fun (_, ty, m) -> { Ty.pty = ty; pmode = m }) params in
  let tf_params = List.map (fun (n, ty, m) -> { Typed_ast.tp_name = n; tp_ty = ty; tp_mode = m }) params in
  let lam_ty = Ty.Fun (p_tys, ret) in
  let fd : Typed_ast.fun_decl = { tf_name = Printf.sprintf "__%s_%d" name id; tf_name_span = span; tf_params; tf_ret = ret; tf_captures = []; tf_body = body } in
  let lam = { Typed_ast.desc = Typed_ast.TExprLambda fd; ty = lam_ty; span } in
  let targs = List.mapi (fun i (m, e) -> { Typed_ast.tca_idx = i; tca_mode = m; tca_is_out_var = false; tca_is_this = false; tca_expr = e }) args in
  { Typed_ast.desc = Typed_ast.TExprCall { callee = lam; args = targs; full = true }; ty = ret; span }

let dedup_cands (cands : (string * user_method) list) : (string * user_method) list =
  let seen = Hashtbl.create 8 in
  List.filter (fun (_, m) -> if Hashtbl.mem seen m.um_mangled then false else (Hashtbl.add seen m.um_mangled (); true)) cands

let resolve_unary_op ~span op (tsub : Typed_ast.expr) =
  match tsub.ty with
  | Ty.User (_, tname) ->
    let op_name = match op with Ast.UnPos -> Some "__op_pos" | Ast.UnNeg -> Some "__op_neg" | _ -> None in
    Option.bind op_name (fun name ->
      let cands = collect_static_ops tsub.ty name in
      match match_methods cands [ tsub.ty ] with
      | `One (tn, m) -> Some (make_op_call ~span ~is_static:true tn m [ tsub ])
      | `Ambiguous -> Some (Error (Diagnostic.error ~code:"E0155" ~span (Printf.sprintf "ambiguous unary operator '%s' for '%s'" (Ast.unop_to_string op) tname)))
      | `None -> None)
  | _ -> None

let rec resolve_binary_op ~span op (tlhs : Typed_ast.expr) (trhs : Typed_ast.expr) =
  let is_user = function Ty.User _ -> true | _ -> false in
  if not (is_user tlhs.ty || is_user trhs.ty) then None
  else
    Option.bind (binop_to_op_name op) (fun op_name ->
      let cands = dedup_cands (collect_static_ops tlhs.ty op_name @ collect_static_ops trhs.ty op_name) in
      match match_methods cands [ tlhs.ty; trhs.ty ] with
      | `One (tn, m) -> Some (make_op_call ~span ~is_static:true tn m [ tlhs; trhs ])
      | `Ambiguous ->
        Some (Error (Diagnostic.error ~code:"E0155" ~span
                       (Printf.sprintf "ambiguous binary operator '%s' for (%s, %s)"
                          (Ast.binop_to_string op) (Ty.to_string tlhs.ty) (Ty.to_string trhs.ty))))
      | `None ->
        if op = Ast.BinNe then
          match resolve_binary_op ~span Ast.BinEq tlhs trhs with
          | Some (Ok eq_e) -> Some (Ok { Typed_ast.desc = Typed_ast.TExprUnary (Ast.UnNot, eq_e); ty = Ty.Bool; span })
          | Some (Error _ as err) -> Some err
          | None -> None
        else None)

let resolve_chain_cmp ~span (te1 : Typed_ast.expr) op1 (te2 : Typed_ast.expr) op2 (te3 : Typed_ast.expr) =
  let is_user = function Ty.User _ -> true | _ -> false in
  if not (is_user te1.ty || is_user te2.ty || is_user te3.ty) then None
  else
    let mid_e = { Typed_ast.desc = Typed_ast.TExprIdent "__chain_mid"; ty = te2.ty; span = te2.span } in
    let check_part lhs op rhs =
      match resolve_binary_op ~span op lhs rhs with
      | Some res -> res
      | None ->
        match Sema_ops.check_binary_type op lhs.ty rhs.ty with
        | Some Ty.Bool -> Ok { Typed_ast.desc = Typed_ast.TExprBinary (op, lhs, rhs); ty = Ty.Bool; span }
        | _ ->
          Error (Diagnostic.error ~code:"E0104" ~span
                   (Printf.sprintf "invalid relational operation: '%s' between '%s' and '%s'"
                      (Ast.binop_to_string op) (Ty.to_string lhs.ty) (Ty.to_string rhs.ty)))
    in
    Some
      (match check_part te1 op1 mid_e, check_part mid_e op2 te3 with
       | Error e, _ | _, Error e -> Error e
       | Ok left_cmp, Ok right_cmp ->
         let and_e = { Typed_ast.desc = Typed_ast.TExprBinary (Ast.BinAnd, left_cmp, right_cmp); ty = Ty.Bool; span } in
         let body = [ { Typed_ast.desc = Typed_ast.TStmtReturn (Some and_e); span } ] in
         Ok (make_lambda_call ~span "chain" [ ("__chain_mid", te2.ty, Ty.ParamVal) ] Ty.Bool body [ (Ty.ParamVal, te2) ]))

let collect_inst_ops (tname : string) (op_name : string) : (string * user_method) list =
  match Hashtbl.find_opt user_types tname with
  | Some info ->
    List.filter_map (fun m -> if (not m.um_is_static) && m.um_name = op_name then Some (tname, m) else None) info.ut_methods
  | None -> []

let resolve_index_get ~span (ttarget : Typed_ast.expr) (tidx : Typed_ast.expr) =
  match ttarget.ty with
  | Ty.User (_, tname) ->
    let cands = collect_inst_ops tname "__op_idx_get" in
    (match match_methods cands [ tidx.ty ] with
     | `One (tn, m) -> Some (make_op_call ~span ~is_static:false tn m [ ttarget; tidx ])
     | `Ambiguous -> Some (Error (Diagnostic.error ~code:"E0155" ~span (Printf.sprintf "ambiguous indexer '[]' on '%s'" tname)))
     | `None ->
       if cands <> [] then
         Some (Error (Diagnostic.error ~code:"E0104" ~span
                        (Printf.sprintf "no matching 'operator []' on '%s' for index of type '%s'" tname (Ty.to_string tidx.ty))))
       else None)
  | _ -> None

let resolve_index_set ~span (tbase : Typed_ast.expr) (tidx : Typed_ast.expr) (trhs : Typed_ast.expr) =
  match tbase.ty with
  | Ty.User (kind, tname) ->
    let cands = collect_inst_ops tname "__op_idx_set" in
    if cands = [] then None
    else if kind = Ty.KindRecord then
      Some (Error (Diagnostic.error ~code:"E0125" ~span (Printf.sprintf "cannot mutate immutable record '%s' via indexer" tname)))
    else
      (match match_methods cands [ tidx.ty; trhs.ty ] with
       | `One (tn, m) ->
         Some
           (match make_op_call ~span ~is_static:false tn m [ tbase; tidx; trhs ] with
            | Error e -> Error e
            | Ok call_e -> Ok { Typed_ast.desc = Typed_ast.TExprSeq (call_e, trhs); ty = trhs.ty; span })
       | `Ambiguous -> Some (Error (Diagnostic.error ~code:"E0155" ~span (Printf.sprintf "ambiguous indexer '[]=' on '%s'" tname)))
       | `None ->
         Some (Error (Diagnostic.error ~code:"E0104" ~span
                        (Printf.sprintf "no matching 'operator []=' on '%s' for (%s, %s)" tname (Ty.to_string tidx.ty) (Ty.to_string trhs.ty)))))
  | _ -> None

let resolve_compound_assign ~span (tlval : Typed_ast.lvalue) (tlval_expr : Typed_ast.expr) (op : Ast.assign_op) (trhs : Typed_ast.expr) =
  match tlval_expr.ty with
  | Ty.User (kind, tname) ->
    if kind = Ty.KindRecord then
      Some (Error (Diagnostic.error ~code:"E0125" ~span (Printf.sprintf "cannot mutate immutable record '%s'" tname)))
    else
      let manual_res =
        Option.bind (assign_op_to_op_name op) (fun op_name ->
          let cands = collect_inst_ops tname op_name in
          match match_methods cands [ trhs.ty ] with
          | `One (tn, m) ->
            Some
              (match make_op_call ~span ~is_static:false tn m [ tlval_expr; trhs ] with
               | Error e -> Error e
               | Ok call_e -> Ok { Typed_ast.desc = Typed_ast.TExprSeq (call_e, tlval_expr); ty = tlval_expr.ty; span })
          | `Ambiguous -> Some (Error (Diagnostic.error ~code:"E0155" ~span (Printf.sprintf "ambiguous compound operator '%s' on '%s'" (Ast.assign_op_to_string op) tname)))
          | `None -> None)
      in
      (match manual_res with
       | Some _ as r -> r
       | None ->
         Option.bind (Sema_ops.binop_of_assign_op op) (fun binop ->
           Option.map (function
             | Error e -> Error e
             | Ok (bin_call : Typed_ast.expr) ->
               if not (Ty.equal bin_call.ty tlval_expr.ty) then
                 Error (Diagnostic.error ~code:"E0104" ~span
                          (Printf.sprintf "compound assignment '%s' produces '%s', expected '%s'"
                             (Ast.assign_op_to_string op) (Ty.to_string bin_call.ty) (Ty.to_string tlval_expr.ty)))
               else
                 Ok { Typed_ast.desc = Typed_ast.TExprAssign (tlval, Ast.AssignEq, bin_call); ty = tlval_expr.ty; span })
             (resolve_binary_op ~span binop tlval_expr trhs)))
  | _ -> None

let resolve_incdec ~span (inc_op : Ast.incdec_op) (tlval : Typed_ast.lvalue) (tlval_expr : Typed_ast.expr) =
  match tlval_expr.ty with
  | Ty.User (kind, tname) ->
    let op_name = match inc_op with Ast.PreInc | Ast.PostInc -> "__op_inc" | Ast.PreDec | Ast.PostDec -> "__op_dec" in
    let cands = collect_static_ops tlval_expr.ty op_name in
    if cands = [] then None
    else if kind = Ty.KindRecord then
      Some (Error (Diagnostic.error ~code:"E0125" ~span (Printf.sprintf "cannot mutate immutable record '%s'" tname)))
    else
      (match match_methods cands [ tlval_expr.ty ] with
       | `One (tn, m) ->
         Some
           (match inc_op with
            | Ast.PreInc | Ast.PreDec ->
              (match make_op_call ~span ~is_static:true tn m [ tlval_expr ] with
               | Error e -> Error e
               | Ok call_e -> Ok { Typed_ast.desc = Typed_ast.TExprAssign (tlval, Ast.AssignEq, call_e); ty = tlval_expr.ty; span })
            | Ast.PostInc | Ast.PostDec ->
              (match tlval with
               | Typed_ast.TLValIdent vname ->
                 let p_expr = { Typed_ast.desc = Typed_ast.TExprIdent "_x"; ty = tlval_expr.ty; span } in
                 (match make_op_call ~span ~is_static:true tn m [ p_expr ] with
                  | Error e -> Error e
                  | Ok inc_call ->
                    let body =
                      [ { Typed_ast.desc = Typed_ast.TStmtVarDecl { Typed_ast.name = "_old"; name_span = span; is_const = false; ty = tlval_expr.ty; init = p_expr; was_default_initialized = false }; span };
                        { Typed_ast.desc = Typed_ast.TStmtExpr { Typed_ast.desc = Typed_ast.TExprAssign (Typed_ast.TLValIdent "_x", Ast.AssignEq, inc_call); ty = tlval_expr.ty; span }; span };
                        { Typed_ast.desc = Typed_ast.TStmtReturn (Some { Typed_ast.desc = Typed_ast.TExprIdent "_old"; ty = tlval_expr.ty; span }); span } ]
                    in
                    let v_arg = { Typed_ast.desc = Typed_ast.TExprIdent vname; ty = tlval_expr.ty; span } in
                    Ok (make_lambda_call ~span "post_op" [ ("_x", tlval_expr.ty, Ty.ParamRef) ] tlval_expr.ty body [ (Ty.ParamRef, v_arg) ]))
               | _ ->
                 (match make_op_call ~span ~is_static:true tn m [ tlval_expr ] with
                  | Error e -> Error e
                  | Ok inc_call ->
                    let assign_e = { Typed_ast.desc = Typed_ast.TExprAssign (tlval, Ast.AssignEq, inc_call); ty = tlval_expr.ty; span } in
                    let body = [ { Typed_ast.desc = Typed_ast.TStmtReturn (Some { Typed_ast.desc = Typed_ast.TExprIdent "_old"; ty = tlval_expr.ty; span }); span } ] in
                    Ok (make_lambda_call ~span "post_op" [ ("_old", tlval_expr.ty, Ty.ParamVal); ("_new", tlval_expr.ty, Ty.ParamVal) ] tlval_expr.ty body [ (Ty.ParamVal, tlval_expr); (Ty.ParamVal, assign_e) ]))))
       | `Ambiguous -> Some (Error (Diagnostic.error ~code:"E0155" ~span (Printf.sprintf "ambiguous operator on '%s'" tname)))
       | `None -> None)
  | _ -> None

let lval_as_expr ~span lval_ty = function
  | Typed_ast.TLValIdent n -> Some { Typed_ast.desc = Typed_ast.TExprIdent n; ty = lval_ty; span }
  | Typed_ast.TLValField (b, f, i) -> Some { Typed_ast.desc = Typed_ast.TExprField (b, f, i); ty = lval_ty; span }
  | _ -> None

let resolve_assign_user ~span tlval lval_ty op trhs =
  match op, tlval, lval_ty with
  | Ast.AssignEq, Typed_ast.TLValIndex (({ Typed_ast.ty = Ty.User _; _ } as tbase), tidx), _ ->
    (match resolve_index_set ~span tbase tidx trhs with
     | Some res -> Some res
     | None -> Some (Error (Diagnostic.error ~code:"E0104" ~span (Printf.sprintf "type '%s' does not define 'operator []='" (Ty.to_string tbase.ty)))))
  | _, Typed_ast.TLValIndex (({ Typed_ast.ty = Ty.User _; _ } as tbase), tidx), _ ->
    (match Sema_ops.binop_of_assign_op op, resolve_index_get ~span tbase tidx with
     | Some binop, Some (Ok cur_v) ->
       let new_v_res = match resolve_binary_op ~span binop cur_v trhs with Some r -> r | None ->
         match Sema_ops.check_binary_type binop cur_v.ty trhs.ty with
         | Some rty -> Ok { Typed_ast.desc = Typed_ast.TExprBinary (binop, cur_v, trhs); ty = rty; span }
         | None -> Error (Diagnostic.error ~code:"E0104" ~span (Printf.sprintf "invalid compound assignment '%s'" (Ast.assign_op_to_string op)))
       in
       (match new_v_res with Error e -> Some (Error e) | Ok new_v -> resolve_index_set ~span tbase tidx new_v)
     | Some _, Some (Error e) -> Some (Error e)
     | _ -> None)
  | _, _, Ty.User _ when op <> Ast.AssignEq ->
    Option.bind (lval_as_expr ~span lval_ty tlval) (fun le -> resolve_compound_assign ~span tlval le op trhs)
  | _ -> None

let resolve_incdec_user ~span inc_op tlval lval_ty =
  Option.bind (lval_as_expr ~span lval_ty tlval) (fun le -> resolve_incdec ~span inc_op tlval le)
