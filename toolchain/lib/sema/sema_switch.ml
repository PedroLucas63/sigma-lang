open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let switch_counter = ref 0
let fresh_sw_var () = incr switch_counter; Printf.sprintf "_sgm_sw_%d" !switch_counter

let is_orderable_ty = function
  | Ty.Int | Ty.Float | Ty.Double | Ty.Decimal | Ty.Char -> true | _ -> false

let is_type_name env name =
  (not (Hashtbl.mem env name)) && (Hashtbl.mem user_types name || Option.is_some (Ty.of_string name))

let rec class_ancestors visited cname =
  if List.mem cname visited then List.rev visited
  else match Hashtbl.find_opt user_types cname with
    | Some { ut_parent = Some p; _ } -> class_ancestors (cname :: visited) p
    | _ -> List.rev (cname :: visited)

let common_supertype (t1 : Ty.t) (t2 : Ty.t) : Ty.t =
  if Ty.equal t1 t2 then t1
  else match t1, t2 with
    | Ty.User (Ty.KindClass, c1), Ty.User (Ty.KindClass, c2) ->
      let a2 = class_ancestors [] c2 in
      (match List.find_opt (fun anc -> List.mem anc a2) (class_ancestors [] c1) with
       | Some anc -> Ty.User (Ty.KindClass, anc) | None -> Ty.Object)
    | _ -> Ty.Object

let unify_arm_ty ~span (t1 : Ty.t) (t2 : Ty.t) : (Ty.t, Diagnostic.t) result =
  if Ty.equal t1 t2 then Ok t1
  else match t1, t2 with
    | Ty.Decimal, (Ty.Float | Ty.Double) | (Ty.Float | Ty.Double), Ty.Decimal ->
      Error (Diagnostic.error ~code:"E0104" ~span
               (Printf.sprintf "incompatible types in switch expression arms: '%s' and '%s'" (Ty.to_string t1) (Ty.to_string t2)))
    | Ty.Int, Ty.Float | Ty.Float, Ty.Int -> Ok Ty.Float
    | (Ty.Int | Ty.Float), Ty.Double | Ty.Double, (Ty.Int | Ty.Float) -> Ok Ty.Double
    | Ty.Int, Ty.Decimal | Ty.Decimal, Ty.Int -> Ok Ty.Decimal
    | Ty.Null, Ty.Nullable inner | Ty.Nullable inner, Ty.Null -> Ok (Ty.Nullable inner)
    | Ty.Null, inner | inner, Ty.Null -> Ok (Ty.Nullable inner)
    | Ty.Nullable a, b when Ty.equal a b -> Ok (Ty.Nullable a)
    | a, Ty.Nullable b when Ty.equal a b -> Ok (Ty.Nullable b)
    | _ -> Ok Ty.Object

let mk_bool sp b : Typed_ast.expr = { Typed_ast.desc = Typed_ast.TExprBool b; ty = Ty.Bool; span = sp }
let mk_cmp sp op l r : Typed_ast.expr = { Typed_ast.desc = Typed_ast.TExprBinary (op, l, r); ty = Ty.Bool; span = sp }

let bind_entry ty sp = { ty; decl_span = sp; is_const = true; const_kind = ShallowConst; is_ref_param = false; const_int = None }

let check_value_compat ~span (scrut_ty : Ty.t) (val_ty : Ty.t) =
  let ok =
    Ty.equal scrut_ty val_ty || scrut_ty = Ty.Object || val_ty = Ty.Object
    || (match scrut_ty with Ty.Nullable i -> Ty.equal i val_ty || val_ty = Ty.Null | _ -> false)
    || (match val_ty with Ty.Nullable i -> Ty.equal i scrut_ty || scrut_ty = Ty.Null | _ -> false)
    || (match scrut_ty, val_ty with
        | (Ty.Int | Ty.Float | Ty.Double), (Ty.Int | Ty.Float | Ty.Double) -> true
        | (Ty.Int | Ty.Decimal), (Ty.Int | Ty.Decimal) -> true | _ -> false)
  in
  if ok then Ok ()
  else Error (Diagnostic.error ~code:"E0159" ~span
                (Printf.sprintf "pattern of type '%s' is incompatible with switch value of type '%s'"
                   (Ty.to_string val_ty) (Ty.to_string scrut_ty)))

let check_single_pattern hooks env ~sw_var ~sw_ty (pat : Ast.switch_pattern) =
  let mk_sw sp : Typed_ast.expr = { Typed_ast.desc = Typed_ast.TExprIdent sw_var; ty = sw_ty; span = sp } in
  let sw_ast sp : Ast.expr = { Ast.desc = Ast.ExprIdent sw_var; span = sp } in
  match pat with
  | Ast.PatNull sp ->
    (match sw_ty with
     | Ty.Nullable _ | Ty.Null | Ty.Object ->
       Ok (mk_cmp sp Ast.BinEq (mk_sw sp) { Typed_ast.desc = Typed_ast.TExprNull; ty = Ty.Null; span = sp }, None)
     | _ -> Error (Diagnostic.error ~code:"E0159" ~span:sp
                     (Printf.sprintf "cannot match 'null' against non-nullable type '%s'" (Ty.to_string sw_ty))))
  | Ast.PatBind (bname, sp) -> Ok (mk_bool sp true, Some (bname, sw_ty, sp))
  | Ast.PatRange (lo, hi, sp) ->
    (match hooks.check_expr env lo, hooks.check_expr env hi with
     | Error e, _ | _, Error e -> Error e
     | Ok tlo, Ok thi ->
       if not (is_orderable_ty sw_ty) then
         Error (Diagnostic.error ~code:"E0159" ~span:sp
                  (Printf.sprintf "range pattern requires an orderable type, found '%s'" (Ty.to_string sw_ty)))
       else match check_value_compat ~span:lo.span sw_ty tlo.ty, check_value_compat ~span:hi.span sw_ty thi.ty with
         | Error e, _ | _, Error e -> Error e
         | Ok (), Ok () -> Ok (mk_cmp sp Ast.BinAnd (mk_cmp lo.span Ast.BinGe (mk_sw sp) tlo) (mk_cmp hi.span Ast.BinLe (mk_sw sp) thi), None))
  | Ast.PatType { pat_ty; pat_bind; pat_span } ->
    (match Sema_inheritance.check_is_expr hooks env ~span:pat_span (sw_ast pat_span) pat_ty pat_bind with
     | Error e -> Error e
     | Ok tis ->
       let bopt = Option.map (fun (bn, bsp) ->
         (bn, (match Sema_types.resolve_type_expr pat_ty None with Ok t -> t | Error _ -> Ty.Object), bsp)) pat_bind in
       Ok (tis, bopt))
  | Ast.PatValue ve ->
    (match ve.desc with
     | Ast.ExprIdent tname when is_type_name env tname ->
       (match Sema_inheritance.check_is_expr hooks env ~span:ve.span (sw_ast ve.span) (Ast.TypeNamed (tname, ve.span)) None with
        | Error e -> Error e | Ok tis -> Ok (tis, None))
     | _ ->
       (match hooks.check_expr env ve with
        | Error e -> Error e
        | Ok tve ->
          (match check_value_compat ~span:ve.span sw_ty tve.ty with
           | Error e -> Error e | Ok () -> Ok (mk_cmp ve.span Ast.BinEq (mk_sw ve.span) tve, None))))

let check_pattern_list hooks env ~sw_var ~sw_ty (pats : Ast.switch_pattern list) =
  let tmp_env = Hashtbl.copy env in
  Hashtbl.replace tmp_env sw_var (bind_entry sw_ty Span.dummy);
  match pats with
  | [] -> Error (Diagnostic.error ~code:"E0002" ~span:Span.dummy "empty pattern list in switch case")
  | p0 :: rest ->
    (match check_single_pattern hooks tmp_env ~sw_var ~sw_ty p0 with
     | Error e -> Error e
     | Ok (c0, b0) ->
       let rec go ac ab = function
         | [] -> Ok (ac, ab)
         | p :: ps ->
           (match check_single_pattern hooks tmp_env ~sw_var ~sw_ty p with
            | Error e -> Error e
            | Ok (c, b) ->
              let mb_res = match ab, b with
                | None, None -> Ok None
                | Some (n1, t1, sp1), Some (n2, t2, _) when n1 = n2 -> Ok (Some (n1, common_supertype t1 t2, sp1))
                | Some (n1, _, _), Some (n2, _, sp2) ->
                  Error (Diagnostic.error ~code:"E0160" ~span:sp2
                           (Printf.sprintf "inconsistent binding names in multi-pattern '|': '%s' vs '%s'" n1 n2))
                | Some (n1, _, sp1), None | None, Some (n1, _, sp1) ->
                  Error (Diagnostic.error ~code:"E0160" ~span:sp1
                           (Printf.sprintf "variable binding '%s' must be declared in every branch of multi-pattern '|'" n1))
              in
              (match mb_res with Error e -> Error e | Ok mb -> go (mk_cmp c.span Ast.BinOr ac c) mb ps))
       in
       go c0 b0 rest)

let make_arm_env env ~sw_var ~sw_ty bind_opt sp =
  let e = Hashtbl.copy env in
  Hashtbl.replace e sw_var (bind_entry sw_ty sp);
  Option.iter (fun (bn, bty, bsp) -> Hashtbl.replace e bn (bind_entry bty bsp)) bind_opt;
  e

let check_guard hooks arm_env guard_opt =
  match guard_opt with
  | None -> Ok None
  | Some g ->
    (match hooks.check_expr arm_env g with
     | Error e -> Error e
     | Ok tg ->
       if tg.ty <> Ty.Bool then
         Error (Diagnostic.error ~code:"E0161" ~span:tg.span
                  (Printf.sprintf "switch 'when' guard must evaluate to 'bool', found '%s'" (Ty.to_string tg.ty)))
       else Ok (Some tg))

let rec rename_ident_texpr from_n to_n (e : Typed_ast.expr) : Typed_ast.expr =
  let r = rename_ident_texpr from_n to_n in
  let desc = match e.desc with
    | Typed_ast.TExprIdent n when n = from_n -> Typed_ast.TExprIdent to_n
    | Typed_ast.TExprBinary (op, a, b) -> Typed_ast.TExprBinary (op, r a, r b)
    | Typed_ast.TExprUnary (op, a) -> Typed_ast.TExprUnary (op, r a)
    | Typed_ast.TExprChainCmp (a, o1, b, o2, c) -> Typed_ast.TExprChainCmp (r a, o1, r b, o2, r c)
    | Typed_ast.TExprTernary (c, t, f) -> Typed_ast.TExprTernary (r c, r t, r f)
    | Typed_ast.TExprField (b, fn, idx) -> Typed_ast.TExprField (r b, fn, idx)
    | Typed_ast.TExprIndex (a, i) -> Typed_ast.TExprIndex (r a, r i)
    | Typed_ast.TExprCall c -> Typed_ast.TExprCall { c with callee = r c.callee; args = List.map (fun (a : Typed_ast.typed_call_arg) -> { a with tca_expr = r a.tca_expr }) c.args }
    | Typed_ast.TExprInterp ps -> Typed_ast.TExprInterp (List.map (function Typed_ast.TInterpLit s -> Typed_ast.TInterpLit s | Typed_ast.TInterpExpr (x, f) -> Typed_ast.TInterpExpr (r x, f)) ps)
    | Typed_ast.TExprCoalesce (a, b) -> Typed_ast.TExprCoalesce (r a, r b)
    | Typed_ast.TExprNullField nf -> Typed_ast.TExprNullField { nf with tnf_recv = r nf.tnf_recv }
    | Typed_ast.TExprObjCall oc -> Typed_ast.TExprObjCall { oc with toc_recv = r oc.toc_recv; toc_arg = Option.map r oc.toc_arg }
    | d -> d
  in
  { e with desc }

let check_switch_stmt hooks env _scope_vars loop_stack next_loop_id span sw_expr sw_arms =
  match hooks.check_expr env sw_expr with
  | Error e -> Error [ e ]
  | Ok tscrut ->
    let sw_var = fresh_sw_var () in
    let sw_ty = tscrut.ty in
    let sw_decl : Typed_ast.stmt =
      { Typed_ast.desc = Typed_ast.TStmtVarDecl { name = sw_var; name_span = sw_expr.span; is_const = true; ty = sw_ty; init = tscrut; was_default_initialized = false }; span = sw_expr.span }
    in
    let errs = ref [] in
    let check_body b_env b_stmts b_span =
      let bvars = ref [] and ts = ref [] in
      List.iter (fun s -> match hooks.check_stmt b_env bvars loop_stack next_loop_id s with Ok t -> ts := t :: !ts | Error es -> errs := List.rev_append es !errs) b_stmts;
      { Typed_ast.desc = Typed_ast.TStmtBlock (List.rev !ts); span = b_span }
    in
    let rec build_chain = function
      | [] -> None
      | (arm : Ast.switch_arm) :: rest ->
        let else_b = build_chain rest in
        if arm.sa_is_default then
          Some (check_body (make_arm_env env ~sw_var ~sw_ty None arm.sa_span) arm.sa_body arm.sa_span)
        else match check_pattern_list hooks env ~sw_var ~sw_ty arm.sa_patterns with
          | Error e -> errs := e :: !errs; else_b
          | Ok (pcond, bind_opt) ->
            let arm_env = make_arm_env env ~sw_var ~sw_ty bind_opt arm.sa_span in
            (match check_guard hooks arm_env arm.sa_guard with
             | Error e -> errs := e :: !errs; else_b
             | Ok g_opt ->
               let is_pat_bind = List.exists (function Ast.PatBind _ -> true | _ -> false) arm.sa_patterns in
               let g_opt' = match g_opt, bind_opt with
                 | Some g, Some (bn, _, _) when is_pat_bind -> Some (rename_ident_texpr bn sw_var g)
                 | _ -> g_opt in
               let cond = match g_opt' with None -> pcond | Some g -> mk_cmp g.span Ast.BinAnd pcond g in
               let body_blk = check_body arm_env arm.sa_body arm.sa_span in
               let then_b = match body_blk.desc, bind_opt with
                 | Typed_ast.TStmtBlock ss, Some (bn, bty, bsp) when is_pat_bind ->
                   let bdecl : Typed_ast.stmt =
                     { Typed_ast.desc = Typed_ast.TStmtVarDecl { name = bn; name_span = bsp; is_const = true; ty = bty; init = { Typed_ast.desc = Typed_ast.TExprIdent sw_var; ty = sw_ty; span = bsp }; was_default_initialized = false }; span = bsp }
                   in
                   { body_blk with desc = Typed_ast.TStmtBlock (bdecl :: ss) }
                 | _ -> body_blk in
               Some { Typed_ast.desc = Typed_ast.TStmtIf { cond; then_branch = then_b; else_branch = else_b }; span = arm.sa_span })
    in
    let chain_opt = build_chain sw_arms in
    match List.rev !errs with
    | _ :: _ as es -> Error es
    | [] -> Ok { Typed_ast.desc = Typed_ast.TStmtBlock (match chain_opt with None -> [ sw_decl ] | Some c -> [ sw_decl; c ]); span }

let check_switch_expr hooks env span sw_expr sw_earms =
  if not (List.exists (fun a -> a.Ast.sea_is_default) sw_earms) then
    Error (Diagnostic.error ~code:"E0162" ~span
             ~hint:"add a 'default => ...' arm to make the switch expression exhaustive"
             "switch expression is not exhaustive (missing 'default' arm)")
  else match hooks.check_expr env sw_expr with
    | Error e -> Error e
    | Ok tscrut ->
      let sw_var = fresh_sw_var () and sw_ty = tscrut.ty in
      let rec type_arms acc_ty = function
        | [] -> Ok acc_ty
        | (arm : Ast.switch_earm) :: rest ->
          let step arm_env =
            match hooks.check_expr arm_env arm.sea_expr with
            | Error e -> Error e
            | Ok te ->
              (match match acc_ty with None -> Ok te.ty | Some p -> unify_arm_ty ~span:arm.sea_span p te.ty with
               | Error e -> Error e | Ok ut -> type_arms (Some ut) rest)
          in
          if arm.sea_is_default then step (make_arm_env env ~sw_var ~sw_ty None arm.sea_span)
          else match check_pattern_list hooks env ~sw_var ~sw_ty arm.sea_patterns with
            | Error e -> Error e
            | Ok (_, bind_opt) ->
              let arm_env = make_arm_env env ~sw_var ~sw_ty bind_opt arm.sea_span in
              (match check_guard hooks arm_env arm.sea_guard with Error e -> Error e | Ok _ -> step arm_env)
      in
      (match type_arms None sw_earms with
       | Error e -> Error e
       | Ok None -> Error (Diagnostic.error ~code:"E0162" ~span "switch expression has no arms")
       | Ok (Some res_ty) ->
         let rec to_ast (t : Ty.t) = match t with Ty.Nullable i -> Ast.TypeNullable (to_ast i, span) | _ -> Ast.TypeNamed (Ty.to_string t, span) in
         let lam_ret = if res_ty = Ty.Void then None else Some (to_ast res_ty) in
         let param = { Ast.param_name = sw_var; param_span = span; param_mode = Ast.ParamVal; param_type = to_ast sw_ty; param_variadic = false; param_default = None } in
         let lam_arms = List.map (fun (a : Ast.switch_earm) ->
           { Ast.sa_is_default = a.sea_is_default; sa_patterns = a.sea_patterns; sa_guard = a.sea_guard;
             sa_body = [ { Ast.desc = Ast.StmtReturn (Some a.sea_expr); span = a.sea_expr.span } ]; sa_span = a.sea_span }) sw_earms in
         let lam = { Ast.lam_is_act = false; lam_params = [ param ]; lam_ret;
                     lam_body = [ { Ast.desc = Ast.StmtSwitch { sw_expr = { Ast.desc = Ast.ExprIdent sw_var; span }; sw_arms = lam_arms }; span } ] } in
         let call_ast : Ast.expr = { Ast.desc = Ast.ExprCall ({ Ast.desc = Ast.ExprLambda lam; span }, [ { Ast.arg_name = None; arg_mode = Ast.ArgVal; arg_value = sw_expr; arg_spread = false } ]); span } in
         hooks.check_expr env call_ast)
