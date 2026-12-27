open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env
open Sema_ops

let check_binary_expr hooks (env : env) (e_span : Span.t) op lhs rhs : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env lhs with
  | Error err -> Error err
  | Ok tlhs ->
    (match hooks.check_expr env rhs with
     | Error err -> Error err
     | Ok trhs ->
       let check_array_repeat elem_ty n count_expr =
         match eval_const_int env count_expr with
         | None ->
           Error
             (Diagnostic.error
                ~hint:"array repetition requires a compile-time constant integer so the static array size is known"
                ~code:"E0104" ~span:count_expr.span
                "array repetition multiplier must be a compile-time integer constant")
         | Some k when k <= 0L ->
           Error
             (Diagnostic.error
                ~hint:"use a positive repetition count >= 1, e.g. 'arr * 3'"
                ~code:"E0108" ~span:count_expr.span
                (Printf.sprintf "array repetition factor must be positive (> 0), found %Ld" k))
         | Some k ->
           Ok
             {
               Typed_ast.desc = Typed_ast.TExprBinary (op, tlhs, trhs);
               ty = Ty.Array (elem_ty, n * Int64.to_int k);
               span = e_span;
             }
       in
       (match op, tlhs.ty, trhs.ty with
        | (Ast.BinEq | Ast.BinNe), (Ty.Nullable _ | Ty.Null), (Ty.Nullable _ | Ty.Null) -> Ok { Typed_ast.desc = Typed_ast.TExprBinary (op, tlhs, trhs); ty = Ty.Bool; span = e_span }
        | (Ast.BinEq | Ast.BinNe), Ty.Nullable inner, other when Ty.is_compatible ~expected:inner ~actual:other -> Ok { Typed_ast.desc = Typed_ast.TExprBinary (op, tlhs, trhs); ty = Ty.Bool; span = e_span }
        | (Ast.BinEq | Ast.BinNe), other, Ty.Nullable inner when Ty.is_compatible ~expected:inner ~actual:other -> Ok { Typed_ast.desc = Typed_ast.TExprBinary (op, tlhs, trhs); ty = Ty.Bool; span = e_span }
        | Ast.BinMul, Ty.Array (elem_ty, n), Ty.Int -> check_array_repeat elem_ty n trhs
       | Ast.BinMul, Ty.Int, Ty.Array (elem_ty, n) -> check_array_repeat elem_ty n tlhs
       | _ ->
         (match Sema_operator.resolve_binary_op ~span:e_span op tlhs trhs with
          | Some res -> res
          | None ->
         (match check_binary_type op tlhs.ty trhs.ty with
          | None ->
            let hint =
              if
                (tlhs.ty = Ty.Decimal && (trhs.ty = Ty.Float || trhs.ty = Ty.Double))
                || (trhs.ty = Ty.Decimal && (tlhs.ty = Ty.Float || tlhs.ty = Ty.Double))
              then
                "mixing binary floating-point ('float'/'double') with exact base-10 'decimal' is forbidden to prevent precision loss"
              else
                Printf.sprintf "operator '%s' is not defined for (%s, %s)"
                  (Ast.binop_to_string op) (Ty.to_string tlhs.ty) (Ty.to_string trhs.ty)
            in
            Error
              (Diagnostic.error ~hint ~code:"E0104" ~span:e_span
                 (Printf.sprintf "invalid binary operation: '%s' between '%s' and '%s'"
                    (Ast.binop_to_string op) (Ty.to_string tlhs.ty) (Ty.to_string trhs.ty)))
          | Some res_ty ->
            if (op = Ast.BinDiv || op = Ast.BinIntDiv || op = Ast.BinMod) && is_zero_literal trhs then
              Error
                (Diagnostic.error ~code:"E0105" ~span:e_span
                   (Printf.sprintf "division or modulo by zero in '%s' operation" (Ast.binop_to_string op)))
            else
              Ok { Typed_ast.desc = Typed_ast.TExprBinary (op, tlhs, trhs); ty = res_ty; span = e_span }))))

let check_chain_cmp hooks (env : env) (e_span : Span.t) e1 op1 e2 op2 e3
    : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env e1, hooks.check_expr env e2, hooks.check_expr env e3 with
  | Error err, _, _ | _, Error err, _ | _, _, Error err -> Error err
  | Ok te1, Ok te2, Ok te3 ->
    (match Sema_operator.resolve_chain_cmp ~span:e_span te1 op1 te2 op2 te3 with
     | Some res -> res
     | None ->
    (match check_binary_type op1 te1.ty te2.ty with
     | None ->
       Error
         (Diagnostic.error ~code:"E0104" ~span:(Span.merge te1.span te2.span)
            (Printf.sprintf "invalid relational operation: '%s' between '%s' and '%s'"
               (Ast.binop_to_string op1) (Ty.to_string te1.ty) (Ty.to_string te2.ty)))
     | Some _ ->
       (match check_binary_type op2 te2.ty te3.ty with
        | None ->
          Error
            (Diagnostic.error ~code:"E0104" ~span:(Span.merge te2.span te3.span)
               (Printf.sprintf "invalid relational operation: '%s' between '%s' and '%s'"
                  (Ast.binop_to_string op2) (Ty.to_string te2.ty) (Ty.to_string te3.ty)))
        | Some _ ->
          Ok { Typed_ast.desc = Typed_ast.TExprChainCmp (te1, op1, te2, op2, te3); ty = Ty.Bool; span = e_span })))

let unify_ternary_types (tty : Ty.t) (fty : Ty.t) : Ty.t option =
  if Ty.is_compatible ~expected:tty ~actual:fty then Some tty
  else if Ty.is_compatible ~expected:fty ~actual:tty then Some fty
  else
    match tty, fty with
    | (Ty.Decimal, Ty.Int) | (Ty.Int, Ty.Decimal) -> Some Ty.Decimal
    | (Ty.Decimal, (Ty.Float | Ty.Double)) | ((Ty.Float | Ty.Double), Ty.Decimal) -> None
    | (Ty.Int | Ty.Float | Ty.Double), (Ty.Int | Ty.Float | Ty.Double) ->
      if tty = Ty.Double || fty = Ty.Double then Some Ty.Double
      else if tty = Ty.Float || fty = Ty.Float then Some Ty.Float
      else Some Ty.Int
    | Ty.Void, _ | _, Ty.Void -> None
    | _ -> Some Ty.Object

let check_ternary_expr hooks (env : env) (e_span : Span.t) cond then_e else_e
    : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env cond with
  | Error err -> Error err
  | Ok tcond ->
    if tcond.ty <> Ty.Bool then Error (Diagnostic.error ~hint:"ternary condition must evaluate to 'bool'" ~code:"E0104" ~span:tcond.span (Printf.sprintf "ternary condition must have type 'bool', found '%s'" (Ty.to_string tcond.ty)))
    else
      match hooks.check_expr env then_e with
      | Error err -> Error err
      | Ok tthen ->
        if tthen.ty = Ty.Void then
          Error
            (Diagnostic.error
               ~hint:"a ternary branch must produce a value; use 'if / else' for 'act' calls"
               ~code:"E0113" ~span:tthen.span
               "ternary true-branch cannot have type 'void'")
        else
          match hooks.check_expr env else_e with
          | Error err -> Error err
          | Ok telse ->
            if telse.ty = Ty.Void then
              Error
                (Diagnostic.error
                   ~hint:"a ternary branch must produce a value; use 'if / else' for 'act' calls"
                   ~code:"E0113" ~span:telse.span
                   "ternary false-branch cannot have type 'void'")
            else
              match unify_ternary_types tthen.ty telse.ty with
              | Some res_ty ->
                Ok { Typed_ast.desc = Typed_ast.TExprTernary (tcond, tthen, telse); ty = res_ty; span = e_span }
              | None ->
                let hint =
                  if
                    (tthen.ty = Ty.Decimal && (telse.ty = Ty.Float || telse.ty = Ty.Double))
                    || (telse.ty = Ty.Decimal && (tthen.ty = Ty.Float || tthen.ty = Ty.Double))
                  then
                    "mixing binary floating-point ('float'/'double') with exact base-10 'decimal' is forbidden to prevent precision loss"
                  else
                    "both branches of a ternary expression must have compatible types"
                in
                Error
                  (Diagnostic.error ~hint ~code:"E0104" ~span:e_span
                     (Printf.sprintf "incompatible types in ternary branches: '%s' and '%s'"
                        (Ty.to_string tthen.ty) (Ty.to_string telse.ty)))

let check_assign_expr hooks (env : env) (e_span : Span.t) lval op rhs
    : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_lvalue env ~for_op:(Ast.assign_op_to_string op) lval with
  | Error err -> Error err
  | Ok (tlval, lval_ty, lval_label) ->
    (match hooks.check_expr env rhs with
     | Error err -> Error err
     | Ok trhs ->
       (match op with
        | Ast.AssignCoalesce -> (match lval_ty with Ty.Nullable inner when Ty.is_compatible ~expected:inner ~actual:trhs.ty || trhs.ty = Ty.Null || Ty.is_compatible ~expected:lval_ty ~actual:trhs.ty -> Ok { Typed_ast.desc = Typed_ast.TExprAssign (tlval, op, trhs); ty = lval_ty; span = e_span } | Ty.Nullable _ -> Error (Diagnostic.error ~code:"E0104" ~span:e_span (Printf.sprintf "cannot '??=' assign '%s' to '%s'" (Ty.to_string trhs.ty) (Ty.to_string lval_ty))) | _ -> Error (Diagnostic.error ~code:"E0157" ~span:e_span (Printf.sprintf "operator '??=' requires a nullable target (T?), found '%s'" (Ty.to_string lval_ty))))
        | _ -> match binop_of_assign_op op with
        | None ->
          (match Sema_operator.resolve_assign_user ~span:e_span tlval lval_ty op trhs with
           | Some res -> res
           | None ->
          if Ty.is_compatible ~expected:lval_ty ~actual:trhs.ty then begin
            (match tlval with
             | Typed_ast.TLValIdent target_name -> copy_var_call_meta env ~from_expr:rhs ~to_name:target_name
             | _ -> ());
            Ok
              (match tlval with
               | Typed_ast.TLValField (tbase, field, _) ->
                 (match Sema_prop_accessors.find_custom_prop_field tbase field with
                  | Some (_, f) when f.uf_custom_set <> None -> Sema_prop_accessors.make_prop_write e_span tbase f trhs
                  | _ -> { Typed_ast.desc = Typed_ast.TExprAssign (tlval, op, trhs); ty = lval_ty; span = e_span })
               | _ -> { Typed_ast.desc = Typed_ast.TExprAssign (tlval, op, trhs); ty = lval_ty; span = e_span })
          end else
            Error
              (Diagnostic.error
                 ~hint:
                   (Printf.sprintf "Sigma is strongly typed: cannot assign value of type '%s' to %s of type '%s'"
                      (Ty.to_string trhs.ty) lval_label (Ty.to_string lval_ty))
                 ~code:"E0104" ~span:e_span
                 (Printf.sprintf "type mismatch in assignment: %s has type '%s', found '%s'"
                    lval_label (Ty.to_string lval_ty) (Ty.to_string trhs.ty))))
        | Some _ ->
          let op_str = Ast.assign_op_to_string op in
          (match Sema_operator.resolve_assign_user ~span:e_span tlval lval_ty op trhs with
           | Some res -> res
           | None ->
          let binop = Option.get (binop_of_assign_op op) in
          let eval_res =
            match binop, lval_ty, trhs.ty with
            | Ast.BinMul, Ty.Array (elem_ty, n), Ty.Int ->
              (match eval_const_int env trhs with
               | Some k when k > 0L -> Some (Ty.Array (elem_ty, n * Int64.to_int k))
               | _ -> None)
            | _ -> check_binary_type binop lval_ty trhs.ty
          in
          (match eval_res with
           | None ->
             Error
               (Diagnostic.error
                  ~hint:(Printf.sprintf "compound operator '%s' is not defined for (%s, %s)"
                           op_str (Ty.to_string lval_ty) (Ty.to_string trhs.ty))
                  ~code:"E0104" ~span:e_span
                  (Printf.sprintf "invalid compound assignment: '%s' between '%s' and '%s'"
                     op_str (Ty.to_string lval_ty) (Ty.to_string trhs.ty)))
           | Some res_ty ->
             if not (Ty.equal res_ty lval_ty) then
               let hint =
                 if op = Ast.AssignDiv && lval_ty = Ty.Int then
                   "in Sigma, '/' returns 'float'; use '//=' for integer division assignment on 'int'"
                 else
                   Printf.sprintf "operation produces '%s', which cannot be stored back into %s of type '%s'"
                     (Ty.to_string res_ty) lval_label (Ty.to_string lval_ty)
               in
               Error
                 (Diagnostic.error ~hint ~code:"E0104" ~span:e_span
                    (Printf.sprintf
                       "type mismatch in compound assignment '%s': result type '%s' does not match %s of type '%s'"
                       op_str (Ty.to_string res_ty) lval_label (Ty.to_string lval_ty)))
             else if (binop = Ast.BinDiv || binop = Ast.BinIntDiv || binop = Ast.BinMod) && is_zero_literal trhs then
               Error
                 (Diagnostic.error ~code:"E0105" ~span:e_span
                    (Printf.sprintf "division or modulo by zero in '%s' operation" op_str))
             else
               Ok
                 (match tlval with
                  | Typed_ast.TLValField (tbase, field, _) ->
                    (match Sema_prop_accessors.find_custom_prop_field tbase field with
                     | Some (_, f) ->
                       let read_e = Sema_prop_accessors.make_prop_read e_span tbase f in
                       let new_val = { Typed_ast.desc = Typed_ast.TExprBinary (binop, read_e, trhs); ty = lval_ty; span = e_span } in
                       Sema_prop_accessors.make_prop_write e_span tbase f new_val
                     | None -> { Typed_ast.desc = Typed_ast.TExprAssign (tlval, op, trhs); ty = lval_ty; span = e_span })
                  | _ -> { Typed_ast.desc = Typed_ast.TExprAssign (tlval, op, trhs); ty = lval_ty; span = e_span })))))

let check_incdec_expr hooks (env : env) (e_span : Span.t) inc_op lval
    : (Typed_ast.expr, Diagnostic.t) result =
  let op_str = Ast.incdec_op_to_string inc_op in
  match hooks.check_lvalue env ~for_op:op_str lval with
  | Error err -> Error err
  | Ok (tlval, lval_ty, lval_label) ->
    (match lval_ty with
     | Ty.Int | Ty.Float | Ty.Double | Ty.Decimal | Ty.Char ->
       Ok
         (match tlval with
          | Typed_ast.TLValField (tbase, field, _) ->
            (match Sema_prop_accessors.find_custom_prop_field tbase field with
             | Some (_, f) ->
               let delta =
                 match lval_ty with
                 | Ty.Float -> { Typed_ast.desc = Typed_ast.TExprFloat 1.0; ty = Ty.Float; span = e_span }
                 | Ty.Double -> { Typed_ast.desc = Typed_ast.TExprDouble 1.0; ty = Ty.Double; span = e_span }
                 | Ty.Decimal -> { Typed_ast.desc = Typed_ast.TExprDecimal (Decimal.of_int64 1L); ty = Ty.Decimal; span = e_span }
                 | _ -> { Typed_ast.desc = Typed_ast.TExprInt 1L; ty = Ty.Int; span = e_span }
               in
               let bin = match inc_op with Ast.PreInc | Ast.PostInc -> Ast.BinAdd | Ast.PreDec | Ast.PostDec -> Ast.BinSub in
               let read_e = Sema_prop_accessors.make_prop_read e_span tbase f in
               let new_val = { Typed_ast.desc = Typed_ast.TExprBinary (bin, read_e, delta); ty = lval_ty; span = e_span } in
               let write_e = Sema_prop_accessors.make_prop_write e_span tbase f new_val in
               (match inc_op with
                | Ast.PreInc | Ast.PreDec -> write_e
                | Ast.PostInc | Ast.PostDec ->
                  let id = !next_lambda_id in
                  incr next_lambda_id;
                  let lam_ty = Ty.Fun ([ { Ty.pty = lval_ty; pmode = Ty.ParamVal }; { Ty.pty = lval_ty; pmode = Ty.ParamVal } ], lval_ty) in
                  let lam_fd : Typed_ast.fun_decl =
                    { tf_name = Printf.sprintf "__post_prop_%d" id; tf_name_span = e_span;
                      tf_params = [ { tp_name = "_old"; tp_ty = lval_ty; tp_mode = Ty.ParamVal };
                                    { tp_name = "_new"; tp_ty = lval_ty; tp_mode = Ty.ParamVal } ];
                      tf_ret = lval_ty; tf_captures = [];
                      tf_body = [ { Typed_ast.desc = Typed_ast.TStmtReturn (Some { Typed_ast.desc = Typed_ast.TExprIdent "_old"; ty = lval_ty; span = e_span }); span = e_span } ] }
                  in
                  let lam_e = { Typed_ast.desc = Typed_ast.TExprLambda lam_fd; ty = lam_ty; span = e_span } in
                  { Typed_ast.desc = Typed_ast.TExprCall
                      { callee = lam_e;
                        args = [ { tca_idx = 0; tca_mode = Ty.ParamVal; tca_is_out_var = false; tca_is_this = false; tca_expr = read_e };
                                 { tca_idx = 1; tca_mode = Ty.ParamVal; tca_is_out_var = false; tca_is_this = false; tca_expr = write_e } ];
                        full = true };
                    ty = lval_ty; span = e_span })
             | None -> { Typed_ast.desc = Typed_ast.TExprIncDec (inc_op, tlval); ty = lval_ty; span = e_span })
          | _ -> { Typed_ast.desc = Typed_ast.TExprIncDec (inc_op, tlval); ty = lval_ty; span = e_span })
     | Ty.Bool | Ty.String | Ty.Tuple _ | Ty.Array _ | Ty.DynArray _ | Ty.WildcardUser _ | Ty.Fun _ | Ty.Object | Ty.Nullable _ | Ty.Null | Ty.Void ->
       Error
         (Diagnostic.error
            ~hint:"'++' and '--' are supported on numeric types ('int', 'float', 'double', 'decimal') and 'char'"
            ~code:"E0104" ~span:e_span
            (Printf.sprintf "invalid operator '%s' for %s of type '%s'"
               op_str lval_label (Ty.to_string lval_ty)))
     | Ty.User _ ->
       (match Sema_operator.resolve_incdec_user ~span:e_span inc_op tlval lval_ty with
        | Some res -> res
        | None ->
          Error (Diagnostic.error ~code:"E0104" ~span:e_span
                   (Printf.sprintf "invalid operator '%s' for %s of type '%s'" op_str lval_label (Ty.to_string lval_ty)))))
