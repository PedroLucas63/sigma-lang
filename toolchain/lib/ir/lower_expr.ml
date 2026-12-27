open Sigma_sema
open Lower_ctx

let lower_expr hooks b (e : Typed_ast.expr) =
  match e.desc with
  | Typed_ast.TExprInt n -> ignore (emit b (Ir.OP_CONST_I64 n) e.span)
  | Typed_ast.TExprFloat f -> ignore (emit b (Ir.OP_CONST_F32 f) e.span)
  | Typed_ast.TExprDouble d -> ignore (emit b (Ir.OP_CONST_F64 d) e.span)
  | Typed_ast.TExprDecimal m -> ignore (emit b (Ir.OP_CONST_DEC m) e.span)
  | Typed_ast.TExprBool v -> ignore (emit b (Ir.OP_CONST_BOOL v) e.span)
  | Typed_ast.TExprChar c -> ignore (emit b (Ir.OP_CONST_CHAR c) e.span)
  | Typed_ast.TExprString s -> ignore (emit b (Ir.OP_CONST_STR s) e.span)
  | Typed_ast.TExprNull -> ignore (emit b Ir.OP_CONST_NULL e.span)
  | Typed_ast.TExprInterp parts ->
    List.iter
      (function
        | Typed_ast.TInterpLit s -> ignore (emit b (Ir.OP_CONST_STR s) e.span)
        | Typed_ast.TInterpExpr (ie, None) ->
          hooks.lower_expr b ie;
          ignore (emit b Ir.OP_TO_STR ie.span)
        | Typed_ast.TInterpExpr (ie, Some spec) ->
          hooks.lower_expr b ie;
          ignore (emit b (Ir.OP_FMT_SPEC spec) ie.span))
      parts;
    ignore (emit b (Ir.OP_CONCAT_STR (List.length parts)) e.span)
  | Typed_ast.TExprIntrinsic (Typed_ast.IntrPrintPack newline, args) ->
    List.iteri
      (fun i (a : Typed_ast.typed_call_arg) ->
        if i > 0 then ignore (emit b Ir.OP_PRINT_SPACE a.tca_expr.span);
        hooks.lower_expr b a.tca_expr;
        let op =
          match a.tca_expr.ty with
          | Ty.Int -> Ir.OP_PRINT_I64
          | Ty.Float -> Ir.OP_PRINT_F32
          | Ty.Double -> Ir.OP_PRINT_F64
          | Ty.Decimal -> Ir.OP_PRINT_DEC
          | Ty.Bool -> Ir.OP_PRINT_BOOL
          | Ty.Char -> Ir.OP_PRINT_CHAR
          | Ty.String -> Ir.OP_PRINT_STR
          | Ty.Tuple _ | Ty.Array _ | Ty.DynArray _ | Ty.User _ | Ty.WildcardUser _ | Ty.Fun _ | Ty.Object | Ty.Nullable _ | Ty.Null | Ty.Void ->
            Ir.OP_PRINT_OBJ
        in
        ignore (emit b op a.tca_expr.span))
      args;
    if newline then ignore (emit b Ir.OP_PRINT_NEWLINE e.span);
    ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
  | Typed_ast.TExprIntrinsic (Typed_ast.IntrInput { has_prompt; has_mask }, args) ->
    let val_args, target_args =
      List.partition (fun (a : Typed_ast.typed_call_arg) -> a.tca_mode = Ty.ParamVal) args
    in
    List.iter (fun (a : Typed_ast.typed_call_arg) -> hooks.lower_expr b a.tca_expr) val_args;
    List.iter
      (fun (a : Typed_ast.typed_call_arg) ->
        if a.tca_is_out_var then
          match a.tca_expr.desc with
          | Typed_ast.TExprIdent vname ->
            emit_default_value b a.tca_expr.span a.tca_expr.ty;
            ignore (emit b (def_global_opcode a.tca_expr.ty vname) a.tca_expr.span)
          | _ -> ())
      target_args;
    let target_tys = List.map (fun (a : Typed_ast.typed_call_arg) -> a.tca_expr.ty) target_args in
    ignore (emit b (Ir.OP_INPUT_PACK { ip_has_prompt = has_prompt; ip_has_mask = has_mask; ip_targets = target_tys }) e.span);
    List.iter
      (fun (a : Typed_ast.typed_call_arg) ->
        match a.tca_expr.desc with
        | Typed_ast.TExprIdent vname ->
          ignore (emit b (set_global_opcode a.tca_expr.ty vname) a.tca_expr.span)
        | Typed_ast.TExprIndex (arr_e, idx_e) ->
          let tid = fresh_temp b in
          ignore (emit b (Ir.OP_SET_TEMP tid) a.tca_expr.span);
          hooks.lower_expr b arr_e;
          hooks.lower_expr b idx_e;
          ignore (emit b (Ir.OP_GET_TEMP tid) a.tca_expr.span);
          ignore (emit b Ir.OP_INDEX_SET a.tca_expr.span);
          ignore (emit b Ir.OP_POP a.tca_expr.span)
        | Typed_ast.TExprField (obj_e, _, fidx) ->
          let tid = fresh_temp b in
          ignore (emit b (Ir.OP_SET_TEMP tid) a.tca_expr.span);
          hooks.lower_expr b obj_e;
          ignore (emit b (Ir.OP_GET_TEMP tid) a.tca_expr.span);
          ignore (emit b (Ir.OP_SET_FIELD fidx) a.tca_expr.span);
          ignore (emit b Ir.OP_POP a.tca_expr.span)
        | _ -> ())
      (List.rev target_args);
    ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
  | Typed_ast.TExprIntrinsic (kind, args) ->
    List.iter
      (fun (a : Typed_ast.typed_call_arg) ->
        if a.tca_is_out_var then begin
          match a.tca_expr.desc with
          | Typed_ast.TExprIdent vname ->
            emit_default_value b a.tca_expr.span a.tca_expr.ty;
            ignore (emit b (def_global_opcode a.tca_expr.ty vname) a.tca_expr.span)
          | _ -> ()
        end;
        match a.tca_mode with
        | Ty.ParamRef | Ty.ParamOut ->
          (match a.tca_expr.desc with
           | Typed_ast.TExprIdent vname -> ignore (emit b (Ir.OP_GET_REF vname) a.tca_expr.span)
           | _ -> hooks.lower_expr b a.tca_expr)
        | Ty.ParamVal -> hooks.lower_expr b a.tca_expr)
      args;
    (match kind with
     | Typed_ast.IntrPrintString ->
       ignore (emit b Ir.OP_PRINT_STR e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrPrintInt ->
       ignore (emit b Ir.OP_PRINT_I64 e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrPrintFloat ->
       ignore (emit b Ir.OP_PRINT_F32 e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrPrintDouble ->
       ignore (emit b Ir.OP_PRINT_F64 e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrPrintDecimal ->
       ignore (emit b Ir.OP_PRINT_DEC e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrPrintBool ->
       ignore (emit b Ir.OP_PRINT_BOOL e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrPrintChar ->
       ignore (emit b Ir.OP_PRINT_CHAR e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrPrintNewline ->
       ignore (emit b Ir.OP_PRINT_NEWLINE e.span);
       ignore (emit b (Ir.OP_CONST_I64 0L) e.span)
     | Typed_ast.IntrReadLine -> ignore (emit b Ir.OP_READ_LINE e.span)
     | Typed_ast.IntrReadBlock -> ignore (emit b Ir.OP_READ_BLOCK e.span)
     | Typed_ast.IntrParseInt -> ignore (emit b Ir.OP_PARSE_I64 e.span)
     | Typed_ast.IntrParseFloat -> ignore (emit b Ir.OP_PARSE_F32 e.span)
     | Typed_ast.IntrParseDouble -> ignore (emit b Ir.OP_PARSE_F64 e.span)
     | Typed_ast.IntrParseDecimal -> ignore (emit b Ir.OP_PARSE_DEC e.span)
     | Typed_ast.IntrParseBool -> ignore (emit b Ir.OP_PARSE_BOOL e.span)
     | Typed_ast.IntrParseChar -> ignore (emit b Ir.OP_PARSE_CHAR e.span)
     | Typed_ast.IntrTryParseInt -> ignore (emit b Ir.OP_TRY_PARSE_I64 e.span)
     | Typed_ast.IntrTryParseFloat -> ignore (emit b Ir.OP_TRY_PARSE_F32 e.span)
     | Typed_ast.IntrTryParseDouble -> ignore (emit b Ir.OP_TRY_PARSE_F64 e.span)
     | Typed_ast.IntrTryParseDecimal -> ignore (emit b Ir.OP_TRY_PARSE_DEC e.span)
     | Typed_ast.IntrTryParseBool -> ignore (emit b Ir.OP_TRY_PARSE_BOOL e.span)
     | Typed_ast.IntrTryParseChar -> ignore (emit b Ir.OP_TRY_PARSE_CHAR e.span)
     | Typed_ast.IntrPrintPack _ | Typed_ast.IntrInput _ -> ())
  | Typed_ast.TExprIdent name -> ignore (emit b (get_global_opcode e.ty name) e.span)
  | Typed_ast.TExprTuple items ->
    List.iter
      (function
        | Typed_ast.TItemExpr sub -> hooks.lower_expr b sub
        | Typed_ast.TItemSpread sub ->
          hooks.lower_expr b sub;
          ignore (emit b Ir.OP_SPREAD sub.span))
      items;
    let total_len =
      match e.ty with
      | Ty.Tuple tys -> List.length tys
      | _ -> List.length items
    in
    ignore (emit b (Ir.OP_MAKE_TUPLE total_len) e.span)
  | Typed_ast.TExprArray items ->
    List.iter
      (function
        | Typed_ast.TItemExpr sub -> hooks.lower_expr b sub
        | Typed_ast.TItemSpread sub ->
          hooks.lower_expr b sub;
          ignore (emit b Ir.OP_SPREAD sub.span))
      items;
    let total_len =
      match e.ty with
      | Ty.Array (_, n) -> n
      | _ -> List.length items
    in
    ignore (emit b (Ir.OP_MAKE_ARRAY total_len) e.span)
  | Typed_ast.TExprIndex (target, idx) ->
    hooks.lower_expr b target;
    hooks.lower_expr b idx;
    ignore (emit b Ir.OP_INDEX_GET e.span)
  | Typed_ast.TExprField (target, _, idx) ->
    hooks.lower_expr b target;
    ignore (emit b (Ir.OP_GET_FIELD idx) e.span)
  | Typed_ast.TExprIfaceGetProp { tig_recv; tig_prop; _ } ->
    hooks.lower_expr b tig_recv;
    ignore (emit b (Ir.OP_GET_IFACE_PROP tig_prop) e.span)
  | Typed_ast.TExprIfaceCall { tic_recv; tic_method; tic_args; _ } ->
    hooks.lower_expr b tic_recv;
    List.iter
      (fun (a : Typed_ast.typed_call_arg) ->
        if a.tca_is_out_var then begin
          match a.tca_expr.desc with
          | Typed_ast.TExprIdent vname ->
            emit_default_value b a.tca_expr.span a.tca_expr.ty;
            ignore (emit b (def_global_opcode a.tca_expr.ty vname) a.tca_expr.span)
          | _ -> ()
        end;
        match a.tca_mode with
        | Ty.ParamRef | Ty.ParamOut ->
          (match a.tca_expr.desc with
           | Typed_ast.TExprIdent vname -> ignore (emit b (Ir.OP_GET_REF vname) a.tca_expr.span)
           | _ -> hooks.lower_expr b a.tca_expr)
        | Ty.ParamVal ->
          hooks.lower_expr b a.tca_expr;
          Lower_user_types.emit_copy_if_struct b a.tca_expr)
      tic_args;
    ignore (emit b (Ir.OP_CALL_IFACE (tic_method, List.length tic_args)) e.span)
  | Typed_ast.TExprStructInit { tsi_name; tsi_kind; tsi_args } ->
    List.iter
      (fun arg ->
        hooks.lower_expr b arg;
        Lower_user_types.emit_copy_if_struct b arg)
      tsi_args;
    ignore
      (emit b
         (Ir.OP_NEW_USER { type_name = tsi_name; kind = tsi_kind; field_count = List.length tsi_args })
         e.span)
  | Typed_ast.TExprNewWithInits { nwi_ctor; nwi_inits } ->
    let tid = fresh_temp b in
    hooks.lower_expr b nwi_ctor;
    ignore (emit b (Ir.OP_SET_TEMP tid) e.span);
    List.iter
      (fun (fidx, ve) ->
        ignore (emit b (Ir.OP_GET_TEMP tid) e.span);
        hooks.lower_expr b ve;
        Lower_user_types.emit_copy_if_struct b ve;
        ignore (emit b (Ir.OP_SET_FIELD fidx) e.span);
        ignore (emit b Ir.OP_POP e.span))
      nwi_inits;
    ignore (emit b (Ir.OP_GET_TEMP tid) e.span)
  | Typed_ast.TExprCall { callee; args; _ } ->
    hooks.lower_expr b callee;
    List.iter
      (fun (a : Typed_ast.typed_call_arg) ->
        if a.tca_is_out_var then begin
          match a.tca_expr.desc with
          | Typed_ast.TExprIdent vname ->
            emit_default_value b a.tca_expr.span a.tca_expr.ty;
            ignore (emit b (def_global_opcode a.tca_expr.ty vname) a.tca_expr.span)
          | _ -> ()
        end;
        match a.tca_mode with
        | Ty.ParamRef | Ty.ParamOut ->
          (match a.tca_expr.desc with
           | Typed_ast.TExprIdent vname -> ignore (emit b (Ir.OP_GET_REF vname) a.tca_expr.span)
           | _ -> hooks.lower_expr b a.tca_expr)
        | Ty.ParamVal ->
          hooks.lower_expr b a.tca_expr;
          if not a.tca_is_this then Lower_user_types.emit_copy_if_struct b a.tca_expr)
      args;
    ignore (emit b (Ir.OP_CALL (List.map (fun a -> a.Typed_ast.tca_idx) args)) e.span)
  | Typed_ast.TExprUnary (unop, sub) -> Lower_expr_ops.lower_unary hooks b e unop sub
  | Typed_ast.TExprBinary (binop, lhs, rhs) -> Lower_expr_ops.lower_binary hooks b e binop lhs rhs
  | Typed_ast.TExprChainCmp (e1, op1, e2, op2, e3) ->
    Lower_expr_ops.lower_chain_cmp hooks b e e1 op1 e2 op2 e3
  | Typed_ast.TExprSeq (e1, e2) ->
    hooks.lower_expr b e1;
    if e1.ty <> Ty.Void then ignore (emit b Ir.OP_POP e1.span);
    hooks.lower_expr b e2
  | Typed_ast.TExprTernary (cond, t_e, f_e) ->
    hooks.lower_expr b cond;
    let j_false = emit b (Ir.OP_JUMP_IF_FALSE 0) e.span in
    hooks.lower_expr b t_e;
    emit_promote b t_e.ty e.ty t_e.span;
    let j_end = emit b (Ir.OP_JUMP 0) e.span in
    patch b j_false (Ir.OP_JUMP_IF_FALSE (cur_ip b));
    hooks.lower_expr b f_e;
    emit_promote b f_e.ty e.ty f_e.span;
    patch b j_end (Ir.OP_JUMP (cur_ip b))
  | Typed_ast.TExprAssign (lval, op, rhs) -> Lower_expr_ops.lower_assign hooks b e lval op rhs
  | Typed_ast.TExprIncDec (inc_op, lval) -> Lower_expr_ops.lower_incdec hooks b e inc_op lval
  | Typed_ast.TExprLambda fd ->
    let j_over = emit b (Ir.OP_JUMP 0) e.span in
    let entry = cur_ip b in
    List.iter (hooks.lower_stmt b []) fd.tf_body;
    ignore (emit b Ir.OP_RETURN_VOID e.span);
    patch b j_over (Ir.OP_JUMP (cur_ip b));
    ignore
      (emit b
         (Ir.OP_MAKE_FUN
            {
              entry;
              fname = fd.tf_name;
              params = List.map (fun (tp : Typed_ast.typed_param) -> tp.tp_name) fd.tf_params;
              captures = List.map fst fd.tf_captures;
            })
         e.span)
  | Typed_ast.TExprIs { tis_expr; tis_target; tis_bind } ->
    hooks.lower_expr b tis_expr;
    (match tis_bind with
     | Some vname ->
       ignore (emit b (Ir.OP_DEF_GLOBAL_OBJ vname) e.span);
       ignore (emit b (Ir.OP_GET_GLOBAL_OBJ vname) e.span)
     | None -> ());
    ignore (emit b (Ir.OP_IS_TYPE tis_target) e.span)
  | Typed_ast.TExprCast { tcast_expr; tcast_target } ->
    hooks.lower_expr b tcast_expr;
    ignore (emit b (Ir.OP_CAST_TYPE tcast_target) e.span)
  | Typed_ast.TExprObjCall { toc_kind; toc_recv; toc_arg } -> hooks.lower_expr b toc_recv; (match toc_kind, toc_arg with `ToString, _ -> ignore (emit b Ir.OP_OBJ_TO_STR e.span) | `Hash, _ -> ignore (emit b Ir.OP_OBJ_HASH e.span) | `Equals, Some a -> hooks.lower_expr b a; ignore (emit b Ir.OP_OBJ_EQUALS e.span) | `Equals, None -> ignore (emit b (Ir.OP_CONST_BOOL false) e.span))
  | Typed_ast.TExprCoalesce (lhs, rhs) ->
    let tid = fresh_temp b in hooks.lower_expr b lhs; ignore (emit b (Ir.OP_SET_TEMP tid) e.span); ignore (emit b (Ir.OP_GET_TEMP tid) e.span); ignore (emit b Ir.OP_IS_NULL e.span); let jn = emit b (Ir.OP_JUMP_IF_FALSE 0) e.span in hooks.lower_expr b rhs; let je = emit b (Ir.OP_JUMP 0) e.span in patch b jn (Ir.OP_JUMP_IF_FALSE (cur_ip b)); ignore (emit b (Ir.OP_GET_TEMP tid) e.span); patch b je (Ir.OP_JUMP (cur_ip b))
  | Typed_ast.TExprNullField { tnf_recv; tnf_idx; _ } ->
    let tid = fresh_temp b in hooks.lower_expr b tnf_recv; ignore (emit b (Ir.OP_SET_TEMP tid) e.span); ignore (emit b (Ir.OP_GET_TEMP tid) e.span); ignore (emit b Ir.OP_IS_NULL e.span); let jn = emit b (Ir.OP_JUMP_IF_FALSE 0) e.span in ignore (emit b Ir.OP_CONST_NULL e.span); let je = emit b (Ir.OP_JUMP 0) e.span in patch b jn (Ir.OP_JUMP_IF_FALSE (cur_ip b)); ignore (emit b (Ir.OP_GET_TEMP tid) e.span); ignore (emit b (Ir.OP_GET_FIELD tnf_idx) e.span); patch b je (Ir.OP_JUMP (cur_ip b))
  | Typed_ast.TExprAs { tas_expr; tas_target } -> hooks.lower_expr b tas_expr; ignore (emit b (Ir.OP_AS_TYPE tas_target) e.span)
