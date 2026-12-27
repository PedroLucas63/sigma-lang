open Sigma_common
open Sigma_sema
open Codegen_c_ctx

let emit_collection_literal hooks ~is_tuple (e_ty : Ty.t) (items : Typed_ast.collection_item list) : string =
  incr chain_counter;
  let id = !chain_counter in
  let pfx = if is_tuple then "_sgm_tup_" else "_sgm_arr_" in
  let obj_var = Printf.sprintf "%s%d" pfx id and idx_var = Printf.sprintf "_sgm_k_%d" id in
  let total_len =
    match is_tuple, e_ty with
    | true, Ty.Tuple tys -> List.length tys
    | false, Ty.Array (_, n) -> n
    | _ -> List.length items
  in
  let item_stmts =
    items
    |> List.map (function
         | Typed_ast.TItemExpr sub ->
           Printf.sprintf "%s->items[%s++] = %s;" obj_var idx_var
             (emit_box_val sub.ty (emit_copy_if_struct sub (hooks.emit_expr sub)))
         | Typed_ast.TItemSpread sub ->
           Printf.sprintf "sgm_obj_spread(%s, &%s, %s);" obj_var idx_var (hooks.emit_expr sub))
    |> String.concat " "
  in
  Printf.sprintf
    "__extension__ ({ sgm_obj_t *%s = sgm_obj_alloc(%s, INT64_C(%d)); int64_t %s = 0; (void)%s; %s %s; })"
    obj_var (if is_tuple then "true" else "false") total_len idx_var idx_var item_stmts obj_var

let emit_expr hooks (e : Typed_ast.expr) : string =
  match e.desc with
  | Typed_ast.TExprInt n ->
    if n = Int64.min_int then "(-9223372036854775807LL - 1LL)" else Printf.sprintf "INT64_C(%Ld)" n
  | Typed_ast.TExprFloat f -> Printf.sprintf "((float)%h)" f
  | Typed_ast.TExprDouble d -> if Float.is_nan d then "((double)NAN)" else if d = Float.infinity then "((double)INFINITY)" else if d = Float.neg_infinity then "((double)(-INFINITY))" else Printf.sprintf "((double)%h)" d
  | Typed_ast.TExprDecimal (m : Decimal.t) ->
    Printf.sprintf
      "((sgm_decimal_t){ %d, %d, (((sgm_u128)UINT64_C(0x%016Lx)) << 64) | ((sgm_u128)UINT64_C(0x%016Lx)) })"
      (if m.neg then 1 else 0) m.scale m.hi m.lo
  | Typed_ast.TExprBool b -> if b then "true" else "false"
  | Typed_ast.TExprChar c | Typed_ast.TExprString c -> escape_c_string c
  | Typed_ast.TExprNull -> "sgm_val_null()"
  | Typed_ast.TExprInterp parts ->
    let c_parts =
      List.map
        (function
          | Typed_ast.TInterpLit s -> escape_c_string s
          | Typed_ast.TInterpExpr (ie, None) -> emit_fmt_c_val ie.ty (hooks.emit_expr ie)
          | Typed_ast.TInterpExpr (ie, Some spec) -> emit_fmt_spec_c_val ie.ty (hooks.emit_expr ie) spec)
        parts
    in
    Printf.sprintf "sgm_concat(%d, (const char*[]){ %s })" (List.length c_parts) (String.concat ", " c_parts)
  | Typed_ast.TExprIntrinsic (kind, args) ->
    let emit_a () = match args with a :: _ -> hooks.emit_expr a.Typed_ast.tca_expr | _ -> "0" in
    let emit_try fn =
      match args with
      | [ a0; a1 ] ->
        let vname = match a1.Typed_ast.tca_expr.desc with Typed_ast.TExprIdent nm -> nm | _ -> "tmp" in
        Printf.sprintf "%s(%s, &(%s))" fn (hooks.emit_expr a0.Typed_ast.tca_expr) (ident_c_expr vname)
      | _ -> "false"
    in
    (match kind with
     | Typed_ast.IntrPrintString | Typed_ast.IntrPrintChar -> Printf.sprintf "sgm_print_str(%s)" (emit_a ())
     | Typed_ast.IntrPrintInt -> Printf.sprintf "sgm_print_i64(%s)" (emit_a ())
     | Typed_ast.IntrPrintFloat -> Printf.sprintf "sgm_print_f32(%s)" (emit_a ())
     | Typed_ast.IntrPrintDouble -> Printf.sprintf "sgm_print_f64(%s)" (emit_a ())
     | Typed_ast.IntrPrintDecimal -> Printf.sprintf "sgm_print_dec(%s)" (emit_a ())
     | Typed_ast.IntrPrintBool -> Printf.sprintf "sgm_print_bool(%s)" (emit_a ())
     | Typed_ast.IntrPrintNewline -> "sgm_print_newline()"
     | Typed_ast.IntrReadLine -> "sgm_read_line()"
     | Typed_ast.IntrReadBlock -> "sgm_read_block()"
     | Typed_ast.IntrParseInt -> Printf.sprintf "sgm_parse_prim(SGM_TAG_I64, %s).u.i64" (emit_a ())
     | Typed_ast.IntrParseFloat -> Printf.sprintf "sgm_parse_prim(SGM_TAG_F32, %s).u.f32" (emit_a ())
     | Typed_ast.IntrParseDouble -> Printf.sprintf "sgm_parse_prim(SGM_TAG_F64, %s).u.f64" (emit_a ())
     | Typed_ast.IntrParseDecimal -> Printf.sprintf "sgm_parse_prim(SGM_TAG_DEC, %s).u.dec" (emit_a ())
     | Typed_ast.IntrParseBool -> Printf.sprintf "sgm_parse_prim(SGM_TAG_BOOL, %s).u.b" (emit_a ())
     | Typed_ast.IntrParseChar -> Printf.sprintf "sgm_parse_prim(SGM_TAG_CHAR, %s).u.str" (emit_a ())
     | Typed_ast.IntrTryParseInt -> emit_try "sgm_try_parse_i64"
     | Typed_ast.IntrTryParseFloat -> emit_try "sgm_try_parse_f32"
     | Typed_ast.IntrTryParseDouble -> emit_try "sgm_try_parse_f64"
     | Typed_ast.IntrTryParseDecimal -> emit_try "sgm_try_parse_dec"
     | Typed_ast.IntrTryParseBool -> emit_try "sgm_try_parse_bool"
     | Typed_ast.IntrTryParseChar -> emit_try "sgm_try_parse_char"
     | Typed_ast.IntrPrintPack newline ->
       let stmts =
         List.mapi
           (fun i (a : Typed_ast.typed_call_arg) ->
             let sep = if i > 0 then "putchar(' '); " else "" in
             let ce = hooks.emit_expr a.tca_expr in
             let p_stmt =
               match a.tca_expr.ty with
               | Ty.Int -> Printf.sprintf "sgm_print_i64(%s);" ce
               | Ty.Float -> Printf.sprintf "sgm_print_f32(%s);" ce
               | Ty.Double -> Printf.sprintf "sgm_print_f64(%s);" ce
               | Ty.Decimal -> Printf.sprintf "sgm_print_dec(%s);" ce
               | Ty.Bool -> Printf.sprintf "sgm_print_bool(%s);" ce
               | Ty.Char | Ty.String -> Printf.sprintf "sgm_print_str(%s);" ce
               | Ty.Tuple _ | Ty.Array _ | Ty.DynArray _ | Ty.User _ | Ty.WildcardUser _ ->
                 Printf.sprintf "fputs(sgm_fmt_obj(%s), stdout);" ce
               | Ty.Fun _ -> Printf.sprintf "(void)(%s); fputs(\"<function>\", stdout);" ce
               | Ty.Object | Ty.Nullable _ -> Printf.sprintf "fputs(sgm_obj_to_str(%s), stdout);" ce
               | Ty.Null -> "fputs(\"null\", stdout);"
               | Ty.Void -> ""
             in
             sep ^ p_stmt)
           args
       in
       let nl = if newline then " sgm_print_newline();" else "" in
       Printf.sprintf "__extension__ ({ %s%s (void)0; })" (String.concat " " stmts) nl
     | Typed_ast.IntrInput { has_prompt; has_mask } ->
       let val_args, target_args =
         List.partition (fun (a : Typed_ast.typed_call_arg) -> a.tca_mode = Ty.ParamVal) args
       in
       let c_prompt =
         if has_prompt then hooks.emit_expr (List.hd val_args).tca_expr else "NULL"
       in
       let c_mask =
         if has_mask then
           let m_arg = if has_prompt then List.nth val_args 1 else List.hd val_args in
           hooks.emit_expr m_arg.tca_expr
         else "NULL"
       in
       let n = List.length target_args in
       let tags = String.concat ", " (List.map (fun (a : Typed_ast.typed_call_arg) -> c_tag_of_ty a.tca_expr.ty) target_args) in
       let assigns =
         List.mapi
           (fun i (a : Typed_ast.typed_call_arg) ->
             let rhs = Printf.sprintf "_sgm_iv[%d].u.%s" i (c_val_union_field a.tca_expr.ty) in
             match a.tca_expr.desc with
             | Typed_ast.TExprIdent nm -> Printf.sprintf "%s = %s;" (ident_c_expr nm) rhs
             | Typed_ast.TExprIndex (base, idx) ->
               Printf.sprintf "sgm_obj_slot(%s, %s)->u.%s = %s;"
                 (hooks.emit_expr base) (hooks.emit_expr idx) (c_val_union_field a.tca_expr.ty) rhs
             | Typed_ast.TExprField (base, _, fidx) ->
               Printf.sprintf "(%s)->items[%d].u.%s = %s;"
                 (hooks.emit_expr base) fidx (c_val_union_field a.tca_expr.ty) rhs
             | _ -> "")
           target_args
       in
       Printf.sprintf "__extension__ ({ sgm_val_t _sgm_iv[%d]; sgm_input_pack(%s, %s, %d, (const sgm_tag_t[]){ %s }, _sgm_iv); %s (void)0; })"
         n c_prompt c_mask n tags (String.concat " " assigns))
  | Typed_ast.TExprIdent name -> ident_c_expr name
  | Typed_ast.TExprTuple items -> emit_collection_literal hooks ~is_tuple:true e.ty items
  | Typed_ast.TExprArray items -> emit_collection_literal hooks ~is_tuple:false e.ty items
  | Typed_ast.TExprCall { callee; args; full } ->
    incr chain_counter;
    let id = !chain_counter in
    let fv = Printf.sprintf "_sgm_cf_%d" id and av = Printf.sprintf "_sgm_ca_%d" id in
    let n = List.length args in
    let sets =
      String.concat " "
        (List.mapi
           (fun j (a : Typed_ast.typed_call_arg) ->
             match a.tca_mode with
             | Ty.ParamRef | Ty.ParamOut ->
               let vname = match a.tca_expr.desc with Typed_ast.TExprIdent nm -> nm | _ -> "tmp" in
               Printf.sprintf "%s[%d] = sgm_val_ref(&(%s));" av j (ident_c_expr vname)
             | Ty.ParamVal ->
               let c_val =
                 if a.tca_is_this then hooks.emit_expr a.tca_expr
                 else emit_copy_if_struct a.tca_expr (hooks.emit_expr a.tca_expr)
               in
               Printf.sprintf "%s[%d] = %s;" av j (emit_box_val a.tca_expr.ty c_val))
           args)
    in
    let idxs =
      if n = 0 then "(const int64_t[]){ 0 }"
      else "(const int64_t[]){ "
           ^ String.concat ", " (List.map (fun a -> Printf.sprintf "INT64_C(%d)" a.Typed_ast.tca_idx) args)
           ^ " }"
    in
    let bound = Printf.sprintf "sgm_fn_bind(%s, INT64_C(%d), %s, %s)" fv n idxs av in
    let tail =
      if not full then bound
      else match e.ty with
        | Ty.Void -> Printf.sprintf "(void)sgm_fn_invoke_tmp(%s)" bound
        | Ty.Object | Ty.Nullable _ | Ty.Null -> Printf.sprintf "sgm_fn_invoke_tmp(%s)" bound
        | ty -> Printf.sprintf "sgm_fn_invoke_tmp(%s).u.%s" bound (c_val_union_field ty)
    in
    Printf.sprintf "__extension__ ({ sgm_fn_t *%s = %s; sgm_val_t %s[%d]; %s %s; })"
      fv (hooks.emit_expr callee) av (max n 1) sets tail
  | Typed_ast.TExprIndex (target, idx) ->
    Printf.sprintf "(sgm_obj_slot(%s, %s)->u.%s)"
      (hooks.emit_expr target) (hooks.emit_expr idx) (c_val_union_field e.ty)
  | Typed_ast.TExprField (target, _, idx) -> (match e.ty with Ty.Object | Ty.Nullable _ | Ty.Null -> Printf.sprintf "((%s)->items[%d])" (hooks.emit_expr target) idx | _ -> Printf.sprintf "((%s)->items[%d].u.%s)" (hooks.emit_expr target) idx (c_val_union_field e.ty))
  | Typed_ast.TExprIfaceGetProp { tig_recv; tig_prop; _ } ->
    Printf.sprintf "(_sgm_iface_get_prop(%s, %s).u.%s)"
      (hooks.emit_expr tig_recv) (escape_c_string tig_prop) (c_val_union_field e.ty)
  | Typed_ast.TExprIfaceCall { tic_recv; tic_method; tic_args; _ } ->
    incr chain_counter;
    let id = !chain_counter in
    let av = Printf.sprintf "_sgm_ia_%d" id in
    let n = List.length tic_args in
    let sets =
      String.concat " "
        (List.mapi
           (fun j (a : Typed_ast.typed_call_arg) ->
             match a.tca_mode with
             | Ty.ParamRef | Ty.ParamOut ->
               let vname = match a.tca_expr.desc with Typed_ast.TExprIdent nm -> nm | _ -> "tmp" in
               Printf.sprintf "%s[%d] = sgm_val_ref(&(%s));" av j (ident_c_expr vname)
             | Ty.ParamVal ->
               let c_val = emit_copy_if_struct a.tca_expr (hooks.emit_expr a.tca_expr) in
               Printf.sprintf "%s[%d] = %s;" av j (emit_box_val a.tca_expr.ty c_val))
           tic_args)
    in
    let call_s =
      Printf.sprintf "_sgm_iface_call(%s, %s, %d, %s)"
        (hooks.emit_expr tic_recv) (escape_c_string tic_method) n (if n = 0 then "NULL" else av)
    in
    let tail =
      match e.ty with
      | Ty.Void -> Printf.sprintf "(void)%s" call_s
      | ty -> Printf.sprintf "%s.u.%s" call_s (c_val_union_field ty)
    in
    if n = 0 then tail
    else Printf.sprintf "__extension__ ({ sgm_val_t %s[%d]; %s %s; })" av n sets tail
  | Typed_ast.TExprStructInit { tsi_name; tsi_kind; tsi_args } ->
    Codegen_c_user_types.emit_struct_init hooks tsi_name tsi_kind tsi_args
  | Typed_ast.TExprNewWithInits { nwi_ctor; nwi_inits } ->
    incr chain_counter;
    let obj_v = Printf.sprintf "_sgm_nwi_%d" !chain_counter in
    let sets =
      nwi_inits
      |> List.map (fun (idx, (ve : Typed_ast.expr)) ->
           let c_v = emit_copy_if_struct ve (hooks.emit_expr ve) in
           Printf.sprintf "%s->items[%d].u.%s = (%s);" obj_v idx (c_val_union_field ve.ty) c_v)
      |> String.concat " "
    in
    Printf.sprintf "__extension__ ({ sgm_obj_t *%s = (%s); (void)%s; %s %s; })"
      obj_v (hooks.emit_expr nwi_ctor) obj_v sets obj_v
  | Typed_ast.TExprIs { tis_expr; tis_target; tis_bind } ->
    incr chain_counter;
    let tmp = Printf.sprintf "_sgm_is_%d" !chain_counter in
    let ok_v = Printf.sprintf "_sgm_isok_%d" !chain_counter in
    if tis_expr.ty = Ty.Object || (match tis_expr.ty with Ty.Nullable _ | Ty.Null -> true | _ -> false) then
      let bind_s =
        match tis_bind with
        | Some vn ->
          (match Ty.of_string tis_target with
           | Some Ty.Object -> Printf.sprintf "if (%s) %s = %s; " ok_v (ident_c_expr vn) tmp
           | Some pty -> Printf.sprintf "if (%s) %s = %s.u.%s; " ok_v (ident_c_expr vn) tmp (c_val_union_field pty)
           | None -> Printf.sprintf "if (%s) %s = %s.u.obj; " ok_v (ident_c_expr vn) tmp)
        | None -> ""
      in
      Printf.sprintf "__extension__ ({ sgm_val_t %s = (%s); bool %s = sgm_is_type_val(%s, %s); %s%s; })"
        tmp (hooks.emit_expr tis_expr) ok_v tmp (escape_c_string tis_target) bind_s ok_v
    else
      let bind_s = match tis_bind with Some vn -> Printf.sprintf "if (%s) %s = %s; " ok_v (ident_c_expr vn) tmp | None -> "" in
      Printf.sprintf "__extension__ ({ sgm_obj_t *%s = (%s); bool %s = (%s && %s->type_name && _sgm_is_subtype(%s->type_name, %s)); %s%s; })"
        tmp (hooks.emit_expr tis_expr) ok_v tmp tmp tmp (escape_c_string tis_target) bind_s ok_v
  | Typed_ast.TExprCast { tcast_expr; tcast_target } ->
    if tcast_target = "object" then emit_box_val tcast_expr.ty (hooks.emit_expr tcast_expr)
    else if tcast_expr.ty = Ty.Object then
      let boxed = Printf.sprintf "sgm_cast_val(%s, %s)" (hooks.emit_expr tcast_expr) (escape_c_string tcast_target) in
      (match Ty.of_string tcast_target with
       | Some pty -> Printf.sprintf "%s.u.%s" boxed (c_val_union_field pty)
       | None -> Printf.sprintf "%s.u.obj" boxed)
    else
      Printf.sprintf "_sgm_cast_obj((%s), %s)" (hooks.emit_expr tcast_expr) (escape_c_string tcast_target)
  | Typed_ast.TExprObjCall { toc_kind; toc_recv; toc_arg } -> let rv = emit_box_val toc_recv.ty (hooks.emit_expr toc_recv) in (match toc_kind, toc_arg with `ToString, _ -> Printf.sprintf "sgm_obj_to_str(%s)" rv | `Hash, _ -> Printf.sprintf "sgm_obj_hash(%s)" rv | `Equals, Some a -> Printf.sprintf "sgm_obj_equals(%s, %s)" rv (emit_box_val a.ty (hooks.emit_expr a)) | `Equals, None -> "false")
  | Typed_ast.TExprCoalesce (lhs, rhs) -> incr chain_counter; let tv = Printf.sprintf "_sgm_co_%d" !chain_counter in let lc = emit_box_val lhs.ty (hooks.emit_expr lhs) in let rc = (match e.ty with Ty.Nullable _ | Ty.Null | Ty.Object -> emit_box_val rhs.ty (hooks.emit_expr rhs) | _ -> hooks.emit_expr rhs) in let unbox = (match e.ty with Ty.Nullable _ | Ty.Null | Ty.Object -> tv | t -> Printf.sprintf "%s.u.%s" tv (c_val_union_field t)) in Printf.sprintf "__extension__ ({ sgm_val_t %s = (%s); sgm_is_null(%s) ? (%s) : (%s); })" tv lc tv rc unbox
  | Typed_ast.TExprNullField { tnf_recv; tnf_idx; _ } -> incr chain_counter; let tv = Printf.sprintf "_sgm_nf_%d" !chain_counter in let rc = emit_box_val tnf_recv.ty (hooks.emit_expr tnf_recv) in Printf.sprintf "__extension__ ({ sgm_val_t %s = (%s); (sgm_is_null(%s) || !%s.u.obj) ? sgm_val_null() : %s.u.obj->items[%d]; })" tv rc tv tv tv tnf_idx
  | Typed_ast.TExprAs { tas_expr; tas_target } -> Printf.sprintf "sgm_as_val(%s, %s)" (emit_box_val tas_expr.ty (hooks.emit_expr tas_expr)) (escape_c_string tas_target)
  | Typed_ast.TExprUnary (unop, sub) -> Codegen_c_expr_ops.emit_unary hooks e unop sub
  | Typed_ast.TExprBinary (binop, lhs, rhs) -> Codegen_c_expr_ops.emit_binary hooks binop lhs rhs
  | Typed_ast.TExprChainCmp (e1, op1, e2, op2, e3) -> Codegen_c_expr_ops.emit_chain_cmp hooks e1 op1 e2 op2 e3
  | Typed_ast.TExprSeq (e1, e2) -> Printf.sprintf "(%s, %s)" (hooks.emit_expr e1) (hooks.emit_expr e2)
  | Typed_ast.TExprTernary (cond, t_e, f_e) ->
    let emit_branch (br : Typed_ast.expr) =
      let s = hooks.emit_expr br in
      match br.ty, e.ty with
      | _, Ty.Object -> Printf.sprintf "(%s)" (emit_box_val br.ty s)
      | Ty.Int, Ty.Decimal -> Printf.sprintf "sgm_dec_of_i64(%s)" s
      | (Ty.Int | Ty.Float), Ty.Double -> Printf.sprintf "((double)(%s))" s
      | Ty.Int, Ty.Float -> Printf.sprintf "((float)(%s))" s
      | _ -> Printf.sprintf "(%s)" s
    in
    Printf.sprintf "((%s) ? %s : %s)" (hooks.emit_expr cond) (emit_branch t_e) (emit_branch f_e)
  | Typed_ast.TExprAssign (lval, op, rhs) -> Codegen_c_expr_ops.emit_assign hooks e lval op rhs
  | Typed_ast.TExprIncDec (inc_op, lval) -> Codegen_c_expr_ops.emit_incdec hooks e inc_op lval
  | Typed_ast.TExprLambda fd ->
    let c_fn_name = get_fun_c_name fd in
    let n_caps = List.length fd.tf_captures in
    if n_caps = 0 then Printf.sprintf "sgm_fn_make(%s, INT64_C(%d), NULL)" c_fn_name (List.length fd.tf_params)
    else begin
      incr chain_counter;
      let env_var = Printf.sprintf "_sgm_env_%d" !chain_counter in
      let sets =
        fd.tf_captures
        |> List.mapi (fun j (cap_name, _) -> Printf.sprintf "%s[%d] = sgm_cell_%s;" env_var j cap_name)
        |> String.concat " "
      in
      Printf.sprintf
        "__extension__ ({ sgm_val_t **%s = (sgm_val_t**)malloc(%d * sizeof(sgm_val_t*)); %s sgm_fn_make(%s, INT64_C(%d), %s); })"
        env_var n_caps sets c_fn_name (List.length fd.tf_params) env_var
    end
