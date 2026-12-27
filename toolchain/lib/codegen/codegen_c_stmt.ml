open Sigma_common
open Sigma_syntax
open Sigma_sema
open Codegen_c_ctx

let emit_bound_var buf indent ~is_const (ty : Ty.t) name c_init_val c_init_boxed =
  if Hashtbl.mem current_boxed name then begin
    Buffer.add_string buf (Printf.sprintf "%ssgm_val_t *sgm_cell_%s = sgm_cell_make(%s);\n" indent name c_init_boxed);
    Hashtbl.replace current_cells name (Printf.sprintf "(sgm_cell_%s->u.%s)" name (c_val_union_field ty))
  end else begin
    let c_type, const_q = c_decl_type_and_qual ~is_const ty in
    Buffer.add_string buf (Printf.sprintf "%s%s%s %s = %s;\n" indent const_q c_type (mangle_ident name) c_init_val)
  end

let emit_stmt hooks (buf : Buffer.t) (indent : string) (s : Typed_ast.stmt) : unit =
  match s.desc with
  | Typed_ast.TStmtVarDecl v ->
    let c_raw = emit_copy_if_struct v.init (hooks.emit_expr v.init) in
    let boxed = Hashtbl.mem current_boxed v.name in
    let c_e =
      match v.ty with
      | Ty.Object | Ty.Nullable _ when v.init.ty <> v.ty -> emit_box_val v.init.ty c_raw
      | _ when boxed -> c_raw
      | _ -> Codegen_c_escape.wrap_retain v.ty v.init c_raw
    in
    emit_bound_var buf indent ~is_const:v.is_const v.ty v.name c_e (emit_box_val v.ty c_e);
    if not boxed then Codegen_c_escape.register_local v.name v.ty
  | Typed_ast.TStmtDestruct d ->
    incr chain_counter;
    let tmp_obj = Printf.sprintf "_sgm_destr_%d" !chain_counter in
    let pat_len = List.length d.bindings in
    Buffer.add_string buf (Printf.sprintf "%ssgm_obj_t *%s = %s;\n%s(void)%s;\n" indent tmp_obj (hooks.emit_expr d.init) indent tmp_obj);
    List.iteri
      (fun i (bind : Typed_ast.destruct_binding) ->
        Option.iter
          (fun name ->
            let raw, boxed =
              Codegen_c_user_types.destruct_slot_c ~tmp_obj ~rhs_ty:d.ty ~pat_len ~elem_ty:bind.ty i
            in
            emit_bound_var buf indent ~is_const:d.is_const bind.ty name raw boxed)
          bind.name)
      d.bindings
  | Typed_ast.TStmtBlock stmts ->
    Buffer.add_string buf (indent ^ "{\n");
    Codegen_c_escape.push_scope ();
    List.iter (hooks.emit_stmt buf (indent ^ "  ")) stmts;
    Codegen_c_escape.emit_pop_scope buf (indent ^ "  ");
    Buffer.add_string buf (indent ^ "}\n")
  | Typed_ast.TStmtIf { cond; then_branch; else_branch } ->
    let rec collect_is_binds (e : Typed_ast.expr) =
      match e.desc with
      | Typed_ast.TExprIs { tis_target; tis_bind = Some vn; _ } ->
        let ty = Option.value ~default:(Ty.User (Ty.KindClass, tis_target)) (Ty.of_string tis_target) in
        [ (vn, ty) ]
      | Typed_ast.TExprBinary ((Ast.BinAnd | Ast.BinOr), l, r) -> collect_is_binds l @ collect_is_binds r
      | _ -> []
    in
    let seen_binds = Hashtbl.create 4 in
    List.iter
      (fun (vn, ty) ->
        if not (Hashtbl.mem seen_binds vn) then begin
          Hashtbl.add seen_binds vn ();
          Buffer.add_string buf
            (Printf.sprintf "%s%s %s = %s;\n" indent (c_type_of_ty ty) (mangle_ident vn) (emit_default_c_val ty))
        end)
      (collect_is_binds cond);
    let rec extract_null_narrow (e : Typed_ast.expr) : (string * Ty.t) list * (string * Ty.t) list =
      let single op (a : Typed_ast.expr) (b : Typed_ast.expr) =
        let vo =
          match a.desc, b.desc with
          | Typed_ast.TExprIdent n, Typed_ast.TExprNull -> (match a.ty with Ty.Nullable inner -> Some (n, inner) | _ -> None)
          | Typed_ast.TExprNull, Typed_ast.TExprIdent n -> (match b.ty with Ty.Nullable inner -> Some (n, inner) | _ -> None)
          | _ -> None
        in
        match vo with
        | Some pair -> if op = Ast.BinNe then ([ pair ], []) else ([], [ pair ])
        | None -> ([], [])
      in
      match e.desc with
      | Typed_ast.TExprBinary (Ast.BinNe, a, b) -> single Ast.BinNe a b
      | Typed_ast.TExprBinary (Ast.BinEq, a, b) -> single Ast.BinEq a b
      | Typed_ast.TExprBinary (Ast.BinAnd, l, r) -> let tl, _ = extract_null_narrow l in let tr, _ = extract_null_narrow r in (tl @ tr, [])
      | _ -> ([], [])
    in
    let with_narrowed narrows f =
      let saved = List.map (fun (n, _) -> (n, Hashtbl.find_opt current_cells n)) narrows in
      List.iter (fun (n, ty) ->
        let base = ident_c_expr n in
        if ty <> Ty.Object && not (String.starts_with ~prefix:"_sgm_sw_" n) then
          Hashtbl.replace current_cells n (Printf.sprintf "(%s.u.%s)" base (c_val_union_field ty))) narrows;
      f ();
      List.iter (fun (n, old) -> match old with Some v -> Hashtbl.replace current_cells n v | None -> Hashtbl.remove current_cells n) saved
    in
    let tn, en = extract_null_narrow cond in
    Buffer.add_string buf (Printf.sprintf "%sif (%s) {\n" indent (hooks.emit_expr cond));
    with_narrowed tn (fun () -> hooks.emit_stmt buf (indent ^ "  ") then_branch);
    (match else_branch with
     | None -> Buffer.add_string buf (indent ^ "}\n")
     | Some eb ->
       Buffer.add_string buf (indent ^ "} else {\n");
       with_narrowed en (fun () -> hooks.emit_stmt buf (indent ^ "  ") eb);
       Buffer.add_string buf (indent ^ "}\n"))
  | Typed_ast.TStmtWhile { loop_id; cond; body; _ } ->
    Buffer.add_string buf (Printf.sprintf "%swhile (%s) {\n" indent (hooks.emit_expr cond));
    Codegen_c_escape.push_scope ~loop_id ();
    hooks.emit_stmt buf (indent ^ "  ") body;
    Codegen_c_escape.emit_pop_scope buf (indent ^ "  ");
    Buffer.add_string buf
      (Printf.sprintf "%s  _sgm_cnt_%d: __attribute__((unused));\n%s}\n%s_sgm_brk_%d: __attribute__((unused));\n"
         indent loop_id indent indent loop_id)
  | Typed_ast.TStmtFor { loop_id; init; cond; step; body; _ } ->
    let inner_indent = indent ^ "  " in
    Buffer.add_string buf (indent ^ "{\n");
    Codegen_c_escape.push_scope ~loop_id ();
    (match init with
     | Typed_ast.TForInitVarDecl v ->
       hooks.emit_stmt buf inner_indent { Typed_ast.desc = Typed_ast.TStmtVarDecl v; span = s.span }
     | Typed_ast.TForInitDestruct d ->
       hooks.emit_stmt buf inner_indent { Typed_ast.desc = Typed_ast.TStmtDestruct d; span = s.span }
     | Typed_ast.TForInitExpr e ->
       Buffer.add_string buf (Printf.sprintf "%s(void)(%s);\n" inner_indent (hooks.emit_expr e)));
    Buffer.add_string buf (Printf.sprintf "%swhile (%s) {\n%s  {\n" inner_indent (hooks.emit_expr cond) inner_indent);
    hooks.emit_stmt buf (inner_indent ^ "    ") body;
    Buffer.add_string buf
      (Printf.sprintf
         "%s  }\n%s  _sgm_cnt_%d: __attribute__((unused));\n%s  (void)(%s);\n%s}\n%s_sgm_brk_%d: __attribute__((unused));\n"
         inner_indent inner_indent loop_id inner_indent (hooks.emit_expr step) inner_indent inner_indent loop_id);
    Codegen_c_escape.emit_pop_scope buf inner_indent;
    Buffer.add_string buf (indent ^ "}\n")
  | Typed_ast.TStmtForeach { loop_id; head; collection; len; body; _ } ->
    let inner_indent = indent ^ "  " in
    let body_indent = inner_indent ^ "  " in
    let coll_var = Printf.sprintf "_sgm_fcoll_%d" loop_id and idx_var = Printf.sprintf "_sgm_fidx_%d" loop_id in
    let bound_expr =
      match len with
      | Some n -> Printf.sprintf "INT64_C(%d)" n
      | None -> Printf.sprintf "%s->len" coll_var
    in
    Buffer.add_string buf
      (Printf.sprintf "%s{\n%ssgm_obj_t *%s = %s;\n%s(void)%s;\n%sfor (int64_t %s = 0; %s < %s; %s++) {\n"
         indent inner_indent coll_var (hooks.emit_expr collection) inner_indent coll_var inner_indent idx_var idx_var bound_expr idx_var);
    Codegen_c_escape.push_scope ~loop_id ();
    (match head with
     | Typed_ast.TForeachVar { name = None; _ } -> ()
     | Typed_ast.TForeachVar { name = Some name; is_const; ty; _ } ->
       let slot_expr = Printf.sprintf "sgm_obj_slot(%s, %s)" coll_var idx_var in
       emit_bound_var buf body_indent ~is_const ty name
         (Printf.sprintf "%s->u.%s" slot_expr (c_val_union_field ty)) ("*" ^ slot_expr)
     | Typed_ast.TForeachDestruct { bindings; is_const; _ } ->
       let elem_var = Printf.sprintf "_sgm_felem_%d" loop_id in
       Buffer.add_string buf
         (Printf.sprintf "%ssgm_obj_t *%s = sgm_obj_slot(%s, %s)->u.obj;\n%s(void)%s;\n"
            body_indent elem_var coll_var idx_var body_indent elem_var);
       List.iteri
         (fun i (bind : Typed_ast.destruct_binding) ->
           Option.iter
             (fun name ->
               let slot_expr = Printf.sprintf "sgm_obj_slot(%s, INT64_C(%d))" elem_var i in
               emit_bound_var buf body_indent ~is_const bind.ty name
                 (Printf.sprintf "%s->u.%s" slot_expr (c_val_union_field bind.ty)) ("*" ^ slot_expr))
             bind.name)
         bindings);
    Buffer.add_string buf (body_indent ^ "{\n");
    hooks.emit_stmt buf (body_indent ^ "  ") body;
    Buffer.add_string buf (Printf.sprintf "%s}\n%s_sgm_cnt_%d: __attribute__((unused));\n%s}\n%s_sgm_brk_%d: __attribute__((unused));\n"
         body_indent body_indent loop_id inner_indent inner_indent loop_id);
    Codegen_c_escape.emit_pop_scope buf inner_indent;
    Buffer.add_string buf (indent ^ "}\n")
  | Typed_ast.TStmtBreak { target_loop_id; _ } ->
    Codegen_c_escape.emit_release_to_loop buf indent target_loop_id;
    Buffer.add_string buf (Printf.sprintf "%sgoto _sgm_brk_%d;\n" indent target_loop_id)
  | Typed_ast.TStmtContinue { target_loop_id; _ } ->
    Codegen_c_escape.emit_release_to_loop buf indent target_loop_id;
    Buffer.add_string buf (Printf.sprintf "%sgoto _sgm_cnt_%d;\n" indent target_loop_id)
  | Typed_ast.TStmtAssert { actual; expected; message } ->
    incr chain_counter;
    let id = !chain_counter in
    let va = Printf.sprintf "sgm_act_%d" id and ve = Printf.sprintf "sgm_exp_%d" id and vm = Printf.sprintf "sgm_msg_%d" id in
    let c_msg = match message with Some m -> hooks.emit_expr m | None -> "\"\"" in
    Buffer.add_string buf
      (Printf.sprintf
         "%s{\n%s  %s %s = %s;\n%s  %s %s = %s;\n%s  const char* %s = %s;\n%s  if (%s) {\n%s    sgm_test_passed++;\n%s  } else {\n%s    sgm_test_failed++;\n%s    fprintf(stderr, \"assertion failed at %%s%%s%%s%%s: expected %%s, got %%s\\n\", %s, (%s[0] ? \" (\" : \"\"), %s, (%s[0] ? \")\" : \"\"), %s, %s);\n%s    if (!sgm_test_mode) exit(1);\n%s  }\n%s}\n"
         indent indent (c_type_of_ty actual.ty) va (hooks.emit_expr actual)
         indent (c_type_of_ty expected.ty) ve (hooks.emit_expr expected) indent vm c_msg
         indent (emit_cmp_raw Ast.BinEq actual.ty expected.ty va ve) indent indent indent
         indent (escape_c_string (Span.to_string s.span)) vm vm vm (emit_fmt_c_val expected.ty ve) (emit_fmt_c_val actual.ty va)
         indent indent indent)
  | Typed_ast.TStmtAssertError { expected_code; actual_codes; passed; message } ->
    incr chain_counter;
    let vm = Printf.sprintf "sgm_msg_%d" !chain_counter in
    let c_msg = match message with Some m -> hooks.emit_expr m | None -> "\"\"" in
    let exp_str = escape_c_string expected_code in
    let act_str = escape_c_string (if actual_codes = [] then "no error" else String.concat ", " actual_codes) in
    if passed then Buffer.add_string buf (Printf.sprintf "%s{ (void)(%s); sgm_test_passed++; }\n" indent c_msg)
    else
      Buffer.add_string buf
        (Printf.sprintf
           "%s{\n%s  const char* %s = %s;\n%s  sgm_test_failed++;\n%s  fprintf(stderr, \"assert_error failed at %%s%%s%%s%%s: expected '%%s', got %%s\\n\", %s, (%s[0] ? \" (\" : \"\"), %s, (%s[0] ? \")\" : \"\"), %s, %s);\n%s  if (!sgm_test_mode) exit(1);\n%s}\n"
           indent indent vm c_msg indent indent (escape_c_string (Span.to_string s.span)) vm vm vm exp_str act_str indent indent)
  | Typed_ast.TStmtReturn None ->
    Codegen_c_escape.emit_release_all_scopes buf indent;
    Buffer.add_string buf (Printf.sprintf "%sreturn sgm_val_i64(0);\n" indent)
  | Typed_ast.TStmtReturn (Some e) ->
    let c_raw = emit_copy_if_struct e (hooks.emit_expr e) in
    (match e.desc, Codegen_c_escape.owned_kind_of_ty e.ty with
     | Typed_ast.TExprIdent x, Some _ when Codegen_c_escape.is_tracked_local x ->
       (* Move elision: return local x directly without redundant retain/release *)
       incr chain_counter;
       let ret_v = Printf.sprintf "_sgm_ret_%d" !chain_counter in
       Buffer.add_string buf (Printf.sprintf "%s%s %s = %s;\n" indent (c_type_of_ty e.ty) ret_v c_raw);
       Codegen_c_escape.emit_release_all_scopes ~skip:[ x ] buf indent;
       Buffer.add_string buf (Printf.sprintf "%sreturn %s;\n" indent (emit_box_val e.ty ret_v))
     | _, Some _ ->
       incr chain_counter;
       let ret_v = Printf.sprintf "_sgm_ret_%d" !chain_counter in
       let c_e = Codegen_c_escape.wrap_retain e.ty e c_raw in
       let skip = Codegen_c_escape.collect_returned_idents e in
       Buffer.add_string buf (Printf.sprintf "%s%s %s = %s;\n" indent (c_type_of_ty e.ty) ret_v c_e);
       Codegen_c_escape.emit_release_all_scopes ~skip buf indent;
       Buffer.add_string buf (Printf.sprintf "%sreturn %s;\n" indent (emit_box_val e.ty ret_v))
     | _, None ->
       incr chain_counter;
       let rv = Printf.sprintf "_sgm_rv_%d" !chain_counter in
       Buffer.add_string buf (Printf.sprintf "%s%s %s = %s;\n" indent (c_type_of_ty e.ty) rv c_raw);
       Codegen_c_escape.emit_release_all_scopes buf indent;
       Buffer.add_string buf (Printf.sprintf "%sreturn %s;\n" indent (emit_box_val e.ty rv)))
  | Typed_ast.TStmtTypeDecl tud ->
    List.iter
      (fun fd -> hooks.emit_stmt buf indent { Typed_ast.desc = Typed_ast.TStmtFunDecl fd; span = s.span })
      tud.tud_methods
  | Typed_ast.TStmtMultiAssign { tma_targets; tma_rhs } ->
    Codegen_c_user_types.emit_multi_assign hooks buf indent tma_targets tma_rhs
  | Typed_ast.TStmtFunDecl fd ->
    let c_fn_name = get_fun_c_name fd in
    let n_caps = List.length fd.tf_captures in
    if n_caps = 0 then
      Buffer.add_string buf
        (Printf.sprintf "%ssgm_fn_t *%s = sgm_fn_make(%s, INT64_C(%d), NULL);\n"
           indent (mangle_ident fd.tf_name) c_fn_name (List.length fd.tf_params))
    else begin
      incr chain_counter;
      let env_var = Printf.sprintf "_sgm_env_%d" !chain_counter in
      Buffer.add_string buf (Printf.sprintf "%ssgm_val_t **%s = (sgm_val_t**)malloc(%d * sizeof(sgm_val_t*));\n" indent env_var n_caps);
      List.iteri (fun j (cap_name, _) -> Buffer.add_string buf (Printf.sprintf "%s%s[%d] = sgm_cell_%s;\n" indent env_var j cap_name)) fd.tf_captures;
      Buffer.add_string buf
        (Printf.sprintf "%ssgm_fn_t *%s = sgm_fn_make(%s, INT64_C(%d), %s);\n"
           indent (mangle_ident fd.tf_name) c_fn_name (List.length fd.tf_params) env_var)
    end
  | Typed_ast.TStmtExpr e -> Buffer.add_string buf (Printf.sprintf "%s(void)(%s);\n" indent (hooks.emit_expr e))
  | Typed_ast.TStmtThrow e -> Buffer.add_string buf (Printf.sprintf "%ssgm_throw(%s);\n" indent (emit_box_val e.ty (hooks.emit_expr e)))
  | Typed_ast.TStmtRethrow -> Buffer.add_string buf (Printf.sprintf "%ssgm_throw(_sgm_cur_exn);\n" indent)
  | Typed_ast.TStmtTry { ttry_body; ttry_handlers; ttry_finally } ->
    incr chain_counter;
    let exn_v = Printf.sprintf "_sgm_exn_%d" !chain_counter in
    let et_v = Printf.sprintf "_sgm_et_%d" !chain_counter in
    let emit_fin ind = Option.iter (List.iter (hooks.emit_stmt buf ind)) ttry_finally in
    Buffer.add_string buf (Printf.sprintf "%s{\n%s  int %s = _sgm_exn_top++;\n%s  if (setjmp(_sgm_exn_bufs[%s]) == 0) {\n" indent indent et_v indent et_v);
    List.iter (hooks.emit_stmt buf (indent ^ "    ")) ttry_body;
    Buffer.add_string buf (Printf.sprintf "%s    _sgm_exn_top = %s;\n" indent et_v);
    emit_fin (indent ^ "    ");
    Buffer.add_string buf (Printf.sprintf "%s  } else {\n%s    _sgm_exn_top = %s;\n%s    sgm_obj_t *%s = _sgm_cur_exn.u.obj;\n" indent indent et_v indent exn_v);
    let rec emit_hs first = function
      | [] ->
        Buffer.add_string buf (Printf.sprintf "%s    %s{\n" indent (if first then "" else "else "));
        emit_fin (indent ^ "      ");
        Buffer.add_string buf (Printf.sprintf "%s      sgm_throw(sgm_val_obj(%s));\n%s    }\n" indent exn_v indent)
      | (h : Typed_ast.typed_exn_handler) :: rest ->
        let cond = match h.teh_types with
          | [] -> "1"
          | ts -> String.concat " || " (List.map (fun tn -> Printf.sprintf "(%s && %s->type_name && _sgm_is_subtype(%s->type_name, %s))" exn_v exn_v exn_v (escape_c_string tn)) ts)
        in
        Buffer.add_string buf (Printf.sprintf "%s    %sif (%s) {\n" indent (if first then "" else "else ") cond);
        (match h.teh_bind with Some (bn, _) -> Buffer.add_string buf (Printf.sprintf "%s      sgm_obj_t *%s = %s;\n" indent (mangle_ident bn) exn_v) | None -> ());
        List.iter (hooks.emit_stmt buf (indent ^ "      ")) h.teh_body;
        emit_fin (indent ^ "      ");
        if h.teh_is_rethrow then Buffer.add_string buf (Printf.sprintf "%s      sgm_throw(sgm_val_obj(%s));\n" indent exn_v);
        Buffer.add_string buf (Printf.sprintf "%s    }\n" indent);
        if h.teh_types <> [] then emit_hs false rest
    in
    emit_hs true ttry_handlers;
    Buffer.add_string buf (Printf.sprintf "%s  }\n%s}\n" indent indent)
  | Typed_ast.TStmtExtern exts ->
    List.iter
      (fun (ext : Typed_ast.extern_decl) ->
        let wrap_name = "sgm_ext_" ^ mangle_ident ext.te_name in
        Buffer.add_string buf
          (Printf.sprintf "%ssgm_fn_t *%s = sgm_fn_make(%s, INT64_C(%d), NULL);\n"
             indent (mangle_ident ext.te_name) wrap_name (List.length ext.te_params)))
      exts
