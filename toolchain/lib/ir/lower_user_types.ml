open Sigma_syntax
open Sigma_sema
open Lower_ctx

let is_struct_value_expr (e : Typed_ast.expr) : bool =
  match e.ty, e.desc with
  | Ty.User (Ty.KindStruct, _), Typed_ast.TExprStructInit _ -> false
  | Ty.User (Ty.KindStruct, _), _ -> true
  | _ -> false

let emit_copy_if_struct b (e : Typed_ast.expr) : unit =
  if is_struct_value_expr e then
    ignore (emit b Ir.OP_COPY_STRUCT e.span)

let lower_member_assign ~get_op ~set_op hooks b (e : Typed_ast.expr) (target : Typed_ast.expr)
    (op : Ast.assign_op) (rhs : Typed_ast.expr) =
  match op, e.ty with
  | Ast.AssignEq, _ ->
    hooks.lower_expr b target;
    hooks.lower_expr b rhs;
    emit_copy_if_struct b rhs;
    ignore (emit b set_op e.span)
  | (Ast.AssignAnd | Ast.AssignOr), Ty.Bool ->
    let is_and = op = Ast.AssignAnd in
    let t_obj = fresh_temp b in
    hooks.lower_expr b target;
    ignore (emit b (Ir.OP_SET_TEMP t_obj) target.span);
    ignore (emit b (Ir.OP_GET_TEMP t_obj) e.span);
    ignore (emit b get_op e.span);
    let j_short =
      emit b (if is_and then Ir.OP_JUMP_IF_FALSE 0 else Ir.OP_JUMP_IF_TRUE 0) e.span
    in
    ignore (emit b (Ir.OP_GET_TEMP t_obj) e.span);
    hooks.lower_expr b rhs;
    ignore (emit b set_op e.span);
    let j_end = emit b (Ir.OP_JUMP 0) e.span in
    patch b j_short
      (if is_and then Ir.OP_JUMP_IF_FALSE (cur_ip b) else Ir.OP_JUMP_IF_TRUE (cur_ip b));
    ignore (emit b (Ir.OP_CONST_BOOL (not is_and)) e.span);
    patch b j_end (Ir.OP_JUMP (cur_ip b))
  | _, _ ->
    (match binop_of_assign_op op with
     | None -> ()
     | Some binop ->
       let t_obj = fresh_temp b in
       let t_cur = fresh_temp b in
       let cur_name = Printf.sprintf "$tmp_%d" t_cur in
       hooks.lower_expr b target;
       ignore (emit b (Ir.OP_SET_TEMP t_obj) target.span);
       ignore (emit b (Ir.OP_GET_TEMP t_obj) e.span);
       ignore (emit b get_op e.span);
       ignore (emit b (set_global_opcode e.ty cur_name) e.span);
       ignore (emit b (Ir.OP_GET_TEMP t_obj) e.span);
       let lhs_ident = { Typed_ast.desc = Typed_ast.TExprIdent cur_name; ty = e.ty; span = e.span } in
       let bin_expr =
         { Typed_ast.desc = Typed_ast.TExprBinary (binop, lhs_ident, rhs); ty = e.ty; span = e.span }
       in
       hooks.lower_expr b bin_expr;
       ignore (emit b set_op e.span))

let lower_field_assign hooks b e target idx op rhs =
  lower_member_assign ~get_op:(Ir.OP_GET_FIELD idx) ~set_op:(Ir.OP_SET_FIELD idx) hooks b e target op rhs

let lower_iface_prop_assign hooks b e target prop op rhs =
  lower_member_assign ~get_op:(Ir.OP_GET_IFACE_PROP prop) ~set_op:(Ir.OP_SET_IFACE_PROP prop) hooks b e target op rhs

let emit_incdec_step b span ty ~is_inc =
  match ty with
  | Ty.Int ->
    ignore (emit b (Ir.OP_CONST_I64 1L) span);
    ignore (emit b (if is_inc then Ir.OP_ADD_I64 else Ir.OP_SUB_I64) span)
  | Ty.Float ->
    ignore (emit b (Ir.OP_CONST_F32 1.0) span);
    ignore (emit b (if is_inc then Ir.OP_ADD_F32 else Ir.OP_SUB_F32) span)
  | Ty.Double ->
    ignore (emit b (Ir.OP_CONST_F64 1.0) span);
    ignore (emit b (if is_inc then Ir.OP_ADD_F64 else Ir.OP_SUB_F64) span)
  | Ty.Decimal ->
    ignore (emit b (Ir.OP_CONST_DEC (Sigma_common.Decimal.of_int64 1L)) span);
    ignore (emit b (if is_inc then Ir.OP_ADD_DEC else Ir.OP_SUB_DEC) span)
  | Ty.Char ->
    ignore (emit b (Ir.OP_CONST_I64 1L) span);
    ignore (emit b (if is_inc then Ir.OP_CHAR_ADD_I64 else Ir.OP_CHAR_SUB_I64) span)
  | _ -> ()

let lower_member_incdec ~get_op ~set_op hooks b (e : Typed_ast.expr) (inc_op : Ast.incdec_op)
    (target : Typed_ast.expr) =
  let t_obj = fresh_temp b in
  let t_old = fresh_temp b in
  hooks.lower_expr b target;
  ignore (emit b (Ir.OP_SET_TEMP t_obj) target.span);
  ignore (emit b (Ir.OP_GET_TEMP t_obj) e.span);
  ignore (emit b get_op e.span);
  ignore (emit b (Ir.OP_SET_TEMP t_old) e.span);
  ignore (emit b (Ir.OP_GET_TEMP t_obj) e.span);
  ignore (emit b (Ir.OP_GET_TEMP t_old) e.span);
  emit_incdec_step b e.span e.ty ~is_inc:(inc_op = Ast.PreInc || inc_op = Ast.PostInc);
  ignore (emit b set_op e.span);
  if inc_op = Ast.PostInc || inc_op = Ast.PostDec then begin
    ignore (emit b Ir.OP_POP e.span);
    ignore (emit b (Ir.OP_GET_TEMP t_old) e.span)
  end

let lower_field_incdec hooks b e inc_op target idx =
  lower_member_incdec ~get_op:(Ir.OP_GET_FIELD idx) ~set_op:(Ir.OP_SET_FIELD idx) hooks b e inc_op target

let lower_iface_prop_incdec hooks b e inc_op target prop =
  lower_member_incdec ~get_op:(Ir.OP_GET_IFACE_PROP prop) ~set_op:(Ir.OP_SET_IFACE_PROP prop) hooks b e inc_op target

let emit_destruct_extract b span tid (rhs_ty : Ty.t) (pat_len : int) (idx : int) : unit =
  match rhs_ty with
  | Ty.User _ ->
    ignore (emit b (Ir.OP_GET_TEMP tid) span);
    ignore (emit b (Ir.OP_GET_FIELD idx) span)
  | Ty.Array (_, n) when idx = pat_len - 1 && pat_len < n ->
    for k = idx to n - 1 do
      ignore (emit b (Ir.OP_GET_TEMP tid) span);
      ignore (emit b (Ir.OP_CONST_I64 (Int64.of_int k)) span);
      ignore (emit b Ir.OP_INDEX_GET span)
    done;
    ignore (emit b (Ir.OP_MAKE_ARRAY (n - pat_len + 1)) span)
  | _ ->
    ignore (emit b (Ir.OP_GET_TEMP tid) span);
    ignore (emit b (Ir.OP_CONST_I64 (Int64.of_int idx)) span);
    ignore (emit b Ir.OP_INDEX_GET span)

let emit_copy_if_struct_ty b span (ty : Ty.t) : unit =
  match ty with
  | Ty.User (Ty.KindStruct, _) -> ignore (emit b Ir.OP_COPY_STRUCT span)
  | _ -> ()

let lower_multi_assign hooks b span (targets : Typed_ast.multi_target list) (rhs : Typed_ast.expr) : unit =
  let tid = fresh_temp b in
  hooks.lower_expr b rhs;
  ignore (emit b (Ir.OP_SET_TEMP tid) span);
  let pat_len = List.length targets in
  let val_temps =
    List.mapi
      (fun i tgt ->
        match tgt with
        | Typed_ast.TTargetDiscard -> None
        | Typed_ast.TTargetLVal _ ->
          let vt = fresh_temp b in
          emit_destruct_extract b span tid rhs.ty pat_len i;
          ignore (emit b (Ir.OP_SET_TEMP vt) span);
          Some vt)
      targets
  in
  List.iter2
    (fun tgt vt_opt ->
      match tgt, vt_opt with
      | Typed_ast.TTargetLVal (Typed_ast.TLValIdent nm, ty), Some vt ->
        ignore (emit b (Ir.OP_GET_TEMP vt) span);
        emit_copy_if_struct_ty b span ty;
        ignore (emit b (set_global_opcode ty nm) span)
      | Typed_ast.TTargetLVal (Typed_ast.TLValIndex (base, idx), ty), Some vt ->
        hooks.lower_expr b base;
        hooks.lower_expr b idx;
        ignore (emit b (Ir.OP_GET_TEMP vt) span);
        emit_copy_if_struct_ty b span ty;
        ignore (emit b Ir.OP_INDEX_SET span);
        ignore (emit b Ir.OP_POP span)
      | Typed_ast.TTargetLVal (Typed_ast.TLValField (base, _, fidx), ty), Some vt ->
        hooks.lower_expr b base;
        ignore (emit b (Ir.OP_GET_TEMP vt) span);
        emit_copy_if_struct_ty b span ty;
        ignore (emit b (Ir.OP_SET_FIELD fidx) span);
        ignore (emit b Ir.OP_POP span)
      | Typed_ast.TTargetLVal (Typed_ast.TLValIfaceProp (base, _, prop), ty), Some vt ->
        hooks.lower_expr b base;
        ignore (emit b (Ir.OP_GET_TEMP vt) span);
        emit_copy_if_struct_ty b span ty;
        ignore (emit b (Ir.OP_SET_IFACE_PROP prop) span);
        ignore (emit b Ir.OP_POP span)
      | _ -> ())
    targets val_temps

let emit_type_meta b span (tud : Typed_ast.user_type_decl) : unit =
  let find_method suffix =
    List.find_opt (fun (fd : Typed_ast.fun_decl) -> String.ends_with ~suffix fd.tf_name) tud.tud_methods
  in
  let slot_fields =
    let slot_i = ref 0 in
    List.map
      (fun (f : Typed_ast.user_field_decl) ->
        let idx = !slot_i in
        incr slot_i;
        let get_opt = Option.map (fun fd -> fd.Typed_ast.tf_name) (find_method ("__sgm_prop_get_" ^ f.tuf_name)) in
        let set_opt = Option.map (fun fd -> fd.Typed_ast.tf_name) (find_method ("__sgm_prop_set_" ^ f.tuf_name)) in
        (f.tuf_name, idx, get_opt, set_opt))
      tud.tud_fields
  in
  let extra_computed =
    let marker = "__sgm_prop_get_" in
    let mlen = String.length marker in
    List.filter_map
      (fun (fd : Typed_ast.fun_decl) ->
        let flen = String.length fd.tf_name in
        let rec find_m i =
          if i + mlen > flen then None
          else if String.sub fd.tf_name i mlen = marker then
            let pname = String.sub fd.tf_name (i + mlen) (flen - i - mlen) in
            if List.exists (fun (n, _, _, _) -> n = pname) slot_fields then None
            else
              let set_opt = Option.map (fun sfd -> sfd.Typed_ast.tf_name) (find_method ("__sgm_prop_set_" ^ pname)) in
              Some (pname, -1, Some fd.tf_name, set_opt)
          else find_m (i + 1)
        in
        find_m 0)
      tud.tud_methods
  in
  let pfx = "__sgm_m_" ^ tud.tud_name ^ "_" in
  let plen = String.length pfx in
  let rtm_methods =
    List.filter_map
      (fun (fd : Typed_ast.fun_decl) ->
        let flen = String.length fd.tf_name in
        let rec find_sub i =
          if i + plen > flen then None
          else if String.sub fd.tf_name i plen = pfx then
            Some (String.sub fd.tf_name (i + plen) (flen - i - plen), fd.tf_name)
          else find_sub (i + 1)
        in
        if String.starts_with ~prefix:pfx fd.tf_name then
          Some (String.sub fd.tf_name plen (flen - plen), fd.tf_name)
        else find_sub 0)
      tud.tud_methods
  in
  let all_methods =
    let seen = Hashtbl.create 8 in
    List.iter (fun (mn, fn) -> Hashtbl.replace seen mn fn) tud.tud_vtable;
    List.iter (fun (mn, fn) -> if not (Hashtbl.mem seen mn) then Hashtbl.replace seen mn fn) rtm_methods;
    Hashtbl.fold (fun mn fn acc -> (mn, fn) :: acc) seen []
  in
  (match tud.tud_parent with
   | Some p -> ignore (emit b (Ir.OP_REG_SUBTYPE (tud.tud_name, p)) span)
   | None -> ());
  List.iter (fun iface -> ignore (emit b (Ir.OP_REG_SUBTYPE (tud.tud_name, iface)) span)) tud.tud_implements;
  ignore (emit b (Ir.OP_REG_TYPE_META { rtm_type = tud.tud_name; rtm_fields = slot_fields @ extra_computed; rtm_methods = all_methods }) span)
