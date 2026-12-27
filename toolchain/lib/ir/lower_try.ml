open Sigma_common
open Sigma_sema
open Lower_ctx

let active_finally : (Typed_ast.stmt list * bool) list ref = ref []

let emit_active_finally hooks b loops =
  List.iter
    (fun (fs, need_pop) ->
      if need_pop then ignore (emit b Ir.OP_TRY_EXIT Span.dummy);
      List.iter (hooks.lower_stmt b loops) fs)
    !active_finally

let lower_try_stmt hooks b (loops : loop_frame list) span ttry_body ttry_handlers ttry_finally =
  let emit_fin () = Option.iter (List.iter (hooks.lower_stmt b loops)) ttry_finally in
  let j_handler = emit b (Ir.OP_TRY_ENTER 0) span in
  let saved_fin = !active_finally in
  (match ttry_finally with Some fs -> active_finally := (fs, true) :: saved_fin | None -> active_finally := ([], true) :: saved_fin);
  List.iter (hooks.lower_stmt b loops) ttry_body;
  active_finally := saved_fin;
  ignore (emit b Ir.OP_TRY_EXIT span);
  emit_fin ();
  let j_end = emit b (Ir.OP_JUMP 0) span in
  let h_ip = cur_ip b in
  patch b j_handler (Ir.OP_TRY_ENTER h_ip);
  let t_exn = fresh_temp b in
  ignore (emit b (Ir.OP_SET_TEMP t_exn) span);
  let end_jumps = ref [ j_end ] in
  List.iter
    (fun (h : Typed_ast.typed_exn_handler) ->
      let j_skip =
        match h.teh_types with
        | [] -> None
        | t0 :: rest ->
          ignore (emit b (Ir.OP_GET_TEMP t_exn) span);
          ignore (emit b (Ir.OP_IS_TYPE t0) span);
          List.iter
            (fun tn ->
              ignore (emit b (Ir.OP_GET_TEMP t_exn) span);
              ignore (emit b (Ir.OP_IS_TYPE tn) span);
              ignore (emit b Ir.OP_OR_BOOL span))
            rest;
          Some (emit b (Ir.OP_JUMP_IF_FALSE 0) span)
      in
      (match h.teh_bind with
       | Some (bn, bty) ->
         ignore (emit b (Ir.OP_GET_TEMP t_exn) span);
         ignore (emit b (def_global_opcode bty bn) span)
       | None -> ());
      let sf2 = !active_finally in
      (match ttry_finally with Some fs -> active_finally := (fs, false) :: sf2 | None -> ());
      List.iter (hooks.lower_stmt b loops) h.teh_body;
      active_finally := sf2;
      (match h.teh_bind with
       | Some (bn, _) -> ignore (emit b (Ir.OP_UNDEF_GLOBAL bn) span)
       | None -> ());
      emit_fin ();
      if h.teh_is_rethrow then begin
        ignore (emit b (Ir.OP_GET_TEMP t_exn) span);
        ignore (emit b Ir.OP_THROW span)
      end else
        end_jumps := emit b (Ir.OP_JUMP 0) span :: !end_jumps;
      Option.iter (fun js -> patch b js (Ir.OP_JUMP_IF_FALSE (cur_ip b))) j_skip)
    ttry_handlers;
  emit_fin ();
  ignore (emit b (Ir.OP_GET_TEMP t_exn) span);
  ignore (emit b Ir.OP_THROW span);
  let end_ip = cur_ip b in
  List.iter (fun je -> patch b je (Ir.OP_JUMP end_ip)) !end_jumps
