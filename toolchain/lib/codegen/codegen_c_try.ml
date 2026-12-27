open Sigma_sema
open Codegen_c_ctx

let active_finally : (Typed_ast.stmt list * string option) list ref = ref []

let emit_active_finally hooks buf indent =
  List.iter
    (fun (fs, et_opt) ->
      Option.iter (fun et -> Buffer.add_string buf (Printf.sprintf "%s_sgm_exn_top = %s;\n" indent et)) et_opt;
      List.iter (hooks.emit_stmt buf indent) fs)
    !active_finally

let emit_try_stmt hooks buf indent ttry_body ttry_handlers ttry_finally =
  incr chain_counter;
  let exn_v = Printf.sprintf "_sgm_exn_%d" !chain_counter in
  let et_v = Printf.sprintf "_sgm_et_%d" !chain_counter in
  let emit_fin ind = Option.iter (List.iter (hooks.emit_stmt buf ind)) ttry_finally in
  Buffer.add_string buf (Printf.sprintf "%s{\n%s  int %s = _sgm_exn_top++;\n%s  if (setjmp(_sgm_exn_bufs[%s]) == 0) {\n" indent indent et_v indent et_v);
  let saved_fin = !active_finally in
  active_finally := ((match ttry_finally with Some fs -> fs | None -> []), Some et_v) :: saved_fin;
  List.iter (hooks.emit_stmt buf (indent ^ "    ")) ttry_body;
  active_finally := saved_fin;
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
      let sf2 = !active_finally in
      (match ttry_finally with Some fs -> active_finally := (fs, None) :: sf2 | None -> ());
      List.iter (hooks.emit_stmt buf (indent ^ "      ")) h.teh_body;
      active_finally := sf2;
      emit_fin (indent ^ "      ");
      if h.teh_is_rethrow then Buffer.add_string buf (Printf.sprintf "%s      sgm_throw(sgm_val_obj(%s));\n" indent exn_v);
      Buffer.add_string buf (Printf.sprintf "%s    }\n" indent);
      if h.teh_types <> [] then emit_hs false rest
  in
  emit_hs true ttry_handlers;
  Buffer.add_string buf (Printf.sprintf "%s  }\n%s}\n" indent indent)
