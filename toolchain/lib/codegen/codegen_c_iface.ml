open Sigma_sema
open Codegen_c_ctx

let emit_iface_dispatchers (buf : Buffer.t) (prog : Typed_ast.program) : unit =
  let type_decls =
    List.filter_map
      (fun (s : Typed_ast.stmt) ->
        match s.desc with
        | Typed_ast.TStmtTypeDecl tud when tud.tud_kind <> Ty.KindInterface -> Some tud
        | _ -> None)
      prog
  in
  let find_c_fn (fd : Typed_ast.fun_decl) = get_fun_c_name fd in
  Buffer.add_string buf
    "__attribute__((unused)) static sgm_val_t _sgm_iface_call(sgm_obj_t *self, const char *mname, int argc, sgm_val_t *args) {\n";
  Buffer.add_string buf "  sgm_val_t cargs[32]; (void)cargs;\n";
  Buffer.add_string buf "  cargs[0] = sgm_val_obj(self);\n";
  Buffer.add_string buf "  for (int i = 0; i < argc && i < 31; i++) cargs[i + 1] = args[i];\n";
  List.iter
    (fun (tud : Typed_ast.user_type_decl) ->
      let pfx = "__sgm_m_" ^ tud.tud_name ^ "_" in
      let plen = String.length pfx in
      let methods =
        List.filter_map
          (fun (fd : Typed_ast.fun_decl) ->
            let flen = String.length fd.tf_name in
            let rec find_sub i =
              if i + plen > flen then None
              else if String.sub fd.tf_name i plen = pfx then
                Some (String.sub fd.tf_name (i + plen) (flen - i - plen), find_c_fn fd)
              else find_sub (i + 1)
            in
            if String.starts_with ~prefix:pfx fd.tf_name then
              Some (String.sub fd.tf_name plen (flen - plen), find_c_fn fd)
            else find_sub 0)
          tud.tud_methods
      in
      let vtable_methods =
        List.map (fun (mname, mangled) -> (mname, get_fun_c_name_by_mangled mangled)) tud.tud_vtable
      in
      let methods =
        let seen = Hashtbl.create 8 in
        List.iter (fun (mn, cf) -> Hashtbl.replace seen mn cf) vtable_methods;
        List.iter (fun (mn, cf) -> if not (Hashtbl.mem seen mn) then Hashtbl.replace seen mn cf) methods;
        Hashtbl.fold (fun mn cf acc -> (mn, cf) :: acc) seen []
      in
      if methods <> [] then begin
        Buffer.add_string buf (Printf.sprintf "  if (self->type_name && strcmp(self->type_name, %s) == 0) {\n" (escape_c_string tud.tud_name));
        List.iter
          (fun (mname, c_fn) ->
            Buffer.add_string buf
              (Printf.sprintf "    if (strcmp(mname, %s) == 0) return %s(cargs, NULL);\n"
                 (escape_c_string mname) c_fn))
          methods;
        Buffer.add_string buf "  }\n"
      end)
    type_decls;
  Buffer.add_string buf "  fprintf(stderr, \"Runtime error: interface method '%s' not found\\n\", mname);\n  exit(1);\n}\n\n";
  let collect_computed_props (tud : Typed_ast.user_type_decl) suffix_marker =
    let mlen = String.length suffix_marker in
    List.filter_map
      (fun (fd : Typed_ast.fun_decl) ->
        let flen = String.length fd.tf_name in
        let rec find_m i =
          if i + mlen > flen then None
          else if String.sub fd.tf_name i mlen = suffix_marker then
            let pname = String.sub fd.tf_name (i + mlen) (flen - i - mlen) in
            if List.exists (fun (f : Typed_ast.user_field_decl) -> f.tuf_name = pname) tud.tud_fields then None
            else Some (pname, find_c_fn fd)
          else find_m (i + 1)
        in
        find_m 0)
      tud.tud_methods
  in
  Buffer.add_string buf
    "__attribute__((unused)) static sgm_val_t _sgm_iface_get_prop(sgm_obj_t *self, const char *pname) {\n  (void)self; (void)pname;\n";
  List.iter
    (fun (tud : Typed_ast.user_type_decl) ->
      let cprops = collect_computed_props tud "__sgm_prop_get_" in
      if tud.tud_fields <> [] || cprops <> [] then begin
        Buffer.add_string buf (Printf.sprintf "  if (self->type_name && strcmp(self->type_name, %s) == 0) {\n" (escape_c_string tud.tud_name));
        List.iteri
          (fun idx (f : Typed_ast.user_field_decl) ->
            let g_opt =
              List.find_opt (fun (fd : Typed_ast.fun_decl) -> String.ends_with ~suffix:("__sgm_prop_get_" ^ f.tuf_name) fd.tf_name) tud.tud_methods
            in
            match g_opt with
            | Some fd ->
              Buffer.add_string buf
                (Printf.sprintf "    if (strcmp(pname, %s) == 0) { sgm_val_t _a[1] = { sgm_val_obj(self) }; return %s(_a, NULL); }\n"
                   (escape_c_string f.tuf_name) (find_c_fn fd))
            | None ->
              Buffer.add_string buf
                (Printf.sprintf "    if (strcmp(pname, %s) == 0) return self->items[%d];\n"
                   (escape_c_string f.tuf_name) idx))
          tud.tud_fields;
        List.iter
          (fun (pname, c_fn) ->
            Buffer.add_string buf
              (Printf.sprintf "    if (strcmp(pname, %s) == 0) { sgm_val_t _a[1] = { sgm_val_obj(self) }; return %s(_a, NULL); }\n"
                 (escape_c_string pname) c_fn))
          cprops;
        Buffer.add_string buf "  }\n"
      end)
    type_decls;
  Buffer.add_string buf "  fprintf(stderr, \"Runtime error: interface property '%s' not found\\n\", pname);\n  exit(1);\n}\n\n";
  Buffer.add_string buf
    "__attribute__((unused)) static sgm_val_t _sgm_iface_set_prop(sgm_obj_t *self, const char *pname, sgm_val_t val) {\n  (void)self; (void)pname; (void)val;\n";
  List.iter
    (fun (tud : Typed_ast.user_type_decl) ->
      let cprops = collect_computed_props tud "__sgm_prop_set_" in
      if tud.tud_fields <> [] || cprops <> [] then begin
        Buffer.add_string buf (Printf.sprintf "  if (self->type_name && strcmp(self->type_name, %s) == 0) {\n" (escape_c_string tud.tud_name));
        List.iteri
          (fun idx (f : Typed_ast.user_field_decl) ->
            let s_opt =
              List.find_opt (fun (fd : Typed_ast.fun_decl) -> String.ends_with ~suffix:("__sgm_prop_set_" ^ f.tuf_name) fd.tf_name) tud.tud_methods
            in
            match s_opt with
            | Some fd ->
              Buffer.add_string buf
                (Printf.sprintf "    if (strcmp(pname, %s) == 0) { sgm_val_t _a[2] = { sgm_val_obj(self), val }; (void)%s(_a, NULL); return val; }\n"
                   (escape_c_string f.tuf_name) (find_c_fn fd))
            | None ->
              Buffer.add_string buf
                (Printf.sprintf "    if (strcmp(pname, %s) == 0) { self->items[%d] = val; return val; }\n"
                   (escape_c_string f.tuf_name) idx))
          tud.tud_fields;
        List.iter
          (fun (pname, c_fn) ->
            Buffer.add_string buf
              (Printf.sprintf "    if (strcmp(pname, %s) == 0) { sgm_val_t _a[2] = { sgm_val_obj(self), val }; (void)%s(_a, NULL); return val; }\n"
                 (escape_c_string pname) c_fn))
          cprops;
        Buffer.add_string buf "  }\n"
      end)
    type_decls;
  Buffer.add_string buf "  fprintf(stderr, \"Runtime error: interface property '%s' not found\\n\", pname);\n  exit(1);\n}\n\n";
  Buffer.add_string buf "__attribute__((unused)) static bool _sgm_is_subtype(const char *actual, const char *target) {\n  if (!actual || !target) return false;\n  if (strcmp(actual, target) == 0) return true;\n";
  List.iter
    (fun (tud : Typed_ast.user_type_decl) ->
      let supers = (match tud.tud_parent with Some p -> [ p ] | None -> []) @ tud.tud_implements in
      if supers <> [] then begin
        let checks = String.concat " || " (List.map (fun s -> Printf.sprintf "_sgm_is_subtype(%s, target)" (escape_c_string s)) supers) in
        Buffer.add_string buf (Printf.sprintf "  if (strcmp(actual, %s) == 0) return %s;\n" (escape_c_string tud.tud_name) checks)
      end)
    type_decls;
  Buffer.add_string buf "  return false;\n}\n\n";
  Buffer.add_string buf "__attribute__((unused)) static sgm_obj_t *_sgm_cast_obj(sgm_obj_t *obj, const char *target) {\n  if (obj && obj->type_name && _sgm_is_subtype(obj->type_name, target)) return obj;\n  fprintf(stderr, \"Runtime error: cannot cast '%s' to '%s'\\n\", (obj && obj->type_name) ? obj->type_name : \"<null>\", target);\n  exit(1);\n}\n\n"
