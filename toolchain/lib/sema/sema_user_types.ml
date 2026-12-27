open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let ty_kind_of_ast = function Ast.KindClass -> Ty.KindClass | Ast.KindStruct -> Ty.KindStruct | Ast.KindRecord -> Ty.KindRecord | Ast.KindInterface -> Ty.KindInterface | Ast.KindEnum -> Ty.KindEnum

let rec check_type_decl hooks (env : env) ~(is_top_level : bool) (span : Span.t) (td : Ast.type_decl)
    : (Typed_ast.stmt, Diagnostic.t list) result =
  if not is_top_level then
    Error [ Diagnostic.error ~hint:"move 'class', 'struct', or 'record' declarations to the top level of the file"
              ~code:"E0002" ~span:td.td_name_span (Printf.sprintf "type '%s' can only be declared at top level" td.td_name) ]
  else if td.td_type_params <> [] then
    (match Sema_generics.check_duplicate_type_params td.td_type_params with
     | Error e -> Error [ e ]
     | Ok () -> Hashtbl.replace Sema_generics.generic_types td.td_name td; Ok { Typed_ast.desc = Typed_ast.TStmtBlock []; span })
  else if Hashtbl.mem user_types td.td_name || Hashtbl.mem env td.td_name then
    Error [ Diagnostic.error ~code:"E0103" ~span:td.td_name_span
              (Printf.sprintf "name '%s' is already defined in this scope" td.td_name) ]
  else begin
    let kind = ty_kind_of_ast td.td_kind in
    let td_vis = match td.td_vis with Some v -> v | None -> Ast.VisPublic in
    let saved_ctx = !current_type_ctx in
    current_type_ctx := Some (td.td_name, kind, true);
    Fun.protect ~finally:(fun () -> current_type_ctx := saved_ctx) (fun () ->
    Hashtbl.replace user_types td.td_name
      { ut_kind = kind; ut_mod = td.td_mod; ut_vis = td_vis; ut_name = td.td_name; ut_span = td.td_name_span;
        ut_parent = None; ut_implements = []; ut_fields = []; ut_ctors = []; ut_methods = [] };
    (match Sema_inheritance.resolve_extends_and_implements ~kind ~self_name:td.td_name td.td_implements with
     | Error es -> Hashtbl.remove user_types td.td_name; Error es
     | Ok (ut_parent, ut_implements) ->
       Hashtbl.replace user_types td.td_name { (Hashtbl.find user_types td.td_name) with ut_parent; ut_implements };
    let primary_ctor_res =
      match td.td_ctor_params with
      | None -> Ok None
      | Some cps ->
        (match Sema_ctors.resolve_ctor_params hooks env cps with
         | Error es -> Error es
         | Ok uc_params ->
           Ok (Some { uc_mangled = Printf.sprintf "__sgm_ctor_%s_0" td.td_name;
                       uc_vis = td_vis; uc_params; uc_is_primary = true }))
    in
    match primary_ctor_res with
    | Error es -> Hashtbl.remove user_types td.td_name; Error es
    | Ok primary_ctor_opt ->
      let field_init_env : env = Hashtbl.copy env in
      (match primary_ctor_opt with
       | None -> ()
       | Some pc ->
         List.iter
           (fun p ->
             Hashtbl.replace field_init_env p.ucp_name
               { ty = p.ucp_ty; decl_span = td.td_name_span; is_const = true;
                 const_kind = ShallowConst; is_ref_param = false; const_int = None })
           pc.uc_params);
      let seen = Hashtbl.create 8 in
      (match Sema_nested_types.preregister_nested ~outer_td:td ~seen_members:seen with
       | Error es -> Hashtbl.remove user_types td.td_name; Error es
       | Ok nested_qdecls ->
      let errs = ref [] in
      let tfields = ref [] in
      let ufields = ref [] in
      let slot_idx = ref 0 in
      List.iter
        (fun (f : Ast.field_decl) ->
          if Hashtbl.mem seen f.field_name then
            errs := Diagnostic.error ~code:"E0103" ~span:f.field_span
                      (Printf.sprintf "duplicate field '%s' in '%s'" f.field_name td.td_name) :: !errs;
          Hashtbl.replace seen f.field_name ();
          let member_vis =
            match f.field_vis with
            | Some v -> v
            | None -> if f.field_is_positional && kind = Ty.KindRecord then Ast.VisPublic else Ast.VisPrivate
          in
          match Sema_accessors.resolve_field_accessors ~kind ~field_name:f.field_name ~member_vis f.field_accessors with
          | Error err -> errs := err :: !errs
          | Ok (uf_get, uf_set, uf_init) ->
            (match Sema_types.resolve_type_expr ~allow_unsized:true f.field_type None with
             | Error err -> errs := err :: !errs
             | Ok fty -> if f.field_is_weak then (match fty with Ty.Nullable (Ty.User (Ty.KindClass, _) | Ty.User (Ty.KindInterface, _) | Ty.Object) -> () | _ -> errs := Diagnostic.error ~code:"E0158" ~span:f.field_span ~hint:"use 'weak' only on nullable reference types, e.g. 'weak Node?' or 'weak object?'" (Printf.sprintf "'weak' field '%s' must have a nullable class/interface/object type, found '%s'" f.field_name (Ty.to_string fty)) :: !errs);
               if (kind = Ty.KindStruct || kind = Ty.KindRecord) && Sema_accessors.value_type_reaches (Hashtbl.create 8) td.td_name fty then
                 errs := Diagnostic.error ~hint:"use 'class' instead of 'struct'/'record' for recursive self-referential types"
                           ~code:"E0120" ~span:f.field_span (Printf.sprintf "recursive value type '%s' cannot contain itself by value" td.td_name) :: !errs;
               let uf_has_slot = Sema_prop_accessors.prop_has_slot f.field_accessors in
               if not uf_has_slot && Option.is_some f.field_default then
                 errs := Diagnostic.error ~code:"E0144" ~span:f.field_span (Printf.sprintf "computed property '%s' without a backing field cannot have an initializer" f.field_name) :: !errs;
               let def_opt =
                 match f.field_default with None -> Some None | Some de ->
                   (match hooks.check_expr field_init_env de with
                    | Error err -> errs := err :: !errs; None
                    | Ok tde ->
                      if not (Ty.equal tde.ty fty) then (errs := Diagnostic.error ~code:"E0104" ~span:tde.span (Printf.sprintf "type mismatch in default value for field '%s': expected '%s', found '%s'" f.field_name (Ty.to_string fty) (Ty.to_string tde.ty)) :: !errs; None)
                      else Some (Some tde))
               in
               (match def_opt with
                | Some tdef ->
                  let idx = if uf_has_slot then (let i = !slot_idx in incr slot_idx; i) else -1 in
                  if uf_has_slot then tfields := { Typed_ast.tuf_name = f.field_name; tuf_ty = fty; tuf_default = tdef } :: !tfields;
                  ufields := Sema_prop_accessors.make_user_field ~type_name:td.td_name f ~member_vis ~fty ~uf_get ~uf_set ~uf_init ~uf_has_slot ~idx ~tdef :: !ufields
                | None -> ())))
        td.td_fields;
      match List.rev !errs with
      | _ :: _ as es -> Hashtbl.remove user_types td.td_name; Error es
      | [] ->
        let (rev_ufields, rev_tfields) =
          Sema_inheritance.inherit_fields ~parent_opt:ut_parent (List.rev !ufields) (List.rev !tfields)
        in
        let start_idx = if Option.is_some primary_ctor_opt then 1 else 0 in
        let all_methods = Sema_prop_accessors.build_prop_methods td @ Sema_generics_inst.register_generic_methods td.td_name td.td_methods in
        (match Sema_ctors.check_general_ctor_sigs hooks env ~type_name:td.td_name ~start_idx td.td_ctors,
               Sema_methods.check_method_sigs ~type_name:td.td_name ~seen_members:seen all_methods with
         | Error ces, _ -> Hashtbl.remove user_types td.td_name; Error ces
         | _, Error mes -> Hashtbl.remove user_types td.td_name; Error mes
         | Ok gen_ctors, Ok own_umethods ->
           (match Sema_operator_validate.validate_operator_sigs ~type_name:td.td_name ~kind all_methods own_umethods with
            | _ :: _ as oes -> Hashtbl.remove user_types td.td_name; Error oes | [] ->
           (match Sema_inheritance.check_and_merge_methods ~span ~type_name:td.td_name ~td_mod:td.td_mod ~parent_opt:ut_parent own_umethods with
            | Error ies -> Hashtbl.remove user_types td.td_name; Error ies | Ok merged_umethods ->
           let all_ctors = (match primary_ctor_opt with Some pc -> [ pc ] | None -> []) @ gen_ctors in
           let info_mid =
             { ut_kind = kind; ut_mod = td.td_mod; ut_vis = td_vis; ut_name = td.td_name; ut_span = td.td_name_span;
               ut_parent; ut_implements; ut_fields = rev_ufields; ut_ctors = all_ctors; ut_methods = merged_umethods }
           in
           Hashtbl.replace user_types td.td_name info_mid;
           (match Sema_nested_types.check_registered_nested ~check_type_decl ~check_enum_decl:Sema_enums.check_enum_decl hooks env ~outer_td:td ~outer_kind:kind nested_qdecls with
            | Error nes -> Hashtbl.remove user_types td.td_name; Error nes
            | Ok nested_stmts ->
           if kind = Ty.KindInterface then begin
             let tud : Typed_ast.user_type_decl =
               { tud_kind = kind; tud_name = td.td_name; tud_span = td.td_name_span; tud_parent = None;
                 tud_implements = ut_implements; tud_fields = rev_tfields; tud_methods = []; tud_vtable = [] }
             in
             Ok (Sema_nested_types.wrap_with_nested ~span nested_stmts { Typed_ast.desc = Typed_ast.TStmtTypeDecl tud; span })
           end else begin
           let loop_ref = ref 10000 in
           let primary_fun_list =
             match primary_ctor_opt with
             | Some pc -> [ Sema_ctors.build_primary_ctor_fun ~type_name:td.td_name ~kind ~span pc rev_tfields ]
             | None -> []
           in
           (match Sema_ctors.check_general_ctor_bodies hooks env loop_ref ~info:info_mid td.td_ctors gen_ctors,
                  Sema_methods.check_method_bodies hooks env loop_ref ~type_name:td.td_name ~kind
                    all_methods own_umethods with
            | Error cbes, _ -> Hashtbl.remove user_types td.td_name; Error cbes
            | _, Error bes -> Hashtbl.remove user_types td.td_name; Error bes
            | Ok gen_ctor_funs, Ok (final_own_ums, typed_methods) ->
              let final_ums =
                List.map (fun m -> match List.find_opt (fun om -> om.um_mangled = m.um_mangled) final_own_ums with Some om -> om | None -> m) merged_umethods
              in
              let final_info = { info_mid with ut_methods = final_ums } in
              Hashtbl.replace user_types td.td_name final_info;
              (match Sema_interfaces.verify_implements ~span td.td_name ut_implements final_info with
               | Error ies -> Hashtbl.remove user_types td.td_name; Error ies
               | Ok () ->
                 let tud : Typed_ast.user_type_decl =
                   { tud_kind = kind; tud_name = td.td_name; tud_span = td.td_name_span; tud_parent = ut_parent;
                     tud_implements = ut_implements; tud_fields = rev_tfields;
                     tud_methods = primary_fun_list @ gen_ctor_funs @ typed_methods;
                     tud_vtable = Sema_inheritance.build_vtable final_ums }
                 in Ok (Sema_nested_types.wrap_with_nested ~span nested_stmts { Typed_ast.desc = Typed_ast.TStmtTypeDecl tud; span }))) end))))))
    ) end

let resolve_init_args hooks (env : env) ~span (info : user_type_info) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result =
  let slot_fields = List.filter (fun f -> f.uf_has_slot) info.ut_fields in
  let n_fields = List.length slot_fields in
  let slots : Typed_ast.expr option array = Array.make n_fields None in
  let fields_arr = Array.of_list slot_fields in
  let seen_named = ref false in
  let pos_idx = ref 0 in
  let rec process = function
    | [] -> Ok ()
    | (a : Ast.call_arg) :: rest ->
      if a.arg_mode <> Ast.ArgVal then
        Error
          (Diagnostic.error ~code:"E0104" ~span:a.arg_value.span
             "field initializers cannot use 'ref' or 'out'")
      else
        let target_idx_res =
          match a.arg_name with
          | None ->
            if !seen_named then
              Error
                (Diagnostic.error ~code:"E0002" ~span:a.arg_value.span
                   "positional field argument cannot follow a named argument")
            else if !pos_idx >= n_fields then
              Error
                (Diagnostic.error ~code:"E0119" ~span:a.arg_value.span
                   (Printf.sprintf "too many field arguments for '%s' (expected at most %d)"
                      info.ut_name n_fields))
            else begin
              let idx = !pos_idx in
              incr pos_idx;
              Ok idx
            end
          | Some (fname, fspan) ->
            seen_named := true;
            (match List.find_opt (fun f -> f.uf_name = fname) info.ut_fields with
             | None ->
               Error
                 (Diagnostic.error ~code:"E0119" ~span:fspan
                    (Printf.sprintf "type '%s' has no field named '%s'" info.ut_name fname))
             | Some f ->
               if not f.uf_has_slot then
                 Error (Diagnostic.error ~code:"E0144" ~span:fspan
                          (Printf.sprintf "cannot initialize computed property '%s' without a backing field in 'new'" fname))
               else if Option.is_some slots.(f.uf_idx) then
                 Error
                   (Diagnostic.error ~code:"E0103" ~span:fspan
                      (Printf.sprintf "field '%s' specified more than once" fname))
               else Ok f.uf_idx)
        in
        (match target_idx_res with
         | Error e -> Error e
         | Ok idx ->
           let uf = fields_arr.(idx) in
           let init_check =
             match uf.uf_init, uf.uf_set with
             | None, None ->
               Error
                 (Diagnostic.error ~code:"E0125" ~span:a.arg_value.span
                    (Printf.sprintf "property '%s' of '%s' is read-only and cannot be initialized in 'new'"
                       uf.uf_name info.ut_name))
             | Some v, _ | None, Some v ->
               if is_vis_accessible_in_type info.ut_name v then Ok ()
               else
                 Error
                   (Diagnostic.error ~code:"E0124" ~span:a.arg_value.span
                      (Printf.sprintf "cannot initialize %s property '%s' of '%s'"
                         (vis_to_string v) uf.uf_name info.ut_name))
           in
           (match init_check with
            | Error e -> Error e
            | Ok () ->
              (match hooks.check_expr env a.arg_value with
               | Error e -> Error e
               | Ok targ ->
                 let expected_ty = uf.uf_ty in
                 if not (Ty.equal targ.ty expected_ty) then
                   Error
                     (Diagnostic.error ~code:"E0104" ~span:targ.span
                        (Printf.sprintf "type mismatch for field '%s' of '%s': expected '%s', found '%s'"
                           uf.uf_name info.ut_name (Ty.to_string expected_ty) (Ty.to_string targ.ty)))
                 else begin
                   slots.(idx) <- Some targ;
                   process rest
                 end)))
  in
  match process args with
  | Error e -> Error e
  | Ok () ->
    let final_args =
      List.init n_fields (fun i ->
        match slots.(i) with
        | Some e -> e
        | None ->
          (match fields_arr.(i).uf_default with
           | Some d -> d
           | None -> Sema_types.default_expr_for_type fields_arr.(i).uf_ty span))
    in
    Ok
      {
        Typed_ast.desc =
          Typed_ast.TExprStructInit
            { tsi_name = info.ut_name; tsi_kind = info.ut_kind; tsi_args = final_args };
        ty = Ty.User (info.ut_kind, info.ut_name);
        span;
      }

let check_new_expr hooks (env : env) ~span ~(is_ctor : bool) (type_name : string)
    (args : Ast.call_arg list) (inits_opt : Ast.call_arg list option) : (Typed_ast.expr, Diagnostic.t) result =
  match Sema_nested_types.lookup_user_type type_name with
  | None -> Error (Diagnostic.error ~code:"E0101" ~span (Printf.sprintf "unknown type '%s'" type_name))
  | Some info ->
    (match Sema_nested_types.check_type_access ~span info with
     | Error e -> Error e
     | Ok () ->
    if info.ut_kind = Ty.KindInterface then Error (Diagnostic.error ~code:"E0146" ~span (Printf.sprintf "cannot instantiate interface '%s' directly with 'new'" type_name))
    else if info.ut_kind = Ty.KindEnum then Error (Diagnostic.error ~code:"E0153" ~span (Printf.sprintf "cannot instantiate enum '%s' directly with 'new'" type_name))
    else if info.ut_mod = Ast.ModAbstract then Error (Diagnostic.error ~code:"E0149" ~span (Printf.sprintf "cannot instantiate abstract class '%s' directly with 'new'" type_name))
    else if info.ut_ctors <> [] then begin
      if not is_ctor then
        Error (Diagnostic.error ~hint:(Printf.sprintf "use 'new %s(...)' to invoke a constructor" type_name)
                 ~code:"E0121" ~span (Printf.sprintf "type '%s' has constructor(s); use 'new %s(...)'" type_name type_name))
      else
        match Sema_ctors.resolve_ctor_call hooks env ~span info args with
        | Error e -> Error e
        | Ok ctor_e ->
          (match inits_opt with None -> Ok ctor_e | Some inits -> Sema_ctors.check_new_inits hooks env ~span info ctor_e inits)
    end else if is_ctor && info.ut_kind <> Ty.KindRecord then
      Error (Diagnostic.error ~hint:(Printf.sprintf "use 'new %s { ... }' to initialize fields" type_name)
               ~code:"E0121" ~span (Printf.sprintf "type '%s' has no constructor; use 'new %s { ... }' to initialize fields" type_name type_name))
    else if (not is_ctor) && info.ut_kind = Ty.KindRecord then
      Error (Diagnostic.error ~hint:(Printf.sprintf "instantiate records with parentheses, e.g. 'new %s(...)'" type_name)
               ~code:"E0121" ~span (Printf.sprintf "record '%s' must be instantiated with parentheses, not '{ ... }'" type_name))
    else
      match resolve_init_args hooks env ~span info args with
      | Error e -> Error e
      | Ok ctor_e ->
        (match inits_opt with None -> Ok ctor_e | Some inits -> Sema_ctors.check_new_inits hooks env ~span info ctor_e inits))
