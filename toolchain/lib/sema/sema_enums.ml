open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let lookup_variant (enum_name : string) (var_name : string) : string option =
  match Hashtbl.find_opt enum_variants enum_name with
  | None -> None
  | Some pairs -> List.assoc_opt var_name pairs

let mk_getter_method ~enum_name ~enum_ty ~span ~mname ~slot_idx ~ret_ty =
  let mangled = Printf.sprintf "__sgm_m_%s_%s" enum_name mname in
  let um : user_method =
    { um_name = mname; um_mangled = mangled; um_vis = Ast.VisPublic;
      um_is_static = false; um_mod = Ast.MModNone; um_params = []; um_param_names = [];
      um_defaults = []; um_ret = ret_ty; um_mutates_this = false }
  in
  let this_e = { Typed_ast.desc = Typed_ast.TExprIdent "this"; ty = enum_ty; span } in
  let field_e = { Typed_ast.desc = Typed_ast.TExprField (this_e, mname, slot_idx); ty = ret_ty; span } in
  let fd : Typed_ast.fun_decl =
    { tf_name = mangled; tf_name_span = span;
      tf_params = [ { tp_name = "this"; tp_ty = enum_ty; tp_mode = Ty.ParamVal } ];
      tf_ret = ret_ty; tf_captures = [];
      tf_body = [ { Typed_ast.desc = Typed_ast.TStmtReturn (Some field_e); span } ] }
  in
  (um, fd)

let check_variant_args hooks env ~span ~enum_name ~ev_name (meta_fields : (string * Ty.t) list) (args : Ast.call_arg list)
    : (Typed_ast.expr list, Diagnostic.t) result =
  let n_meta = List.length meta_fields in
  let meta_arr = Array.of_list meta_fields in
  let slots : Typed_ast.expr option array = Array.make n_meta None in
  let seen_named = ref false and pos_idx = ref 0 in
  let rec loop = function
    | [] -> Ok ()
    | (a : Ast.call_arg) :: rest ->
      if a.arg_mode <> Ast.ArgVal then
        Error (Diagnostic.error ~code:"E0154" ~span:a.arg_value.span "enum metadata arguments cannot use 'ref' or 'out'")
      else
        let idx_res =
          match a.arg_name with
          | None ->
            if !seen_named then Error (Diagnostic.error ~code:"E0002" ~span:a.arg_value.span "positional argument cannot follow a named argument")
            else if !pos_idx >= n_meta then Error (Diagnostic.error ~code:"E0154" ~span:a.arg_value.span (Printf.sprintf "too many metadata arguments for '%s.%s'" enum_name ev_name))
            else let i = !pos_idx in (incr pos_idx; Ok i)
          | Some (nm, nsp) ->
            seen_named := true;
            let rec find i =
              if i >= n_meta then Error (Diagnostic.error ~code:"E0154" ~span:nsp (Printf.sprintf "enum '%s' has no metadata field '%s'" enum_name nm))
              else if fst meta_arr.(i) = nm then
                if Option.is_some slots.(i) then Error (Diagnostic.error ~code:"E0154" ~span:nsp (Printf.sprintf "duplicate metadata argument '%s'" nm))
                else Ok i
              else find (i + 1)
            in
            find 0
        in
        match idx_res with
        | Error e -> Error e
        | Ok i ->
          (match hooks.check_expr env a.arg_value with
           | Error e -> Error e
           | Ok te ->
             let (_, expected_ty) = meta_arr.(i) in
             if not (Ty.is_compatible ~expected:expected_ty ~actual:te.ty) then
               Error (Diagnostic.error ~code:"E0154" ~span:te.span
                        (Printf.sprintf "metadata '%s' of '%s.%s' expects '%s', found '%s'"
                           (fst meta_arr.(i)) enum_name ev_name (Ty.to_string expected_ty) (Ty.to_string te.ty)))
             else (slots.(i) <- Some te; loop rest))
  in
  match loop args with
  | Error e -> Error e
  | Ok () ->
    let rec collect i acc =
      if i >= n_meta then Ok (List.rev acc)
      else match slots.(i) with
        | Some e -> collect (i + 1) (e :: acc)
        | None ->
          Error (Diagnostic.error ~code:"E0154" ~span
                   (Printf.sprintf "missing metadata argument '%s' in '%s.%s'" (fst meta_arr.(i)) enum_name ev_name))
    in
    collect 0 []

let check_enum_decl hooks (env : env) ~(is_top_level : bool) (span : Span.t) (ed : Ast.enum_decl)
    : (Typed_ast.stmt, Diagnostic.t list) result =
  if not is_top_level then
    Error [ Diagnostic.error ~code:"E0002" ~span:ed.ed_name_span (Printf.sprintf "enum '%s' can only be declared at top level" ed.ed_name) ]
  else if Hashtbl.mem user_types ed.ed_name || Hashtbl.mem env ed.ed_name then
    Error [ Diagnostic.error ~code:"E0103" ~span:ed.ed_name_span (Printf.sprintf "name '%s' is already defined in this scope" ed.ed_name) ]
  else
    let under_res =
      match ed.ed_underlying with
      | None -> Ok Ty.Int
      | Some te ->
        (match Sema_types.resolve_type_expr te None with
         | Error e -> Error [ e ]
         | Ok (Ty.Int | Ty.String | Ty.Char as t) -> Ok t
         | Ok other ->
           Error [ Diagnostic.error ~code:"E0154" ~span:(Ast.type_expr_span te)
                     (Printf.sprintf "enum underlying type must be 'int', 'string', or 'char', found '%s'" (Ty.to_string other)) ])
    in
    match under_res with
    | Error es -> Error es
    | Ok under_ty ->
      let seen_meta = Hashtbl.create 4 in
      let meta_errs = ref [] and meta_pairs = ref [] in
      List.iter
        (fun (f : Ast.field_decl) ->
          if Hashtbl.mem seen_meta f.field_name || List.mem f.field_name [ "name"; "ordinal"; "value"; "values" ] then
            meta_errs := Diagnostic.error ~code:"E0103" ~span:f.field_span
                           (Printf.sprintf "invalid or duplicate enum metadata name '%s'" f.field_name) :: !meta_errs
          else begin
            Hashtbl.replace seen_meta f.field_name ();
            match Sema_types.resolve_type_expr f.field_type None with
            | Error e -> meta_errs := e :: !meta_errs
            | Ok fty -> meta_pairs := (f.field_name, fty) :: !meta_pairs
          end)
        ed.ed_meta;
      match List.rev !meta_errs with
      | _ :: _ as es -> Error es
      | [] ->
        let meta_list = List.rev !meta_pairs in
        let enum_ty = Ty.User (Ty.KindEnum, ed.ed_name) in
        let mk_uf name idx ty =
          { uf_name = name; uf_idx = idx; uf_ty = ty; uf_vis = Ast.VisPrivate;
            uf_get = None; uf_set = None; uf_init = None;
            uf_custom_get = None; uf_custom_set = None; uf_custom_init = None;
            uf_has_slot = true; uf_default = None }
        in
        let base_ufields = [ mk_uf "__ordinal" 0 Ty.Int; mk_uf "__value" 1 under_ty; mk_uf "__name" 2 Ty.String ] in
        let meta_ufields = List.mapi (fun i (mn, mty) -> mk_uf mn (3 + i) mty) meta_list in
        let all_ufields = base_ufields @ meta_ufields in
        let tfields = List.map (fun uf -> { Typed_ast.tuf_name = uf.uf_name; tuf_ty = uf.uf_ty; tuf_default = None }) all_ufields in
        let seen_vars = Hashtbl.create 8 and seen_vals = Hashtbl.create 8 in
        let next_int = ref 0L and var_errs = ref [] and var_decls = ref [] and var_names = ref [] in
        List.iteri
          (fun ord (ev : Ast.enum_variant) ->
            if Hashtbl.mem seen_vars ev.ev_name then
              var_errs := Diagnostic.error ~code:"E0103" ~span:ev.ev_span
                            (Printf.sprintf "duplicate variant '%s' in enum '%s'" ev.ev_name ed.ed_name) :: !var_errs
            else begin
              Hashtbl.replace seen_vars ev.ev_name ();
              let val_res =
                match ev.ev_value, under_ty with
                | Some ve, _ ->
                  (match hooks.check_expr env ve with
                   | Error e -> Error e
                   | Ok tve ->
                     if not (Ty.equal tve.ty under_ty) then
                       Error (Diagnostic.error ~code:"E0154" ~span:tve.span
                                (Printf.sprintf "enum variant '%s' value expects '%s', found '%s'"
                                   ev.ev_name (Ty.to_string under_ty) (Ty.to_string tve.ty)))
                     else begin
                       let vkey =
                         match tve.desc with
                         | Typed_ast.TExprInt n -> next_int := Int64.add n 1L; Some ("I:" ^ Int64.to_string n)
                         | Typed_ast.TExprString s -> Some ("S:" ^ s)
                         | Typed_ast.TExprChar c -> Some ("C:" ^ c)
                         | _ -> None
                       in
                       (match vkey with
                        | Some k when Hashtbl.mem seen_vals k ->
                          Error (Diagnostic.error ~code:"E0154" ~span:tve.span (Printf.sprintf "duplicate underlying value in enum '%s'" ed.ed_name))
                        | Some k -> Hashtbl.replace seen_vals k (); Ok tve
                        | None -> Ok tve)
                     end)
                | None, Ty.Int ->
                  let n = !next_int in
                  next_int := Int64.add n 1L;
                  let k = "I:" ^ Int64.to_string n in
                  if Hashtbl.mem seen_vals k then
                    Error (Diagnostic.error ~code:"E0154" ~span:ev.ev_span (Printf.sprintf "duplicate underlying value %Ld in enum '%s'" n ed.ed_name))
                  else (Hashtbl.replace seen_vals k (); Ok { Typed_ast.desc = Typed_ast.TExprInt n; ty = Ty.Int; span = ev.ev_span })
                | None, Ty.String ->
                  let k = "S:" ^ ev.ev_name in
                  if Hashtbl.mem seen_vals k then
                    Error (Diagnostic.error ~code:"E0154" ~span:ev.ev_span (Printf.sprintf "duplicate underlying value '%s' in enum '%s'" ev.ev_name ed.ed_name))
                  else (Hashtbl.replace seen_vals k (); Ok { Typed_ast.desc = Typed_ast.TExprString ev.ev_name; ty = Ty.String; span = ev.ev_span })
                | None, Ty.Char ->
                  Error (Diagnostic.error ~code:"E0154" ~span:ev.ev_span (Printf.sprintf "char enum variant '%s' requires an explicit char value" ev.ev_name))
                | None, _ -> Error (Diagnostic.error ~code:"E0154" ~span:ev.ev_span "unsupported enum underlying type")
              in
              match val_res, check_variant_args hooks env ~span:ev.ev_span ~enum_name:ed.ed_name ~ev_name:ev.ev_name meta_list ev.ev_args with
              | Error e, _ | _, Error e -> var_errs := e :: !var_errs
              | Ok val_e, Ok meta_es ->
                let mangled_v = Printf.sprintf "__sgm_ev_%s_%s" ed.ed_name ev.ev_name in
                let ord_e = { Typed_ast.desc = Typed_ast.TExprInt (Int64.of_int ord); ty = Ty.Int; span = ev.ev_span } in
                let nm_e = { Typed_ast.desc = Typed_ast.TExprString ev.ev_name; ty = Ty.String; span = ev.ev_span } in
                let init_e =
                  { Typed_ast.desc = Typed_ast.TExprStructInit { tsi_name = ed.ed_name; tsi_kind = Ty.KindEnum; tsi_args = [ ord_e; val_e; nm_e ] @ meta_es };
                    ty = enum_ty; span = ev.ev_span }
                in
                let vd = { Typed_ast.desc = Typed_ast.TStmtVarDecl { name = mangled_v; name_span = ev.ev_span; is_const = true; ty = enum_ty; init = init_e; was_default_initialized = false }; span = ev.ev_span } in
                var_decls := vd :: !var_decls;
                var_names := (ev.ev_name, mangled_v) :: !var_names
            end)
          ed.ed_variants;
        match List.rev !var_errs with
        | _ :: _ as es -> Error es
        | [] ->
          let ord_m, ord_fd = mk_getter_method ~enum_name:ed.ed_name ~enum_ty ~span ~mname:"ordinal" ~slot_idx:0 ~ret_ty:Ty.Int in
          let val_m, val_fd = mk_getter_method ~enum_name:ed.ed_name ~enum_ty ~span ~mname:"value" ~slot_idx:1 ~ret_ty:under_ty in
          let nm_m, nm_fd = mk_getter_method ~enum_name:ed.ed_name ~enum_ty ~span ~mname:"name" ~slot_idx:2 ~ret_ty:Ty.String in
          let meta_ms_fds = List.mapi (fun i (mn, mty) -> mk_getter_method ~enum_name:ed.ed_name ~enum_ty ~span ~mname:mn ~slot_idx:(3 + i) ~ret_ty:mty) meta_list in
          let rev_var_names = List.rev !var_names in
          let arr_ty = Ty.Array (enum_ty, List.length rev_var_names) in
          let arr_items = List.map (fun (_, mv) -> Typed_ast.TItemExpr { Typed_ast.desc = Typed_ast.TExprIdent mv; ty = enum_ty; span }) rev_var_names in
          let arr_e = { Typed_ast.desc = Typed_ast.TExprArray arr_items; ty = arr_ty; span } in
          let values_mangled = Printf.sprintf "__sgm_m_%s_values" ed.ed_name in
          let values_um =
            { um_name = "values"; um_mangled = values_mangled; um_vis = Ast.VisPublic;
              um_is_static = true; um_mod = Ast.MModNone; um_params = []; um_param_names = [];
              um_defaults = []; um_ret = arr_ty; um_mutates_this = false }
          in
          let values_fd : Typed_ast.fun_decl =
            { tf_name = values_mangled; tf_name_span = span; tf_params = []; tf_ret = arr_ty; tf_captures = [];
              tf_body = [ { Typed_ast.desc = Typed_ast.TStmtReturn (Some arr_e); span } ] }
          in
          let all_ums = [ ord_m; val_m; nm_m ] @ List.map fst meta_ms_fds @ [ values_um ] in
          let all_fds = [ ord_fd; val_fd; nm_fd ] @ List.map snd meta_ms_fds @ [ values_fd ] in
          let vis = Option.value ~default:Ast.VisPublic ed.ed_vis in
          Hashtbl.replace user_types ed.ed_name
            { ut_kind = Ty.KindEnum; ut_mod = Ast.ModSealed; ut_vis = vis; ut_name = ed.ed_name; ut_span = ed.ed_name_span;
              ut_parent = None; ut_implements = []; ut_fields = all_ufields; ut_ctors = []; ut_methods = all_ums };
          Hashtbl.replace enum_variants ed.ed_name rev_var_names;
          let tud : Typed_ast.user_type_decl =
            { tud_kind = Ty.KindEnum; tud_name = ed.ed_name; tud_span = ed.ed_name_span; tud_parent = None;
              tud_implements = []; tud_fields = tfields; tud_methods = all_fds; tud_vtable = [] }
          in
          let type_stmt = { Typed_ast.desc = Typed_ast.TStmtTypeDecl tud; span } in
          Ok { Typed_ast.desc = Typed_ast.TStmtBlock (type_stmt :: List.rev !var_decls); span }
