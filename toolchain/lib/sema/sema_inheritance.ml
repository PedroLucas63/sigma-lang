open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let rec is_class_subtype_visited visited sub_name base_name =
  if sub_name = base_name then true
  else if List.mem sub_name visited then false
  else
    match Hashtbl.find_opt user_types sub_name with
    | None -> false
    | Some info ->
      (match info.ut_parent with
       | None -> false
       | Some p -> is_class_subtype_visited (sub_name :: visited) p base_name)

let is_class_subtype sub_name base_name =
  is_class_subtype_visited [] sub_name base_name

let () = Ty.class_subtype_hook := is_class_subtype

let resolve_extends_and_implements ~(kind : Ty.user_type_kind) ~(self_name : string) (tes : Ast.type_expr list)
    : (string option * string list, Diagnostic.t list) result =
  let errs = ref [] in
  let parent_opt = ref None in
  let ifaces = ref [] in
  List.iteri
    (fun idx te ->
      let sp = Ast.type_expr_span te in
      match Sema_types.resolve_type_expr te None with
      | Error err -> errs := err :: !errs
      | Ok (Ty.User (Ty.KindClass, cname)) ->
        if kind <> Ty.KindClass then
          errs := Diagnostic.error ~code:"E0150" ~span:sp
                    (Printf.sprintf "type '%s' cannot inherit from class '%s'; only 'class' supports inheritance" self_name cname) :: !errs
        else if idx > 0 || Option.is_some !parent_opt then
          errs := Diagnostic.error ~code:"E0151" ~span:sp
                    (Printf.sprintf "class '%s' cannot inherit from multiple classes ('%s')" self_name cname) :: !errs
        else if cname = self_name || is_class_subtype cname self_name then
          errs := Diagnostic.error ~code:"E0147" ~span:sp
                    (Printf.sprintf "circular class inheritance involving '%s' and '%s'" self_name cname) :: !errs
        else
          (match Hashtbl.find_opt user_types cname with
           | Some pinfo when pinfo.ut_mod = Ast.ModSealed ->
             errs := Diagnostic.error ~code:"E0148" ~span:sp
                       (Printf.sprintf "cannot inherit from sealed class '%s'" cname) :: !errs
           | _ -> parent_opt := Some cname)
      | Ok (Ty.User (Ty.KindInterface, iname)) ->
        if kind = Ty.KindInterface && (iname = self_name || Sema_interfaces.type_implements_iface iname self_name) then
          errs := Diagnostic.error ~code:"E0147" ~span:sp
                    (Printf.sprintf "circular interface inheritance involving '%s' and '%s'" self_name iname) :: !errs
        else if not (List.mem iname !ifaces) then
          ifaces := iname :: !ifaces
      | Ok ty ->
        errs := Diagnostic.error ~code:"E0150" ~span:sp
                  (Printf.sprintf "cannot inherit from non-class/non-interface type '%s'" (Ty.to_string ty)) :: !errs)
    tes;
  match List.rev !errs with
  | _ :: _ as es -> Error es
  | [] -> Ok (!parent_opt, List.rev !ifaces)

let inherit_fields ~(parent_opt : string option) (own_ufields : user_field list) (own_tfields : Typed_ast.user_field_decl list)
    : user_field list * Typed_ast.user_field_decl list =
  match parent_opt with
  | None -> (own_ufields, own_tfields)
  | Some pname ->
    (match Hashtbl.find_opt user_types pname with
     | None -> (own_ufields, own_tfields)
     | Some pinfo ->
       let p_slot_count = List.length (List.filter (fun f -> f.uf_has_slot) pinfo.ut_fields) in
       let shifted_own_u =
         List.map
           (fun f -> if f.uf_has_slot then { f with uf_idx = f.uf_idx + p_slot_count } else f)
           own_ufields
       in
       let p_tfields =
         List.filter_map
           (fun f ->
             if f.uf_has_slot then
               Some { Typed_ast.tuf_name = f.uf_name; tuf_ty = f.uf_ty; tuf_default = f.uf_default }
             else None)
           pinfo.ut_fields
       in
       (pinfo.ut_fields @ shifted_own_u, p_tfields @ own_tfields))

let sig_matches (m1 : user_method) (m2 : user_method) : bool =
  Ty.equal m1.um_ret m2.um_ret
  && List.length m1.um_params = List.length m2.um_params
  && List.for_all2 (fun (p1 : Ty.fun_param) (p2 : Ty.fun_param) -> p1.pmode = p2.pmode && Ty.equal p1.pty p2.pty) m1.um_params m2.um_params

let check_and_merge_methods ~span ~(type_name : string) ~(td_mod : Ast.type_modifier)
    ~(parent_opt : string option) (own_methods : user_method list) : (user_method list, Diagnostic.t list) result =
  let errs = ref [] in
  let parent_methods =
    match parent_opt with
    | None -> []
    | Some pname -> (match Hashtbl.find_opt user_types pname with Some pi -> pi.ut_methods | None -> [])
  in
  List.iter
    (fun (m : user_method) ->
      if m.um_mod = Ast.MModAbstract && td_mod <> Ast.ModAbstract then
        errs := Diagnostic.error ~code:"E0149" ~span
                  (Printf.sprintf "abstract method '%s' can only be declared in an 'abstract class' ('%s')" m.um_name type_name) :: !errs;
      if not m.um_is_static then begin
        let base_opt = List.find_opt (fun bm -> (not bm.um_is_static) && bm.um_name = m.um_name) parent_methods in
        match m.um_mod, base_opt with
        | (Ast.MModOverride | Ast.MModSealedOverride), None ->
          errs := Diagnostic.error ~code:"E0151" ~span
                    (Printf.sprintf "method '%s.%s' marked 'override' has no matching method in base class" type_name m.um_name) :: !errs
        | (Ast.MModOverride | Ast.MModSealedOverride), Some bm ->
          if bm.um_mod <> Ast.MModVirtual && bm.um_mod <> Ast.MModAbstract && bm.um_mod <> Ast.MModOverride then
            errs := Diagnostic.error ~code:"E0148" ~span
                      (Printf.sprintf "cannot override non-virtual or sealed method '%s'" m.um_name) :: !errs
          else if not (sig_matches m bm) then
            errs := Diagnostic.error ~code:"E0151" ~span
                      (Printf.sprintf "override method '%s.%s' signature does not match base method" type_name m.um_name) :: !errs
        | _, Some _ ->
          errs := Diagnostic.error ~code:"E0151" ~span
                    (Printf.sprintf "method '%s.%s' hides inherited method; add 'override' modifier" type_name m.um_name) :: !errs
        | _ -> ()
      end)
    own_methods;
  let own_inst_names = List.filter_map (fun m -> if m.um_is_static then None else Some m.um_name) own_methods in
  let inherited = List.filter (fun bm -> (not bm.um_is_static) && not (List.mem bm.um_name own_inst_names)) parent_methods in
  let merged = inherited @ own_methods in
  if td_mod <> Ast.ModAbstract then
    List.iter
      (fun m ->
        if m.um_mod = Ast.MModAbstract then
          errs := Diagnostic.error ~code:"E0150" ~span
                    (Printf.sprintf "concrete class '%s' must implement inherited abstract method '%s'" type_name m.um_name) :: !errs)
      merged;
  match List.rev !errs with
  | _ :: _ as es -> Error es
  | [] -> Ok merged

let build_vtable (methods : user_method list) : (string * string) list =
  List.filter_map
    (fun (m : user_method) ->
      if m.um_is_static || m.um_mod = Ast.MModAbstract then None
      else Some (m.um_name, m.um_mangled))
    methods

let check_is_expr hooks (env : env) ~span (lhs : Ast.expr) (is_type : Ast.type_expr) (is_bind : (string * Span.t) option) : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env lhs, Sema_types.resolve_type_expr is_type None with
  | Error e, _ | _, Error e -> Error e
  | Ok tlhs, Ok (Ty.User (_, target_name)) ->
    (match tlhs.ty with
     | Ty.User _ ->
       Ok { Typed_ast.desc = Typed_ast.TExprIs { tis_expr = tlhs; tis_target = target_name; tis_bind = Option.map fst is_bind }; ty = Ty.Bool; span }
     | other -> Error (Diagnostic.error ~code:"E0104" ~span (Printf.sprintf "'is' requires a class/interface expression, found '%s'" (Ty.to_string other))))
  | Ok _, Ok other -> Error (Diagnostic.error ~code:"E0104" ~span (Printf.sprintf "'is' target must be a user-defined type, found '%s'" (Ty.to_string other)))

let check_cast_expr hooks (env : env) ~span (cast_type : Ast.type_expr) (expr : Ast.expr)
    : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env expr, Sema_types.resolve_type_expr cast_type None with
  | Error e, _ | _, Error e -> Error e
  | Ok te, Ok (Ty.User (_, target_name) as target_ty) ->
    (match te.ty with
     | Ty.User (_, src_name) ->
       let valid =
         src_name = target_name
         || is_class_subtype src_name target_name
         || is_class_subtype target_name src_name
         || Sema_interfaces.type_implements_iface src_name target_name
         || Sema_interfaces.type_implements_iface target_name src_name
       in
       if not valid then
         Error (Diagnostic.error ~code:"E0104" ~span
                  (Printf.sprintf "cannot cast '%s' to unrelated type '%s'" src_name target_name))
       else
         Ok { Typed_ast.desc = Typed_ast.TExprCast { tcast_expr = te; tcast_target = target_name }; ty = target_ty; span }
     | other ->
       Error (Diagnostic.error ~code:"E0104" ~span
                (Printf.sprintf "cannot cast '%s' to '%s'" (Ty.to_string other) target_name)))
  | Ok _, Ok other ->
    Error (Diagnostic.error ~code:"E0104" ~span
             (Printf.sprintf "cast target must be a user-defined type, found '%s'" (Ty.to_string other)))

let check_super_method_call hooks (env : env) ~span ~call_expr ~(mname : string) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result =
  match !current_type_ctx with
  | None | Some (_, _, true) ->
    Error (Diagnostic.error ~code:"E0152" ~span "'super' can only be used inside an instance method")
  | Some (cur_t, _, false) ->
    (match Hashtbl.find_opt user_types cur_t with
     | Some { ut_parent = Some pname; _ } ->
       (match Hashtbl.find_opt user_types pname with
        | Some pinfo ->
          (match List.find_opt (fun m -> (not m.um_is_static) && m.um_name = mname) pinfo.ut_methods with
           | None ->
             Error (Diagnostic.error ~code:"E0119" ~span (Printf.sprintf "base class '%s' has no method '%s'" pname mname))
           | Some m when m.um_mod = Ast.MModAbstract ->
             Error (Diagnostic.error ~code:"E0152" ~span (Printf.sprintf "cannot call abstract base method '%s.%s' via 'super'" pname mname))
           | Some m ->
             let callee_ty = Ty.Fun (m.um_params, m.um_ret) in
             let callee_e = { Typed_ast.desc = Typed_ast.TExprIdent m.um_mangled; ty = callee_ty; span } in
             (match hooks.check_call env call_expr callee_e m.um_params m.um_ret
                      ({ Ast.desc = Ast.ExprIdent m.um_mangled; span } : Ast.expr) args with
              | Error e -> Error e
              | Ok ({ Typed_ast.desc = Typed_ast.TExprCall { callee = c; args = targs; full }; ty; span = csp } : Typed_ast.expr) ->
                let this_e = { Typed_ast.desc = Typed_ast.TExprIdent "this"; ty = Ty.User (Ty.KindClass, cur_t); span } in
                let this_arg = { Typed_ast.tca_idx = 0; tca_mode = Ty.ParamVal; tca_is_out_var = false; tca_is_this = true; tca_expr = this_e } in
                let shifted = List.map (fun a -> { a with Typed_ast.tca_idx = a.Typed_ast.tca_idx + 1 }) targs in
                Ok { Typed_ast.desc = Typed_ast.TExprCall { callee = c; args = this_arg :: shifted; full }; ty; span = csp }
              | Ok other -> Ok other))
        | None -> Error (Diagnostic.error ~code:"E0152" ~span "base class metadata not found"))
     | _ ->
       Error (Diagnostic.error ~code:"E0152" ~span (Printf.sprintf "type '%s' has no base class for 'super'" cur_t)))

let rec extract_smart_casts (e : Typed_ast.expr) : (string * Ty.t) list =
  match e.desc with
  | Typed_ast.TExprIs { tis_target; tis_bind = Some vname; _ } ->
    (match Hashtbl.find_opt user_types tis_target with
     | Some info -> [ (vname, Ty.User (info.ut_kind, tis_target)) ]
     | None -> [])
  | Typed_ast.TExprBinary (Ast.BinAnd, l, r) ->
    extract_smart_casts l @ extract_smart_casts r
  | _ -> []

let bounded_wildcards : (string, string * [`Extends of string | `Super of string]) Hashtbl.t = Hashtbl.create 8

let register_bounded_wildcard (base_gen : string) (bound : [`Extends of string | `Super of string]) : string =
  let key =
    match bound with
    | `Extends b -> base_gen ^ "?ext?" ^ b
    | `Super s -> base_gen ^ "?sup?" ^ s
  in
  Hashtbl.replace bounded_wildcards key (base_gen, bound);
  key

let split_marker marker s =
  let mlen = String.length marker and slen = String.length s in
  let rec find i =
    if i + mlen > slen then None
    else if String.sub s i mlen = marker then Some (String.sub s 0 i, String.sub s (i + mlen) (slen - i - mlen))
    else find (i + 1)
  in
  find 0

let () =
  Ty.wildcard_compat_hook := (fun ne na ->
    let check_bound base_gen bound =
      let pfx = base_gen ^ "__" in
      if not (String.starts_with ~prefix:pfx na) then false
      else
        let arg_name = String.sub na (String.length pfx) (String.length na - String.length pfx) in
        match bound with
        | `Extends b -> is_class_subtype arg_name b || Sema_interfaces.type_implements_iface arg_name b
        | `Super s -> is_class_subtype s arg_name
    in
    match split_marker "?ext?" ne with
    | Some (base_gen, b) -> check_bound base_gen (`Extends b)
    | None ->
      (match split_marker "?sup?" ne with
       | Some (base_gen, s) -> check_bound base_gen (`Super s)
       | None -> false))

let build_super_ctor_init ~resolve_ctor_call hooks (env : env) ~span ~(info : user_type_info)
    (cargs_opt : Ast.call_arg list option) : (Typed_ast.stmt list * Typed_ast.expr, Diagnostic.t) result =
  let self_ty = Ty.User (info.ut_kind, info.ut_name) in
  match info.ut_parent with
  | None ->
    Error (Diagnostic.error ~code:"E0152" ~span (Printf.sprintf "type '%s' has no base class for 'super'" info.ut_name))
  | Some pname ->
    (match Hashtbl.find_opt user_types pname with
     | None -> Error (Diagnostic.error ~code:"E0152" ~span (Printf.sprintf "base class '%s' not found" pname))
     | Some pinfo ->
       let super_call_res =
         match cargs_opt with
         | Some cargs -> resolve_ctor_call hooks env ~span pinfo cargs
         | None ->
           if pinfo.ut_ctors = [] then
             let p_fargs = List.map (fun f -> match f.uf_default with Some d -> d | None -> Sema_types.default_expr_for_type f.uf_ty span) pinfo.ut_fields in
             Ok { Typed_ast.desc = Typed_ast.TExprStructInit { tsi_name = pname; tsi_kind = pinfo.ut_kind; tsi_args = p_fargs }; ty = Ty.User (pinfo.ut_kind, pname); span }
           else
             resolve_ctor_call hooks env ~span pinfo []
       in
       match super_call_res with
       | Error e -> Error e
       | Ok super_e ->
         let sv_name = "__sgm_super_tmp" in
         let p_ty = Ty.User (pinfo.ut_kind, pname) in
         let sv_decl = { Typed_ast.desc = Typed_ast.TStmtVarDecl { name = sv_name; name_span = span; is_const = true; ty = p_ty; init = super_e; was_default_initialized = false }; span } in
         let sv_ref = { Typed_ast.desc = Typed_ast.TExprIdent sv_name; ty = p_ty; span } in
         let p_slot_count = List.length (List.filter (fun f -> f.uf_has_slot) pinfo.ut_fields) in
         let fargs =
           List.mapi
             (fun i f ->
               if i < p_slot_count then
                 { Typed_ast.desc = Typed_ast.TExprField (sv_ref, f.uf_name, f.uf_idx); ty = f.uf_ty; span }
               else
                 match f.uf_default with Some d -> d | None -> Sema_types.default_expr_for_type f.uf_ty span)
             info.ut_fields
         in
         Ok ([ sv_decl ], { Typed_ast.desc = Typed_ast.TExprStructInit { tsi_name = info.ut_name; tsi_kind = info.ut_kind; tsi_args = fargs }; ty = self_ty; span }))
