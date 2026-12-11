open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let rec type_implements_iface_visited (visited : string list) (cname : string) (target_iface : string) : bool =
  if cname = target_iface then true
  else if List.mem cname visited then false
  else
    match Hashtbl.find_opt user_types cname with
    | None -> false
    | Some info ->
      List.exists
        (fun parent -> type_implements_iface_visited (cname :: visited) parent target_iface)
        info.ut_implements

let type_implements_iface (cname : string) (target_iface : string) : bool =
  type_implements_iface_visited [] cname target_iface

let () = Ty.iface_implements_hook := type_implements_iface

let resolve_implements_list ~(is_interface : bool) ~(self_name : string) (tes : Ast.type_expr list)
    : (string list, Diagnostic.t list) result =
  let errs = ref [] in
  let names = ref [] in
  List.iter
    (fun te ->
      let sp = Ast.type_expr_span te in
      match Sema_types.resolve_type_expr te None with
      | Error err -> errs := err :: !errs
      | Ok (Ty.User (Ty.KindInterface, iname)) ->
        if is_interface && (iname = self_name || type_implements_iface iname self_name) then
          errs :=
            Diagnostic.error ~code:"E0147" ~span:sp
              (Printf.sprintf "circular interface inheritance involving '%s' and '%s'" self_name iname)
            :: !errs
        else if not (List.mem iname !names) then
          names := iname :: !names
      | Ok ty ->
        let msg =
          if is_interface then
            Printf.sprintf "interface '%s' can only inherit from interfaces, found '%s'" self_name (Ty.to_string ty)
          else
            Printf.sprintf "type '%s' cannot implement non-interface type '%s'" self_name (Ty.to_string ty)
        in
        errs := Diagnostic.error ~code:"E0147" ~span:sp msg :: !errs)
    tes;
  match List.rev !errs with
  | [] -> Ok (List.rev !names)
  | es -> Error es

let collect_iface_requirements (implements : string list) : user_field list * user_method list =
  let visited = Hashtbl.create 8 in
  let fields = ref [] in
  let methods = ref [] in
  let rec walk name =
    if not (Hashtbl.mem visited name) then begin
      Hashtbl.replace visited name ();
      match Hashtbl.find_opt user_types name with
      | None -> ()
      | Some info when info.ut_kind = Ty.KindInterface ->
        List.iter walk info.ut_implements;
        List.iter
          (fun (f : user_field) ->
            if not (List.exists (fun (e : user_field) -> e.uf_name = f.uf_name) !fields) then
              fields := f :: !fields)
          info.ut_fields;
        List.iter
          (fun (m : user_method) ->
            if not (List.exists (fun (e : user_method) -> e.um_name = m.um_name && Sema_overload.params_sig_equal e.um_params m.um_params) !methods) then
              methods := m :: !methods)
          info.ut_methods
      | Some _ -> ()
    end
  in
  List.iter walk implements;
  (List.rev !fields, List.rev !methods)

let params_equal (p1 : Ty.fun_param list) (p2 : Ty.fun_param list) : bool =
  List.length p1 = List.length p2
  && List.for_all2 (fun a b -> a.Ty.pmode = b.Ty.pmode && Ty.equal a.Ty.pty b.Ty.pty) p1 p2

let verify_implements ~span (type_name : string) (implements : string list) (info : user_type_info)
    : (unit, Diagnostic.t list) result =
  if implements = [] then Ok ()
  else
    let req_fields, req_methods = collect_iface_requirements implements in
    let errs = ref [] in
    List.iter
      (fun (rm : user_method) ->
        match List.find_opt (fun (cm : user_method) -> cm.um_name = rm.um_name && not cm.um_is_static && params_equal cm.um_params rm.um_params) info.ut_methods with
        | None ->
          let msg =
            if List.exists (fun (cm : user_method) -> cm.um_name = rm.um_name && not cm.um_is_static) info.ut_methods then
              Printf.sprintf "method '%s.%s' has an incompatible signature for the implemented interface" type_name rm.um_name
            else
              Printf.sprintf "type '%s' does not implement interface method '%s'" type_name rm.um_name
          in
          errs := Diagnostic.error ~code:"E0145" ~span msg :: !errs
        | Some cm ->
          if cm.um_vis <> Ast.VisPublic then
            errs :=
              Diagnostic.error ~code:"E0145" ~span
                (Printf.sprintf "interface method '%s.%s' must be 'public'" type_name rm.um_name)
              :: !errs
          else if not (Ty.equal cm.um_ret rm.um_ret) then
            errs :=
              Diagnostic.error ~code:"E0145" ~span
                (Printf.sprintf "method '%s.%s' has an incompatible return type for the implemented interface" type_name rm.um_name)
              :: !errs)
      req_methods;
    List.iter
      (fun (rf : user_field) ->
        match List.find_opt (fun (cf : user_field) -> cf.uf_name = rf.uf_name) info.ut_fields with
        | None ->
          errs :=
            Diagnostic.error ~code:"E0145" ~span
              (Printf.sprintf "type '%s' does not implement interface property '%s'" type_name rf.uf_name)
            :: !errs
        | Some cf ->
          if not (Ty.equal cf.uf_ty rf.uf_ty) then
            errs :=
              Diagnostic.error ~code:"E0145" ~span
                (Printf.sprintf "property '%s.%s' has type '%s', expected '%s'"
                   type_name rf.uf_name (Ty.to_string cf.uf_ty) (Ty.to_string rf.uf_ty))
              :: !errs
          else begin
            if rf.uf_get <> None && cf.uf_get <> Some Ast.VisPublic then
              errs :=
                Diagnostic.error ~code:"E0145" ~span
                  (Printf.sprintf "property '%s.%s' must provide a 'public' getter" type_name rf.uf_name)
                :: !errs;
            if rf.uf_set <> None && cf.uf_set <> Some Ast.VisPublic then
              errs :=
                Diagnostic.error ~code:"E0145" ~span
                  (Printf.sprintf "property '%s.%s' must provide a 'public' setter" type_name rf.uf_name)
                :: !errs;
            if rf.uf_init <> None && cf.uf_init <> Some Ast.VisPublic && cf.uf_set <> Some Ast.VisPublic then
              errs :=
                Diagnostic.error ~code:"E0145" ~span
                  (Printf.sprintf "property '%s.%s' must provide a 'public' init or set accessor" type_name rf.uf_name)
                :: !errs
          end)
      req_fields;
    match List.rev !errs with
    | [] -> Ok ()
    | es -> Error es

let find_iface_methods (iface_name : string) (mname : string) : user_method list =
  let _, methods = collect_iface_requirements [ iface_name ] in
  List.filter (fun (m : user_method) -> m.um_name = mname) methods

let find_iface_method (iface_name : string) (mname : string) : user_method option =
  match find_iface_methods iface_name mname with m :: _ -> Some m | [] -> None

let find_iface_field (iface_name : string) (fname : string) : user_field option =
  let fields, _ = collect_iface_requirements [ iface_name ] in
  List.find_opt (fun (f : user_field) -> f.uf_name = fname) fields

let check_iface_method_call hooks (env : env) ~span ~call_expr ~(callee : Ast.expr) (tbase : Typed_ast.expr)
    (iface_name : string) (mname : string) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result option =
  match find_iface_methods iface_name mname with
  | [] ->
    Some
      (Error
         (Diagnostic.error ~code:"E0119" ~span
            (Printf.sprintf "interface '%s' has no method named '%s'" iface_name mname)))
  | ms ->
    Some
      (match Sema_overload.resolve_method hooks env ~span ~mname ms args with
       | Error e -> Error e
       | Ok m ->
         let synth_callee =
           { Typed_ast.desc = Typed_ast.TExprIdent m.um_mangled;
             ty = Ty.Fun (m.um_params, m.um_ret); span = callee.Ast.span }
         in
         register_expr_call_meta callee.span m.um_param_names m.um_defaults;
         match hooks.check_call env call_expr synth_callee m.um_params m.um_ret callee args with
         | Error e -> Error e
         | Ok ({ Typed_ast.desc = Typed_ast.TExprCall { args = targs; _ }; ty; span = csp } : Typed_ast.expr) ->
           let dkey = Sema_overload.method_dispatch_key mname m.um_params in
           Ok
             { Typed_ast.desc =
                 Typed_ast.TExprIfaceCall
                   { tic_recv = tbase; tic_iface = iface_name; tic_method = dkey; tic_args = targs };
               ty; span = csp }
         | Ok other -> Ok other)
