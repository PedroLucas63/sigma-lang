open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let sanitize_ident (s : string) : string =
  String.map (fun c -> if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') then c else '_') s

let rec ty_mangle (t : Ty.t) : string =
  match t with
  | Ty.Int -> "i"
  | Ty.Float -> "f"
  | Ty.Double -> "d"
  | Ty.Decimal -> "m"
  | Ty.Object -> "O"
  | Ty.Bool -> "b"
  | Ty.Char -> "c"
  | Ty.String -> "s"
  | Ty.Void -> "v"
  | Ty.Tuple ts -> "T" ^ string_of_int (List.length ts) ^ "_" ^ String.concat "_" (List.map ty_mangle ts)
  | Ty.Array (et, n) -> "A" ^ string_of_int n ^ "_" ^ ty_mangle et
  | Ty.DynArray et -> "D_" ^ ty_mangle et
  | Ty.User (_, name) -> "U_" ^ sanitize_ident name
  | Ty.WildcardUser (_, name) -> "W_" ^ sanitize_ident name
  | Ty.Fun (ps, r) ->
    "F" ^ string_of_int (List.length ps) ^ "_" ^ String.concat "_" (List.map (fun p -> ty_mangle p.Ty.pty) ps) ^ "_R_" ^ ty_mangle r

let mode_tag = function
  | Ty.ParamVal -> "v"
  | Ty.ParamRef -> "r"
  | Ty.ParamOut -> "o"

let sig_key (params : Ty.fun_param list) : string =
  if params = [] then "void"
  else String.concat "_" (List.map (fun (p : Ty.fun_param) -> mode_tag p.pmode ^ ty_mangle p.pty) params)

let method_dispatch_key (mname : string) (params : Ty.fun_param list) : string =
  if String.starts_with ~prefix:"__sgm_prop_" mname then mname
  else mname ^ "__" ^ sig_key params

let method_mangled (type_name : string) (mname : string) (params : Ty.fun_param list) : string =
  Printf.sprintf "__sgm_m_%s_%s" type_name (method_dispatch_key mname params)

let params_sig_equal (ps1 : Ty.fun_param list) (ps2 : Ty.fun_param list) : bool =
  List.length ps1 = List.length ps2
  && List.for_all2 (fun (p1 : Ty.fun_param) (p2 : Ty.fun_param) -> p1.pmode = p2.pmode && Ty.equal p1.pty p2.pty) ps1 ps2

let mode_conflicts (m1 : Ty.param_mode) (m2 : Ty.param_mode) : bool =
  (m1 = Ty.ParamVal) = (m2 = Ty.ParamVal)

(* Prepared for #27 (Null Safety): T vs T? will also be treated as conflicting here. *)
let types_conflict (t1 : Ty.t) (t2 : Ty.t) : bool =
  Ty.equal t1 t2

let rec take_n n lst =
  if n <= 0 then []
  else match lst with [] -> [] | x :: xs -> x :: take_n (n - 1) xs

let check_pair_conflict ~span ~name ((ps1 : Ty.fun_param list), (defs1 : (int * Typed_ast.expr) list))
    ((ps2 : Ty.fun_param list), (defs2 : (int * Typed_ast.expr) list)) : Diagnostic.t option =
  let n1 = List.length ps1 in
  let n2 = List.length ps2 in
  let pair_conflict (p1 : Ty.fun_param) (p2 : Ty.fun_param) =
    types_conflict p1.pty p2.pty && mode_conflicts p1.pmode p2.pmode
  in
  if n1 = n2 && List.for_all2 pair_conflict ps1 ps2 then
    Some
      (Diagnostic.error ~code:"E0103" ~span
         (Printf.sprintf "conflicting overload for '%s' with equivalent parameter types" name))
  else if defs1 <> [] || defs2 <> [] then
    let req1 = n1 - List.length defs1 in
    let req2 = n2 - List.length defs2 in
    let k = max req1 req2 in
    if k <= min n1 n2 && List.for_all2 pair_conflict (take_n k ps1) (take_n k ps2) then
      Some
        (Diagnostic.error ~code:"E0155" ~span
           ~hint:"keep only the overload with default parameter values"
           (Printf.sprintf "ambiguous overload for '%s': both overloads can be called with %d argument(s) due to default parameters" name k))
    else None
  else None

type 'a candidate = {
  c_params : Ty.fun_param list;
  c_names : string list;
  c_defaults : (int * Typed_ast.expr) list;
  c_payload : 'a;
}

let mode_matches (pmode : Ty.param_mode) (amode : Ast.arg_mode) : bool =
  match pmode, amode with
  | Ty.ParamVal, Ast.ArgVal -> true
  | Ty.ParamRef, Ast.ArgRef -> true
  | Ty.ParamOut, (Ast.ArgOut | Ast.ArgOutVar _) -> true
  | _ -> false

let score_candidate (c : 'a candidate) (eval_args : ( (string * Span.t) option * Ast.arg_mode * Ty.t option ) list) : (int * int) option =
  let n = List.length c.c_params in
  let ptys = Array.of_list c.c_params in
  let used = Array.make (max n 1) false in
  let next_pos = ref 0 in
  let seen_named = ref false in
  let score = ref 0 in
  let ok = ref true in
  List.iter
    (fun (arg_name, amode, aty_opt) ->
      if !ok then
        let idx_opt =
          match arg_name with
          | None ->
            if !seen_named then None
            else (let i = !next_pos in incr next_pos; if i < n then Some i else None)
          | Some (nm, _) ->
            seen_named := true;
            let rec find i = function
              | [] -> None
              | x :: xs -> if x = nm then Some i else find (i + 1) xs
            in
            find 0 c.c_names
        in
        match idx_opt with
        | None -> ok := false
        | Some i ->
          if used.(i) || not (mode_matches ptys.(i).pmode amode) then ok := false
          else begin
            used.(i) <- true;
            match aty_opt with
            | None -> score := !score + 1
            | Some aty ->
              if Ty.equal ptys.(i).pty aty then score := !score + 2
              else if Ty.is_compatible ~expected:ptys.(i).pty ~actual:aty then score := !score + 1
              else ok := false
          end)
    eval_args;
  if not !ok then None
  else
    let unused = List.filter (fun i -> not used.(i)) (List.init n Fun.id) in
    if List.for_all (fun i -> List.mem_assoc i c.c_defaults) unused then
      Some (!score, -(List.length unused))
    else None

let resolve_candidates hooks (env : env) ~span ~name (cands : 'a candidate list) (args : Ast.call_arg list)
    : ('a candidate, Diagnostic.t) result =
  let rec eval acc = function
    | [] -> Ok (List.rev acc)
    | (a : Ast.call_arg) :: rest ->
      (match a.arg_mode with
       | Ast.ArgOutVar { var_type = None; _ } ->
         eval ((a.arg_name, a.arg_mode, None) :: acc) rest
       | Ast.ArgOutVar { var_type = Some te; _ } ->
         (match Sema_types.resolve_type_expr te None with
          | Error e -> Error e
          | Ok ty -> eval ((a.arg_name, a.arg_mode, Some ty) :: acc) rest)
       | Ast.ArgVal | Ast.ArgRef | Ast.ArgOut ->
         (match hooks.check_expr env a.arg_value with
          | Error e -> Error e
          | Ok te -> eval ((a.arg_name, a.arg_mode, Some te.ty) :: acc) rest))
  in
  match eval [] args with
  | Error e -> Error e
  | Ok eval_args ->
    let scored =
      List.filter_map
        (fun c -> Option.map (fun sc -> (sc, c)) (score_candidate c eval_args))
        cands
    in
    match scored with
    | [] ->
      Error (Diagnostic.error ~code:"E0110" ~span
               (Printf.sprintf "no overload of '%s' matches the provided arguments" name))
    | _ ->
      let best_sc = List.fold_left (fun acc (sc, _) -> max acc sc) (fst (List.hd scored)) scored in
      let best = List.filter_map (fun (sc, c) -> if sc = best_sc then Some c else None) scored in
      (match best with
       | [ c ] -> Ok c
       | _ ->
         Error (Diagnostic.error ~code:"E0155" ~span
                  (Printf.sprintf "ambiguous call to overloaded '%s'" name)))

let resolve_method hooks (env : env) ~span ~(mname : string) (methods : user_method list)
    (args : Ast.call_arg list) : (user_method, Diagnostic.t) result =
  match methods with
  | [ m ] -> Ok m
  | _ ->
    let cands =
      List.map
        (fun (m : user_method) ->
          { c_params = m.um_params; c_names = m.um_param_names; c_defaults = m.um_defaults; c_payload = m })
        methods
    in
    Result.map (fun c -> c.c_payload) (resolve_candidates hooks env ~span ~name:mname cands args)

let check_method_list_conflicts (methods : Ast.method_decl list) (umethods : user_method list) : Diagnostic.t list =
  let errs = ref [] in
  let items = List.combine methods umethods in
  let rec check_rest = function
    | [] -> ()
    | (_, um1) :: rest ->
      List.iter
        (fun ((m2 : Ast.method_decl), (um2 : user_method)) ->
          if um1.um_name = um2.um_name && um1.um_is_static = um2.um_is_static then
            match check_pair_conflict ~span:m2.md_fun.fd_name_span ~name:um2.um_name
                    (um1.um_params, um1.um_defaults) (um2.um_params, um2.um_defaults) with
            | Some e -> errs := e :: !errs
            | None -> ())
        rest;
      check_rest rest
  in
  check_rest items;
  List.rev !errs

let resolve_fun_overload hooks (env : env) ~span ~(name : string) (fos : fun_overload list)
    (args : Ast.call_arg list) : (fun_overload, Diagnostic.t) result =
  let cands =
    List.map
      (fun (fo : fun_overload) ->
        { c_params = fo.fo_params; c_names = fo.fo_param_names; c_defaults = fo.fo_defaults; c_payload = fo })
      fos
  in
  Result.map (fun c -> c.c_payload) (resolve_candidates hooks env ~span ~name cands args)

let check_static_method_call hooks (env : env) ~span ~call_expr ~(callee : Ast.expr)
    (info : user_type_info) (mname : string) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result option =
  let static_ms = List.filter (fun m -> m.um_name = mname && m.um_is_static) info.ut_methods in
  if static_ms = [] then None
  else Some
    (match resolve_method hooks env ~span ~mname static_ms args with
     | Error e -> Error e
     | Ok m when not (is_vis_accessible_in_type info.ut_name m.um_vis) ->
       Error (Diagnostic.error ~code:"E0124" ~span
                (Printf.sprintf "cannot call %s static method '%s' of '%s'" (vis_to_string m.um_vis) mname info.ut_name))
     | Ok m ->
       let synth = { Typed_ast.desc = Typed_ast.TExprIdent m.um_mangled; ty = Ty.Fun (m.um_params, m.um_ret); span = callee.span } in
       register_expr_call_meta callee.span m.um_param_names m.um_defaults;
       hooks.check_call env call_expr synth m.um_params m.um_ret callee args)

let check_inherited_conflicts ~span (own_inst : user_method list) (inherited : user_method list) : Diagnostic.t list =
  let errs = ref [] in
  List.iter
    (fun (om : user_method) ->
      List.iter
        (fun (bm : user_method) ->
          if om.um_name = bm.um_name then
            Option.iter (fun e -> errs := e :: !errs)
              (check_pair_conflict ~span ~name:om.um_name (om.um_params, om.um_defaults) (bm.um_params, bm.um_defaults)))
        inherited)
    own_inst;
  List.rev !errs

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
          let base_ms = List.filter (fun m -> (not m.um_is_static) && m.um_name = mname) pinfo.ut_methods in
          if base_ms = [] then
            Error (Diagnostic.error ~code:"E0119" ~span (Printf.sprintf "base class '%s' has no method '%s'" pname mname))
          else
            (match resolve_method hooks env ~span ~mname base_ms args with
             | Error e -> Error e
             | Ok m when m.um_mod = Ast.MModAbstract ->
               Error (Diagnostic.error ~code:"E0152" ~span (Printf.sprintf "cannot call abstract base method '%s.%s' via 'super'" pname mname))
             | Ok m ->
               let callee_e = { Typed_ast.desc = Typed_ast.TExprIdent m.um_mangled; ty = Ty.Fun (m.um_params, m.um_ret); span } in
               register_expr_call_meta span m.um_param_names m.um_defaults;
               (match hooks.check_call env call_expr callee_e m.um_params m.um_ret ({ Ast.desc = Ast.ExprIdent m.um_mangled; span } : Ast.expr) args with
                | Error e -> Error e
                | Ok ({ Typed_ast.desc = Typed_ast.TExprCall { callee = c; args = targs; full }; ty; span = csp } : Typed_ast.expr) ->
                  let this_e = { Typed_ast.desc = Typed_ast.TExprIdent "self"; ty = Ty.User (Ty.KindClass, cur_t); span } in
                  let this_arg = { Typed_ast.tca_idx = 0; tca_mode = Ty.ParamVal; tca_is_out_var = false; tca_is_this = true; tca_expr = this_e } in
                  let shifted = List.map (fun a -> { a with Typed_ast.tca_idx = a.Typed_ast.tca_idx + 1 }) targs in
                  Ok { Typed_ast.desc = Typed_ast.TExprCall { callee = c; args = this_arg :: shifted; full }; ty; span = csp }
                | Ok other -> Ok other))
        | None -> Error (Diagnostic.error ~code:"E0152" ~span "base class metadata not found"))
     | _ -> Error (Diagnostic.error ~code:"E0152" ~span (Printf.sprintf "type '%s' has no base class for 'super'" cur_t)))
