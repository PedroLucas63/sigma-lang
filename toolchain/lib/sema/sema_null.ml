open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let make_nullable = function
  | Ty.Nullable _ as t -> t
  | Ty.Null -> Ty.Nullable Ty.Object
  | t -> Ty.Nullable t

let is_nullable = function
  | Ty.Nullable _ | Ty.Null -> true
  | _ -> false

let check_coalesce hooks (env : env) ~span (lhs : Ast.expr) (rhs : Ast.expr)
    : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env lhs, hooks.check_expr env rhs with
  | Error e, _ | _, Error e -> Error e
  | Ok tlhs, Ok trhs ->
    (match tlhs.ty with
     | Ty.Null -> Ok { Typed_ast.desc = Typed_ast.TExprCoalesce (tlhs, trhs); ty = trhs.ty; span }
     | Ty.Nullable inner ->
       if Ty.is_compatible ~expected:inner ~actual:trhs.ty then
         Ok { Typed_ast.desc = Typed_ast.TExprCoalesce (tlhs, trhs); ty = inner; span }
       else if Ty.is_compatible ~expected:(Ty.Nullable inner) ~actual:trhs.ty then
         Ok { Typed_ast.desc = Typed_ast.TExprCoalesce (tlhs, trhs); ty = Ty.Nullable inner; span }
       else if trhs.ty = Ty.Null then
         Ok { Typed_ast.desc = Typed_ast.TExprCoalesce (tlhs, trhs); ty = Ty.Nullable inner; span }
       else
         Error
           (Diagnostic.error ~code:"E0104" ~span
              (Printf.sprintf "incompatible types in '??': '%s' and '%s'"
                 (Ty.to_string tlhs.ty) (Ty.to_string trhs.ty)))
     | other ->
       Error
         (Diagnostic.error ~code:"E0157" ~span
            (Printf.sprintf "left-hand side of '??' must be nullable (T?), found '%s'"
               (Ty.to_string other))))

let check_null_field hooks (env : env) ~span (recv : Ast.expr) (field : string)
    : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env recv with
  | Error e -> Error e
  | Ok trecv ->
    let inner_res =
      match trecv.ty with
      | Ty.Nullable (Ty.User (_, tname)) -> Ok tname
      | Ty.User (_, tname) -> Ok tname
      | other ->
        Error
          (Diagnostic.error ~code:"E0157" ~span
             (Printf.sprintf "operator '?.' requires a nullable or user-defined type, found '%s'"
                (Ty.to_string other)))
    in
    (match inner_res with
     | Error e -> Error e
     | Ok tname ->
       (match Hashtbl.find_opt user_types tname with
        | None ->
          Error (Diagnostic.error ~code:"E0119" ~span (Printf.sprintf "type '%s' not found" tname))
        | Some info ->
          (match List.find_opt (fun f -> f.uf_name = field) info.ut_fields with
           | None ->
             Error
               (Diagnostic.error ~code:"E0119" ~span
                  (Printf.sprintf "type '%s' has no field named '%s'" tname field))
           | Some f ->
             Ok
               {
                 Typed_ast.desc =
                   Typed_ast.TExprNullField
                     { tnf_recv = trecv; tnf_field = field; tnf_idx = f.uf_idx; tnf_elem_ty = f.uf_ty };
                 ty = make_nullable f.uf_ty;
                 span;
               })))

let check_as_expr hooks (env : env) ~span (lhs : Ast.expr) (target_te : Ast.type_expr)
    : (Typed_ast.expr, Diagnostic.t) result =
  match hooks.check_expr env lhs, Sema_types.resolve_type_expr target_te None with
  | Error e, _ | _, Error e -> Error e
  | Ok tlhs, Ok target_ty ->
    if target_ty = Ty.Void then
      Error (Diagnostic.error ~code:"E0113" ~span "cannot safe-cast to 'void'")
    else
      let target_name =
        match target_ty with
        | Ty.Nullable inner -> Ty.to_string inner
        | t -> Ty.to_string t
      in
      Ok
        {
          Typed_ast.desc = Typed_ast.TExprAs { tas_expr = tlhs; tas_target = target_name };
          ty = make_nullable target_ty;
          span;
        }

let rec extract_null_narrowings (env : env) (cond : Typed_ast.expr)
    : (string * Ty.t) list * (string * Ty.t) list =
  let extract_single op (a : Typed_ast.expr) (b : Typed_ast.expr) =
    let var_opt =
      match a.Typed_ast.desc, b.Typed_ast.desc with
      | Typed_ast.TExprIdent name, Typed_ast.TExprNull -> Some name
      | Typed_ast.TExprNull, Typed_ast.TExprIdent name -> Some name
      | _ -> None
    in
    match var_opt with
    | None -> ([], [])
    | Some name ->
      (match Hashtbl.find_opt env name with
       | Some info ->
         (match info.ty with
          | Ty.Nullable inner ->
            if op = Ast.BinNe then ([ (name, inner) ], [])
            else ([], [ (name, inner) ])
          | _ -> ([], []))
       | None -> ([], []))
  in
  match cond.desc with
  | Typed_ast.TExprBinary (Ast.BinNe, a, b) -> extract_single Ast.BinNe a b
  | Typed_ast.TExprBinary (Ast.BinEq, a, b) -> extract_single Ast.BinEq a b
  | Typed_ast.TExprBinary (Ast.BinAnd, l, r) ->
    let tl, _ = extract_null_narrowings env l in
    let tr, _ = extract_null_narrowings env r in
    (tl @ tr, [])
  | _ -> ([], [])

let params_differ_only_by_nullability (p1 : Ty.fun_param list) (p2 : Ty.fun_param list) : bool =
  let strip = function Ty.Nullable t -> t | t -> t in
  List.length p1 = List.length p2
  && List.for_all2
       (fun (a : Ty.fun_param) (b : Ty.fun_param) -> a.pmode = b.pmode && Ty.equal (strip a.pty) (strip b.pty))
       p1 p2
