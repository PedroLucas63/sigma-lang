open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let vtable_key_for_name = function
  | "toString" -> Some "toString()"
  | "equals" -> Some "equals(object)"
  | "hash" -> Some "hash()"
  | _ -> None

let check_object_override ~span ~(type_name : string) (m : user_method) : (unit, Diagnostic.t) result option =
  if m.um_is_static then None
  else
    match m.um_name with
    | "toString" ->
      if m.um_params = [] && Ty.equal m.um_ret Ty.String then Some (Ok ())
      else
        Some
          (Error
             (Diagnostic.error ~code:"E0149" ~span
                (Printf.sprintf "override '%s.toString' must have signature '(): str'" type_name)))
    | "equals" ->
      (match m.um_params with
       | [ { pty = Ty.Object; pmode = Ty.ParamVal } ] when Ty.equal m.um_ret Ty.Bool -> Some (Ok ())
       | _ ->
         Some
           (Error
              (Diagnostic.error ~code:"E0149" ~span
                 (Printf.sprintf "override '%s.equals' must have signature '(other: object): bool'" type_name))))
    | "hash" ->
      if m.um_params = [] && Ty.equal m.um_ret Ty.Int then Some (Ok ())
      else
        Some
          (Error
             (Diagnostic.error ~code:"E0149" ~span
                (Printf.sprintf "override '%s.hash' must have signature '(): int'" type_name)))
    | _ -> None

let try_check_object_call hooks (env : env) ~span (base : Ast.expr) (mname : string) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result option =
  match mname with
  | "toString" | "hash" | "equals" ->
    (match hooks.check_expr env base with
     | Error err -> Some (Error err)
     | Ok tbase when tbase.ty = Ty.Void ->
       Some (Error (Diagnostic.error ~code:"E0113" ~span "cannot call object method on 'void'"))
     | Ok tbase ->
       (match mname, args with
        | "toString", [] ->
          Some (Ok { Typed_ast.desc = Typed_ast.TExprObjCall { toc_kind = `ToString; toc_recv = tbase; toc_arg = None }; ty = Ty.String; span })
        | "toString", _ ->
          Some (Error (Diagnostic.error ~code:"E0114" ~span "'toString()' expects 0 arguments"))
        | "hash", [] ->
          Some (Ok { Typed_ast.desc = Typed_ast.TExprObjCall { toc_kind = `Hash; toc_recv = tbase; toc_arg = None }; ty = Ty.Int; span })
        | "hash", _ ->
          Some (Error (Diagnostic.error ~code:"E0114" ~span "'hash()' expects 0 arguments"))
        | "equals", [ { Ast.arg_mode = Ast.ArgVal; arg_value = aexpr; _ } ] ->
          (match hooks.check_expr env aexpr with
           | Error err -> Some (Error err)
           | Ok targ when targ.ty = Ty.Void ->
             Some (Error (Diagnostic.error ~code:"E0113" ~span "argument to 'equals' cannot be 'void'"))
           | Ok targ ->
             Some (Ok { Typed_ast.desc = Typed_ast.TExprObjCall { toc_kind = `Equals; toc_recv = tbase; toc_arg = Some targ }; ty = Ty.Bool; span }))
        | "equals", _ ->
          Some (Error (Diagnostic.error ~code:"E0114" ~span "'equals(other: object)' expects 1 value argument"))
        | _ -> None))
  | _ -> None
