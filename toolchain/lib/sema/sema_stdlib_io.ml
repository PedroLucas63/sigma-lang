open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let is_parseable_ty = function
  | Ty.Int | Ty.Float | Ty.Double | Ty.Decimal | Ty.Bool | Ty.Char | Ty.String -> true
  | _ -> false

let validate_mask_literal ~span (mask : string) (num_targets : int) : (unit, Diagnostic.t) result =
  let len = String.length mask in
  let rec scan i count has_auto has_pos prev_was_ph prev_end =
    if i >= len then
      if count = 0 then
        Error
          (Diagnostic.error ~code:"E0108" ~span
             ~hint:"use at least one '{}' or '{0}' placeholder in the input mask"
             "input mask must contain at least one placeholder")
      else Ok ()
    else
      match mask.[i] with
      | '{' ->
        let close_opt = String.index_from_opt mask (i + 1) '}' in
        (match close_opt with
         | None ->
           Error (Diagnostic.error ~code:"E0108" ~span "unclosed '{' in input mask")
         | Some close_idx ->
           if prev_was_ph && i = prev_end then
             Error
               (Diagnostic.error ~code:"E0108" ~span
                  ~hint:"place a delimiter between placeholders, e.g. '\"{} {}\"' or '\"{0}-{1}\"'"
                  "adjacent placeholders in input mask require a literal delimiter")
           else
             let inner = String.sub mask (i + 1) (close_idx - i - 1) in
             if inner = "" then
               if has_pos then
                 Error
                   (Diagnostic.error ~code:"E0108" ~span
                      "cannot mix automatic '{}' and positional '{0}' placeholders in the same input mask")
               else if count >= num_targets then
                 Error
                   (Diagnostic.error ~code:"E0108" ~span
                      (Printf.sprintf "input mask has more placeholders than 'out' arguments (%d)" num_targets))
               else
                 scan (close_idx + 1) (count + 1) true has_pos true (close_idx + 1)
             else
               let is_digits =
                 String.length inner > 0
                 && String.to_seq inner |> Seq.for_all (fun c -> c >= '0' && c <= '9')
               in
               if not is_digits then
                 Error
                   (Diagnostic.error ~code:"E0108" ~span
                      (Printf.sprintf "invalid placeholder '{%s}' in input mask; use '{}' or '{0}', '{1}', ..." inner))
               else if has_auto then
                 Error
                   (Diagnostic.error ~code:"E0108" ~span
                      "cannot mix automatic '{}' and positional '{0}' placeholders in the same input mask")
               else
                 match int_of_string_opt inner with
                 | Some idx when idx >= 0 && idx < num_targets ->
                   scan (close_idx + 1) (count + 1) has_auto true true (close_idx + 1)
                 | _ ->
                   Error
                     (Diagnostic.error ~code:"E0108" ~span
                        (Printf.sprintf "placeholder index '{%s}' out of range for %d 'out' argument(s)"
                           inner num_targets)))
      | '}' ->
        Error (Diagnostic.error ~code:"E0108" ~span "unmatched '}' in input mask")
      | _ ->
        scan (i + 1) count has_auto has_pos false prev_end
  in
  scan 0 0 false false false (-1)

let check_print_call hooks (env : env) (call_expr : Ast.expr) ~(newline : bool) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result =
  let rec loop idx acc = function
    | [] ->
      Ok
        {
          Typed_ast.desc = Typed_ast.TExprIntrinsic (Typed_ast.IntrPrintPack newline, List.rev acc);
          ty = Ty.Void;
          span = call_expr.span;
        }
    | (a : Ast.call_arg) :: rest ->
      if a.arg_mode <> Ast.ArgVal then
        Error
          (Diagnostic.error ~code:"E0116" ~span:a.arg_value.span
             "print/println arguments must be passed by value, not 'ref' or 'out'")
      else
        let eff_expr =
          match a.arg_name with
          | None -> a.arg_value
          | Some (nm, sp) ->
            { Ast.desc = Ast.ExprAssign (Ast.LValIdent (nm, sp), Ast.AssignEq, a.arg_value);
              span = Span.merge sp a.arg_value.span }
        in
        match hooks.check_expr env eff_expr with
        | Error e -> Error e
        | Ok te ->
          if te.ty = Ty.Void then
            Error (Diagnostic.error ~code:"E0113" ~span:te.span "cannot print a 'void' expression")
          else
            let tca =
              {
                Typed_ast.tca_idx = idx;
                tca_mode = Ty.ParamVal;
                tca_expr = te;
                tca_is_out_var = false;
                tca_is_this = false;
              }
            in
            loop (idx + 1) (tca :: acc) rest
  in
  loop 0 [] args

let check_out_target hooks (env : env) (idx : int) (a : Ast.call_arg)
    : (Typed_ast.typed_call_arg, Diagnostic.t) result =
  match a.arg_mode with
  | Ast.ArgVal | Ast.ArgRef ->
    Error
      (Diagnostic.error ~code:"E0116" ~span:a.arg_value.span
         ~hint:"pass an 'out' target, e.g. 'out x' or 'out var x: int'"
         "arguments to 'input'/'prompt' targets must use the 'out' modifier")
  | Ast.ArgOutVar { var_name; var_span; var_type = None } ->
    Error
      (Diagnostic.error ~code:"E0141" ~span:var_span
         (Printf.sprintf "cannot infer type for 'out var %s'; specify 'out var %s: <type>'" var_name var_name))
  | Ast.ArgOutVar { var_name; var_span; var_type = Some te } ->
    (match Sema_types.resolve_type_expr te None with
     | Error e -> Error e
     | Ok ty ->
       if not (is_parseable_ty ty) then
         Error
           (Diagnostic.error ~code:"E0104" ~span:var_span
              (Printf.sprintf "type '%s' is not supported as an 'out' target of 'input'/'prompt'" (Ty.to_string ty)))
       else begin
         if Hashtbl.find_opt env var_name <> None then
           Error
             (Diagnostic.error ~code:"E0103" ~span:var_span
                (Printf.sprintf "redeclaration of variable '%s' in the same scope" var_name))
         else begin
           Hashtbl.replace env var_name
             { ty; decl_span = var_span; is_const = false; const_kind = NotConst; is_ref_param = false; const_int = None };
           Option.iter (fun r -> r := var_name :: !r) !root_scope_ref;
           Option.iter (fun r -> r := var_name :: !r) !current_scope_vars;
           let tex = { Typed_ast.desc = Typed_ast.TExprIdent var_name; ty; span = var_span } in
           Ok { Typed_ast.tca_idx = idx; tca_mode = Ty.ParamOut; tca_expr = tex; tca_is_out_var = true; tca_is_this = false }
         end
       end)
  | Ast.ArgOut ->
    let lval_opt =
      match a.arg_value.desc with
      | Ast.ExprIdent name -> Some (Ast.LValIdent (name, a.arg_value.span))
      | Ast.ExprIndex (t, idx) -> Some (Ast.LValIndex (t, idx, a.arg_value.span))
      | Ast.ExprField (t, f) -> Some (Ast.LValField (t, f, a.arg_value.span))
      | _ -> None
    in
    (match lval_opt with
     | None ->
       Error
         (Diagnostic.error ~code:"E0115" ~span:a.arg_value.span
            "argument for 'out' parameter must be a mutable variable, array element, or field")
     | Some lval ->
       (match hooks.check_lvalue env ~for_op:"out" lval with
        | Error e -> Error e
        | Ok (_tlval, ty, _) ->
          if not (is_parseable_ty ty) then
            Error
              (Diagnostic.error ~code:"E0104" ~span:a.arg_value.span
                 (Printf.sprintf "type '%s' is not supported as an 'out' target of 'input'/'prompt'" (Ty.to_string ty)))
          else
            match hooks.check_expr env a.arg_value with
            | Error e -> Error e
            | Ok tex ->
              Ok { Typed_ast.tca_idx = idx; tca_mode = Ty.ParamOut; tca_expr = tex; tca_is_out_var = false; tca_is_this = false }))

let check_input_call hooks (env : env) (call_expr : Ast.expr) ~(has_prompt : bool) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result =
  let fn_name = if has_prompt then "prompt" else "input" in
  let make_val_arg idx te =
    { Typed_ast.tca_idx = idx; tca_mode = Ty.ParamVal; tca_expr = te; tca_is_out_var = false; tca_is_this = false }
  in
  let prompt_and_rest =
    if not has_prompt then Ok (None, args)
    else
      match args with
      | [] ->
        Error
          (Diagnostic.error ~code:"E0110" ~span:call_expr.span
             ~hint:"use 'prompt(\"message: \", out var x: string)'"
             "'prompt' requires a prompt message string and at least one 'out' argument")
      | p_arg :: rest ->
        if p_arg.arg_mode <> Ast.ArgVal then
          Error (Diagnostic.error ~code:"E0116" ~span:p_arg.arg_value.span "prompt message must be passed by value")
        else
          match hooks.check_expr env p_arg.arg_value with
          | Error e -> Error e
          | Ok tp ->
            if tp.ty <> Ty.String then
              Error
                (Diagnostic.error ~code:"E0104" ~span:tp.span
                   (Printf.sprintf "prompt message must be of type 'string', found '%s'" (Ty.to_string tp.ty)))
            else Ok (Some tp, rest)
  in
  match prompt_and_rest with
  | Error e -> Error e
  | Ok (prompt_opt, rest_args) ->
    let mask_and_targets =
      match rest_args with
      | [] ->
        Error
          (Diagnostic.error ~code:"E0110" ~span:call_expr.span
             ~hint:"use 'read_line()' to read a line without 'out' arguments, or pass 'out var x: T'"
             (Printf.sprintf "'%s' requires at least one 'out' argument" fn_name))
      | first :: tail when first.arg_mode = Ast.ArgVal ->
        (match hooks.check_expr env first.arg_value with
         | Error e -> Error e
         | Ok tmask ->
           if tmask.ty <> Ty.String then
             Error
               (Diagnostic.error ~code:"E0104" ~span:tmask.span
                  ~hint:"pass a string mask (e.g. \"{}/{}\") or use 'out' for target arguments"
                  (Printf.sprintf "mask argument to '%s' must be of type 'string', found '%s'" fn_name (Ty.to_string tmask.ty)))
           else if tail = [] then
             Error
               (Diagnostic.error ~code:"E0110" ~span:call_expr.span
                  (Printf.sprintf "'%s' with a mask requires at least one 'out' argument" fn_name))
           else
             let lit_res =
               match first.arg_value.desc with
               | Ast.ExprString s -> validate_mask_literal ~span:first.arg_value.span s (List.length tail)
               | _ -> Ok ()
             in
             Result.map (fun () -> (Some tmask, tail)) lit_res)
      | _ -> Ok (None, rest_args)
    in
    match mask_and_targets with
    | Error e -> Error e
    | Ok (mask_opt, target_args) ->
      let prefix_tcas =
        (match prompt_opt with Some tp -> [ make_val_arg 0 tp ] | None -> [])
        @ (match mask_opt with Some tm -> [ make_val_arg (if has_prompt then 1 else 0) tm ] | None -> [])
      in
      let start_idx = List.length prefix_tcas in
      let rec check_targets idx acc = function
        | [] ->
          Ok
            {
              Typed_ast.desc =
                Typed_ast.TExprIntrinsic
                  (Typed_ast.IntrInput { has_prompt; has_mask = Option.is_some mask_opt }, prefix_tcas @ List.rev acc);
              ty = Ty.Void;
              span = call_expr.span;
            }
        | a :: rest ->
          (match check_out_target hooks env idx a with
           | Error e -> Error e
           | Ok tca -> check_targets (idx + 1) (tca :: acc) rest)
      in
      check_targets start_idx [] target_args

let check_io_call hooks (env : env) (call_expr : Ast.expr) (name : string) (args : Ast.call_arg list)
    : (Typed_ast.expr, Diagnostic.t) result option =
  match name with
  | "print" -> Some (check_print_call hooks env call_expr ~newline:false args)
  | "println" -> Some (check_print_call hooks env call_expr ~newline:true args)
  | "input" -> Some (check_input_call hooks env call_expr ~has_prompt:false args)
  | "prompt" -> Some (check_input_call hooks env call_expr ~has_prompt:true args)
  | _ -> None
