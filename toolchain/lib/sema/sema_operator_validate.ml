open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let is_op_name name = String.starts_with ~prefix:"__op_" name

let is_self_type (type_name : string) = function
  | Ty.User (_, n) -> n = type_name
  | _ -> false

let op_arity_kind = function
  | "__op_pos" | "__op_neg" | "__op_inc" | "__op_dec" -> `UnaryStatic
  | "__op_add" | "__op_sub" | "__op_mul" | "__op_div" | "__op_idiv" | "__op_mod" | "__op_pow" -> `BinArithStatic
  | "__op_eq" | "__op_ne" | "__op_lt" | "__op_gt" | "__op_le" | "__op_ge" -> `BinRelStatic
  | "__op_idx_get" -> `IdxGetInst
  | "__op_idx_set" -> `IdxSetInst
  | "__op_add_assign" | "__op_sub_assign" | "__op_mul_assign" | "__op_div_assign"
  | "__op_idiv_assign" | "__op_mod_assign" | "__op_pow_assign" -> `CompoundInst
  | _ -> `Other

let validate_one ~type_name ~kind ~(span : Span.t) (um : user_method) : Diagnostic.t list =
  let errs = ref [] in
  let add msg = errs := Diagnostic.error ~code:"E0156" ~span msg :: !errs in
  if List.exists (fun (p : Ty.fun_param) -> p.pmode <> Ty.ParamVal) um.um_params then
    add "operator parameters cannot use 'ref' or 'out'";
  if um.um_defaults <> [] then
    add "operator parameters cannot have default values";
  let n = List.length um.um_params in
  let has_self = List.exists (fun (p : Ty.fun_param) -> is_self_type type_name p.pty) um.um_params in
  (match op_arity_kind um.um_name with
   | `UnaryStatic ->
     if not um.um_is_static then add "unary operator must be declared 'static'";
     if n <> 1 || not has_self then add (Printf.sprintf "unary operator must take 1 parameter of type '%s'" type_name);
     if um.um_ret = Ty.Void then add "unary operator must declare a non-void return type";
     if (um.um_name = "__op_inc" || um.um_name = "__op_dec") && not (is_self_type type_name um.um_ret) then
       add (Printf.sprintf "'++'/'--' operator must return '%s'" type_name)
   | `BinArithStatic ->
     if not um.um_is_static then add "binary operator must be declared 'static'";
     if n <> 2 then add "binary operator must take 2 parameters";
     if not has_self then add (Printf.sprintf "at least one parameter of binary operator must be of type '%s'" type_name);
     if um.um_ret = Ty.Void then add "binary operator must declare a non-void return type"
   | `BinRelStatic ->
     if not um.um_is_static then add "relational operator must be declared 'static'";
     if n <> 2 then add "relational operator must take 2 parameters";
     if not has_self then add (Printf.sprintf "at least one parameter of relational operator must be of type '%s'" type_name);
     if um.um_ret <> Ty.Bool then add "relational operator must return 'bool'"
   | `IdxGetInst ->
     if um.um_is_static then add "'operator []' must be an instance operator (remove 'static')";
     if n <> 1 then add "'operator []' must take 1 index parameter";
     if um.um_ret = Ty.Void then add "'operator []' must declare a non-void return type"
   | `IdxSetInst ->
     if um.um_is_static then add "'operator []=' must be an instance operator (remove 'static')";
     if kind = Ty.KindRecord then add "'operator []=' cannot be declared on immutable 'record'";
     if n <> 2 then add "'operator []=' must take 2 parameters (index, value)";
     if um.um_ret <> Ty.Void then add "'operator []=' must not declare a return type"
   | `CompoundInst ->
     if um.um_is_static then add "compound assignment operator must be an instance operator (remove 'static')";
     if kind = Ty.KindRecord then add "compound assignment operator cannot be declared on immutable 'record'";
     if n <> 1 then add "compound assignment operator must take 1 parameter";
     if um.um_ret <> Ty.Void then add "compound assignment operator must not declare a return type"
   | `Other -> ());
  List.rev !errs

let validate_operator_sigs ~type_name ~kind (ast_ms : Ast.method_decl list) (ums : user_method list) : Diagnostic.t list =
  List.concat_map
    (fun (m, um) ->
      if is_op_name um.um_name then validate_one ~type_name ~kind ~span:m.Ast.md_fun.fd_name_span um
      else [])
    (List.combine ast_ms ums)
