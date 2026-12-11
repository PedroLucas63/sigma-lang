(** Validação de assinaturas de sobrecarga de operadores (`operator +`, `[]`, etc.). *)

open Sigma_diagnostics
open Sigma_syntax
open Sema_env

val is_op_name : string -> bool

val validate_operator_sigs :
  type_name:string ->
  kind:Ty.user_type_kind ->
  Ast.method_decl list ->
  user_method list ->
  Diagnostic.t list
