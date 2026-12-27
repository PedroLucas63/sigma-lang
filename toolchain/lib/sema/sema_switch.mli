(** Verificação semântica e desugaring de [switch] (statement e expressão). *)

open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

val check_switch_stmt :
  hooks ->
  env ->
  string list ref ->
  active_loop list ->
  int ref ->
  Span.t ->
  Ast.expr ->
  Ast.switch_arm list ->
  (Typed_ast.stmt, Diagnostic.t list) result

val check_switch_expr :
  hooks ->
  env ->
  Span.t ->
  Ast.expr ->
  Ast.switch_earm list ->
  (Typed_ast.expr, Diagnostic.t) result
