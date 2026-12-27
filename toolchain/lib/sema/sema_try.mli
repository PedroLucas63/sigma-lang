(** Verificação semântica de exceções ([Exception], [try], [catch], [rethrow], [finally], [throw]). *)

open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

val with_exception_class : Ast.program -> Ast.program

val check_try_stmt :
  hooks ->
  env ->
  string list ref ->
  active_loop list ->
  int ref ->
  Span.t ->
  Ast.stmt list ->
  Ast.exn_handler list ->
  Ast.stmt list option ->
  (Typed_ast.stmt, Diagnostic.t list) result

val check_throw_stmt :
  hooks ->
  env ->
  Span.t ->
  Ast.expr ->
  (Typed_ast.stmt, Diagnostic.t list) result

val check_rethrow_stmt :
  Span.t ->
  (Typed_ast.stmt, Diagnostic.t list) result
