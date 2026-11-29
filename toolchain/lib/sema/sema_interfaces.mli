open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

val type_implements_iface : string -> string -> bool

val resolve_implements_list :
  is_interface:bool -> self_name:string -> Ast.type_expr list -> (string list, Diagnostic.t list) result

val verify_implements :
  span:Span.t -> string -> string list -> user_type_info -> (unit, Diagnostic.t list) result

val find_iface_method : string -> string -> user_method option

val find_iface_field : string -> string -> user_field option

val check_iface_method_call :
  hooks ->
  env ->
  span:Span.t ->
  call_expr:Ast.expr ->
  callee:Ast.expr ->
  Typed_ast.expr ->
  string ->
  string ->
  Ast.call_arg list ->
  (Typed_ast.expr, Diagnostic.t) result option
