open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

val validate_mask_literal : span:Span.t -> string -> int -> (unit, Diagnostic.t) result

val check_print_call :
  hooks -> env -> Ast.expr -> newline:bool -> Ast.call_arg list -> (Typed_ast.expr, Diagnostic.t) result

val check_input_call :
  hooks -> env -> Ast.expr -> has_prompt:bool -> Ast.call_arg list -> (Typed_ast.expr, Diagnostic.t) result

val check_io_call :
  hooks -> env -> Ast.expr -> string -> Ast.call_arg list -> (Typed_ast.expr, Diagnostic.t) result option
