open Sigma_common
open Sigma_diagnostics
open Sigma_syntax

(** Lookup the mangled global variable name for an enum variant. *)
val lookup_variant : string -> string -> string option

(** Typecheck an [enum] declaration and lower it to [TStmtTypeDecl] + variant singletons. *)
val check_enum_decl :
  Sema_env.hooks ->
  Sema_env.env ->
  is_top_level:bool ->
  Span.t ->
  Ast.enum_decl ->
  (Typed_ast.stmt, Diagnostic.t list) result
