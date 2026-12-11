open Sigma_common
open Sigma_diagnostics
open Sigma_syntax

(** Lookup a user type by exact or enclosing-scope short name. *)
val lookup_user_type : string -> Sema_env.user_type_info option

(** Lookup a generic type declaration by exact or enclosing-scope short name. *)
val lookup_generic_type : string -> Ast.type_decl option

(** Verify visibility access for a nested type from the current type context. *)
val check_type_access : span:Span.t -> Sema_env.user_type_info -> (unit, Diagnostic.t) result

(** Extract a dotted type/module path from an expression if its root is not a local variable. *)
val type_path_of_expr : Sema_env.env -> Ast.expr -> string option

(** Pre-register nested type stubs and check name collisions with [seen_members]. *)
val preregister_nested :
  outer_td:Ast.type_decl ->
  seen_members:(string, unit) Hashtbl.t ->
  (Ast.type_decl list, Diagnostic.t list) result

(** Check pre-registered nested type declarations under [outer_td]'s context. *)
val check_registered_nested :
  check_type_decl:(Sema_env.hooks -> Sema_env.env -> is_top_level:bool -> Span.t -> Ast.type_decl -> (Typed_ast.stmt, Diagnostic.t list) result) ->
  check_enum_decl:(Sema_env.hooks -> Sema_env.env -> is_top_level:bool -> Span.t -> Ast.enum_decl -> (Typed_ast.stmt, Diagnostic.t list) result) ->
  Sema_env.hooks ->
  Sema_env.env ->
  outer_td:Ast.type_decl ->
  outer_kind:Ty.user_type_kind ->
  Ast.type_decl list ->
  (Typed_ast.stmt list, Diagnostic.t list) result

(** Wrap nested type statements together with the enclosing [TStmtTypeDecl]. *)
val wrap_with_nested : span:Span.t -> Typed_ast.stmt list -> Typed_ast.stmt -> Typed_ast.stmt

(** Flatten top-level [TStmtBlock] wrappers produced by nested type declarations. *)
val flatten_top_type_blocks : Typed_ast.stmt list -> Typed_ast.stmt list
