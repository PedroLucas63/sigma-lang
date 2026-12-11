open Sigma_common
open Sigma_diagnostics
open Sigma_syntax

(** Returns [true] if class [sub_name] inherits directly or transitively from [base_name]. *)
val is_class_subtype : string -> string -> bool

(** Resolve optional single base class and implemented interfaces for a type declaration. *)
val resolve_extends_and_implements :
  kind:Ty.user_type_kind ->
  self_name:string ->
  Ast.type_expr list ->
  (string option * string list, Diagnostic.t list) result

(** Inherit parent fields, shifting own field slot indices after parent fields. *)
val inherit_fields :
  parent_opt:string option ->
  Sema_env.user_field list ->
  Typed_ast.user_field_decl list ->
  Sema_env.user_field list * Typed_ast.user_field_decl list

(** Validate [abstract]/[virtual]/[override]/[sealed] method rules and merge inherited vtable. *)
val check_and_merge_methods :
  span:Span.t ->
  type_name:string ->
  td_mod:Ast.type_modifier ->
  parent_opt:string option ->
  Sema_env.user_method list ->
  (Sema_env.user_method list, Diagnostic.t list) result

(** Build runtime vtable [(method_name, mangled_fn_name)] for non-abstract instance methods. *)
val build_vtable : Sema_env.user_method list -> (string * string) list

(** Typecheck [expr is Type [var name]]. *)
val check_is_expr :
  Sema_env.hooks ->
  Sema_env.env ->
  span:Span.t ->
  Ast.expr ->
  Ast.type_expr ->
  (string * Span.t) option ->
  (Typed_ast.expr, Diagnostic.t) result

(** Typecheck [(Type) expr] downcast. *)
val check_cast_expr :
  Sema_env.hooks ->
  Sema_env.env ->
  span:Span.t ->
  Ast.type_expr ->
  Ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result

(** Typecheck [super.method(args)] call inside a derived class. *)
val check_super_method_call :
  Sema_env.hooks ->
  Sema_env.env ->
  span:Span.t ->
  call_expr:Ast.expr ->
  mname:string ->
  Ast.call_arg list ->
  (Typed_ast.expr, Diagnostic.t) result

(** Extract smart-cast bindings [(var_name, target_ty)] from a typed condition expression. *)
val extract_smart_casts : Typed_ast.expr -> (string * Ty.t) list

(** Register a bounded wildcard key [? extends Base] or [? super Sub]. *)
val register_bounded_wildcard : string -> [`Extends of string | `Super of string] -> string

(** Build constructor initialization statements for [: super(...)] or implicit [super()]. *)
val build_super_ctor_init :
  resolve_ctor_call:(Sema_env.hooks -> Sema_env.env -> span:Span.t -> Sema_env.user_type_info -> Ast.call_arg list -> (Typed_ast.expr, Diagnostic.t) result) ->
  Sema_env.hooks ->
  Sema_env.env ->
  span:Span.t ->
  info:Sema_env.user_type_info ->
  Ast.call_arg list option ->
  (Typed_ast.stmt list * Typed_ast.expr, Diagnostic.t) result
