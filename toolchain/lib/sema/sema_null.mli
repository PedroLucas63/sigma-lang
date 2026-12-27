(** Verificação semântica de Null Safety ([T?], [null], [?.], [??], [??=], [as], narrowing). *)

open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

(** Envolve [ty] em [Ty.Nullable] evitando [T??] redundante. *)
val make_nullable : Ty.t -> Ty.t

(** Verifica se um tipo é anulável ([Ty.Nullable _] ou [Ty.Null]). *)
val is_nullable : Ty.t -> bool

(** Verifica [lhs ?? rhs] com inferência para o tipo não-anulável quando [rhs] não é anulável. *)
val check_coalesce :
  hooks -> env -> span:Span.t -> Ast.expr -> Ast.expr -> (Typed_ast.expr, Diagnostic.t) result

(** Verifica acesso seguro [recv?.field] retornando o tipo do campo como anulável [FieldTy?]. *)
val check_null_field :
  hooks -> env -> span:Span.t -> Ast.expr -> string -> (Typed_ast.expr, Diagnostic.t) result

(** Verifica safe cast [expr as Tipo] retornando [Tipo?]. *)
val check_as_expr :
  hooks -> env -> span:Span.t -> Ast.expr -> Ast.type_expr -> (Typed_ast.expr, Diagnostic.t) result

(** Extrai pares [(var_name, inner_ty)] para narrowing em [if (x != null)] (ramo [then])
    e [if (x == null)] (ramo [else]). *)
val extract_null_narrowings : env -> Typed_ast.expr -> (string * Ty.t) list * (string * Ty.t) list

(** Verifica se duas listas de parâmetros diferem apenas entre [T] e [T?] em alguma posição. *)
val params_differ_only_by_nullability : Ty.fun_param list -> Ty.fun_param list -> bool
