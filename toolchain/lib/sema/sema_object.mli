(** Tipo raiz universal [object] e métodos padrão ([toString], [equals], [hash]). *)

open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

(** Verifica se um método marcado com [override] corresponde a um dos métodos
    universais de [object] ([toString(): str], [equals(other: object): bool], [hash(): int]).
    Retorna [Some (Ok ())] se válido, [Some (Error diag)] se a assinatura for incompatível,
    ou [None] se o nome não for um método universal de [object]. *)
val check_object_override :
  span:Span.t -> type_name:string -> user_method -> (unit, Diagnostic.t) result option

(** Tenta resolver uma chamada [.toString()], [.equals(x)] ou [.hash()] em qualquer valor
    não-[void] (primitivos, [object], tuplas, arrays, [class]/[struct]/[record]/[enum]). *)
val try_check_object_call :
  hooks ->
  env ->
  span:Span.t ->
  Ast.expr ->
  string ->
  Ast.call_arg list ->
  (Typed_ast.expr, Diagnostic.t) result option

(** Chave de vtable usada para métodos universais de [object]. *)
val vtable_key_for_name : string -> string option
