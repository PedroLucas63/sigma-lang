(** Resolução estática de sobrecarga de operadores (`operator +`, `[]`, `[]=`, `+=`, `++`, etc.). *)

open Sigma_common
open Sigma_diagnostics
open Sigma_syntax

val resolve_unary_op :
  span:Span.t ->
  Ast.unop ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_binary_op :
  span:Span.t ->
  Ast.binop ->
  Typed_ast.expr ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_chain_cmp :
  span:Span.t ->
  Typed_ast.expr ->
  Ast.binop ->
  Typed_ast.expr ->
  Ast.binop ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_index_get :
  span:Span.t ->
  Typed_ast.expr ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_index_set :
  span:Span.t ->
  Typed_ast.expr ->
  Typed_ast.expr ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_compound_assign :
  span:Span.t ->
  Typed_ast.lvalue ->
  Typed_ast.expr ->
  Ast.assign_op ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_incdec :
  span:Span.t ->
  Ast.incdec_op ->
  Typed_ast.lvalue ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_assign_user :
  span:Span.t ->
  Typed_ast.lvalue ->
  Ty.t ->
  Ast.assign_op ->
  Typed_ast.expr ->
  (Typed_ast.expr, Diagnostic.t) result option

val resolve_incdec_user :
  span:Span.t ->
  Ast.incdec_op ->
  Typed_ast.lvalue ->
  Ty.t ->
  (Typed_ast.expr, Diagnostic.t) result option
