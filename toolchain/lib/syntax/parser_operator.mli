(** Parsing de declarações de sobrecarga de operadores (`operator +`, `operator []`, etc.). *)

open Sigma_common
open Sigma_diagnostics

val parse_operator_decl :
  Parser_state.hooks ->
  Parser_state.state ->
  md_vis:Ast.visibility option ->
  is_static:bool ->
  md_mod:Ast.method_modifier ->
  start_span:Span.t ->
  Token.t ->
  (Ast.method_decl, Diagnostic.t) result
