open Sigma_common
open Sigma_diagnostics
open Parser_state

let rec parse_qual_ident st acc =
  if (cur st).kind <> Token.DOT then Ok acc
  else (bump st; match (cur st).kind with
    | Token.IDENT s -> bump st; parse_qual_ident st (acc ^ "." ^ s)
    | k -> err_at (cur st) ~hint:"use 'new mod.TypeName(...)'"
             (Printf.sprintf "expected type name after '.', found %s" (Token.kind_to_string k)))

let parse_new_expr hooks st kw_tok : (Ast.expr, Diagnostic.t) result =
  let name_tok = cur st in
  match name_tok.kind with
  | Token.IDENT base_name ->
    bump st;
    (match parse_qual_ident st base_name with
     | Error e -> Error e
     | Ok new_name ->
       let targs_res = if (cur st).kind = Token.LT then Result.map fst (Parser_generics.parse_type_args ~parse_type_expr:Parser_types.parse_type_expr st) else Ok [] in
       (match targs_res with
     | Error e -> Error e
     | Ok new_type_args ->
       let next_tok = cur st in
       (match next_tok.kind with
        | Token.LBRACE ->
          (match Parser_accessors.parse_call_arg_list hooks st ~close_kind:Token.RBRACE ~close_str:"}" ~ctx_label:("new " ^ new_name ^ " { ... }") with
           | Error e -> Error e
           | Ok (new_args, end_sp) ->
             Ok ({ Ast.desc = Ast.ExprNew { new_name; new_type_args; new_is_ctor = false; new_args; new_inits = None }; span = Span.merge kw_tok.Token.span end_sp } : Ast.expr))
        | Token.LPAREN ->
          (match Parser_accessors.parse_call_arg_list hooks st ~close_kind:Token.RPAREN ~close_str:")" ~ctx_label:("new " ^ new_name ^ "(...)") with
           | Error e -> Error e
           | Ok (new_args, rparen_sp) ->
             if (cur st).kind = Token.LBRACE then
               (match Parser_accessors.parse_call_arg_list hooks st ~close_kind:Token.RBRACE ~close_str:"}" ~ctx_label:("new " ^ new_name ^ "(...) { ... }") with
                | Error e -> Error e
                | Ok (inits, end_sp) ->
                  Ok ({ Ast.desc = Ast.ExprNew { new_name; new_type_args; new_is_ctor = true; new_args; new_inits = Some inits }; span = Span.merge kw_tok.Token.span end_sp } : Ast.expr))
             else
               Ok ({ Ast.desc = Ast.ExprNew { new_name; new_type_args; new_is_ctor = true; new_args; new_inits = None }; span = Span.merge kw_tok.Token.span rparen_sp } : Ast.expr))
        | _ ->
          err_at next_tok ~hint:(Printf.sprintf "use 'new %s { ... }' or 'new %s(...)'" new_name new_name)
            (Printf.sprintf "expected '{' or '(' after 'new %s', found %s" new_name (Token.kind_to_string next_tok.kind)))))
  | _ ->
    err_at name_tok ~hint:"use 'new TypeName { ... }' or 'new TypeName(...)'"
      (Printf.sprintf "expected type name after 'new', found %s" (Token.kind_to_string name_tok.kind))
