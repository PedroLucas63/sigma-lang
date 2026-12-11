open Sigma_common
open Sigma_diagnostics
open Parser_state

let parse_abstract_method hooks st kw_tok ~is_act : (Ast.fun_decl * Span.t, Diagnostic.t) result =
  let name_tok = cur st in
  match name_tok.kind with
  | Token.IDENT fd_name ->
    bump st;
    (match Parser_generics.parse_opt_type_params st with
     | Error e -> Error e
     | Ok fd_type_params ->
       if (cur st).kind <> Token.LPAREN then
         err_at (cur st) (Printf.sprintf "expected '(' after method name '%s'" fd_name)
       else
       let open_sp = (cur st).span in
       bump st;
       (match Parser_decl.parse_fun_params ~hooks st with
        | Error e -> Error e
        | Ok fd_params ->
          let ret_res =
            if not is_act then
              if (cur st).kind <> Token.COLON then
                err_at (cur st) (Printf.sprintf "expected ':' and return type in abstract fun '%s'" fd_name)
              else (bump st; Result.map Option.some (Parser_types.parse_type_expr st))
            else if (cur st).kind = Token.COLON then
              err_at (cur st) (Printf.sprintf "abstract 'act %s' cannot have a return type" fd_name)
            else Ok None
          in
          (match ret_res with
           | Error e -> Error e
           | Ok fd_ret ->
             (match Parser_generics.parse_opt_where_clauses ~parse_type_expr:Parser_types.parse_type_expr st with
              | Error e -> Error e
              | Ok fd_where ->
                (match expect_semi st open_sp with
                 | Error e -> Error e
                 | Ok full_span ->
                   Ok ({ Ast.fd_name; fd_name_span = name_tok.Token.span; fd_type_params;
                         fd_params; fd_ret; fd_where; fd_body = [] }, Span.merge kw_tok.Token.span full_span))))))
  | _ -> err_at name_tok (Printf.sprintf "expected method name after '%s'" (if is_act then "act" else "fun"))

let parse_member_mods st : (bool * Ast.method_modifier * Span.t option, Diagnostic.t) result =
  let is_static, sp0 =
    if (cur st).kind = Token.KW_STATIC then (let t = cur st in bump st; (true, Some t.span)) else (false, None)
  in
  let tok = cur st in
  match tok.kind with
  | Token.KW_ABSTRACT ->
    bump st;
    Ok (is_static, Ast.MModAbstract, (match sp0 with Some s -> Some s | None -> Some tok.span))
  | Token.KW_VIRTUAL ->
    bump st;
    if is_static then err_at tok "'static' cannot be combined with 'virtual'"
    else Ok (false, Ast.MModVirtual, Some tok.span)
  | Token.KW_SEALED ->
    bump st;
    if (cur st).kind = Token.KW_OVERRIDE then (bump st; Ok (is_static, Ast.MModSealedOverride, (match sp0 with Some s -> Some s | None -> Some tok.span)))
    else Ok (is_static, Ast.MModSealedOverride, (match sp0 with Some s -> Some s | None -> Some tok.span))
  | Token.KW_OVERRIDE ->
    bump st;
    if (cur st).kind = Token.KW_SEALED then (bump st; Ok (is_static, Ast.MModSealedOverride, (match sp0 with Some s -> Some s | None -> Some tok.span)))
    else Ok (is_static, Ast.MModOverride, (match sp0 with Some s -> Some s | None -> Some tok.span))
  | _ -> Ok (is_static, (if is_static then Ast.MModStatic else Ast.MModNone), sp0)
