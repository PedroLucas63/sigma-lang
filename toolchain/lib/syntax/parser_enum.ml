open Sigma_common
open Sigma_diagnostics
open Parser_state

let parse_meta_params st ~ctx_name : (Ast.field_decl list, Diagnostic.t) result =
  if (cur st).kind <> Token.LPAREN then Ok []
  else begin
    bump st;
    let rec loop acc =
      let tok = cur st in
      if tok.kind = Token.RPAREN then (bump st; Ok (List.rev acc))
      else
        match tok.kind with
        | Token.IDENT field_name ->
          bump st;
          if (cur st).kind <> Token.COLON then
            err_at (cur st) (Printf.sprintf "expected ':' after metadata field '%s' in %s" field_name ctx_name)
          else begin
            bump st;
            match Parser_types.parse_type_expr st with
            | Error e -> Error e
            | Ok field_type ->
              let f : Ast.field_decl =
                { field_vis = Some Ast.VisPrivate; field_is_weak = false; field_is_positional = true;
                  field_name; field_span = Span.merge tok.span (Ast.type_expr_span field_type);
                  field_type; field_accessors = None; field_default = None }
              in
              let acc = f :: acc in
              if (cur st).kind = Token.COMMA then (bump st; loop acc)
              else if (cur st).kind = Token.RPAREN then (bump st; Ok (List.rev acc))
              else err_at (cur st) (Printf.sprintf "expected ',' or ')' in %s metadata list" ctx_name)
          end
        | _ -> err_at tok (Printf.sprintf "expected metadata parameter name in %s" ctx_name)
    in
    loop []
  end

let parse_enum_decl hooks st ?(ed_vis = None) ?start_span kw_tok : (Ast.stmt, Diagnostic.t) result =
  let start_sp = match start_span with Some sp -> sp | None -> kw_tok.Token.span in
  let name_tok = cur st in
  match name_tok.kind with
  | Token.IDENT ed_name ->
    bump st;
    let under_res =
      if (cur st).kind = Token.COLON then begin
        bump st;
        let utok = cur st in
        match utok.kind with
        | Token.IDENT ty_name -> bump st; Ok (Some (Ast.TypeNamed (ty_name, utok.span)))
        | _ -> err_at utok (Printf.sprintf "expected underlying type name after ':' in enum '%s'" ed_name)
      end else Ok None
    in
    (match under_res with
     | Error e -> Error e
     | Ok ed_underlying ->
       (match parse_meta_params st ~ctx_name:("enum " ^ ed_name) with
        | Error e -> Error e
        | Ok ed_meta ->
          let ob = cur st in
          if ob.kind <> Token.LBRACE then
            err_at ob (Printf.sprintf "expected '{' in enum '%s', found %s" ed_name (Token.kind_to_string ob.kind))
          else begin
            bump st;
            let rec loop acc =
              let tok = cur st in
              match tok.kind with
              | Token.RBRACE -> bump st; Ok (List.rev acc, tok.span)
              | Token.SEMI ->
                bump st;
                if (cur st).kind = Token.RBRACE then (let ct = cur st in bump st; Ok (List.rev acc, ct.span))
                else
                  Error (Diagnostic.error ~code:"E0153" ~span:(cur st).span
                           "enums cannot declare methods, constructors, or static members")
              | Token.KW_FUN | Token.KW_ACT | Token.KW_STATIC | Token.KW_PUBLIC
              | Token.KW_PRIVATE | Token.KW_PROTECTED | Token.KW_INTERNAL ->
                Error (Diagnostic.error ~code:"E0153" ~span:tok.span
                         "enums cannot declare methods, constructors, or static members")
              | Token.IDENT ev_name ->
                bump st;
                let val_res : (Ast.expr option, Diagnostic.t) result =
                  if (cur st).kind = Token.EQUAL then begin
                    bump st;
                    let vt = cur st in
                    match vt.kind with
                    | Token.INT n -> bump st; Ok (Some { Ast.desc = Ast.ExprInt n; span = vt.span })
                    | Token.STRING s -> bump st; Ok (Some { Ast.desc = Ast.ExprString s; span = vt.span })
                    | Token.CHAR c -> bump st; Ok (Some { Ast.desc = Ast.ExprChar c; span = vt.span })
                    | Token.MINUS ->
                      bump st;
                      (match (cur st).kind with
                       | Token.INT n ->
                         let nt = cur st in bump st;
                         Ok (Some { Ast.desc = Ast.ExprUnary (Ast.UnNeg, { Ast.desc = Ast.ExprInt n; span = nt.span }); span = Span.merge vt.span nt.span })
                       | _ -> err_at (cur st) "expected integer after '-' in enum value")
                    | _ -> err_at vt "enum underlying value must be an int, string, or char literal"
                  end else Ok None
                in
                (match val_res with
                 | Error e -> Error e
                 | Ok ev_value ->
                   let args_res =
                     if (cur st).kind = Token.LPAREN then
                       Parser_accessors.parse_call_arg_list hooks st ~close_kind:Token.RPAREN ~close_str:")" ~ctx_label:ev_name
                     else Ok ([], tok.span)
                   in
                   (match args_res with
                    | Error e -> Error e
                    | Ok (ev_args, end_sp) ->
                      let ev = { Ast.ev_name; ev_span = Span.merge tok.span end_sp; ev_value; ev_args } in
                      let acc = ev :: acc in
                      if (cur st).kind = Token.COMMA then (bump st; loop acc)
                      else if (cur st).kind = Token.SEMI then loop acc
                      else if (cur st).kind = Token.RBRACE then (let ct = cur st in bump st; Ok (List.rev acc, ct.span))
                      else err_at (cur st) (Printf.sprintf "expected ',', ';', or '}' in enum '%s'" ed_name)))
              | _ when is_eof st -> err_at ob (Printf.sprintf "unclosed '{' in enum '%s'" ed_name)
              | _ -> err_at tok (Printf.sprintf "expected enum variant name in '%s', found %s" ed_name (Token.kind_to_string tok.kind))
            in
            match loop [] with
            | Error e -> Error e
            | Ok (ed_variants, close_sp) ->
              let ed : Ast.enum_decl = { ed_vis; ed_name; ed_name_span = name_tok.Token.span; ed_underlying; ed_meta; ed_variants } in
              Ok { Ast.desc = Ast.StmtEnumDecl ed; span = Span.merge start_sp close_sp }
          end))
  | _ -> err_at name_tok (Printf.sprintf "expected enum name after 'enum', found %s" (Token.kind_to_string name_tok.kind))
