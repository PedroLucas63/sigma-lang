open Sigma_common
open Sigma_diagnostics
open Parser_state

let parse_block_stmts ~parse_block hooks st =
  let ob = cur st in
  if ob.kind <> Token.LBRACE then
    err_at ob (Printf.sprintf "expected '{' to start block, found %s" (Token.kind_to_string ob.kind))
  else begin
    bump st;
    match parse_block hooks st ob with
    | Error e -> Error e
    | Ok { Ast.desc = Ast.StmtBlock ss; span } -> Ok (ss, span)
    | Ok s -> Ok ([ s ], s.span)
  end

let rec parse_type_union st acc =
  match Parser_types.parse_type_expr st with
  | Error e -> Error e
  | Ok te ->
    let acc = te :: acc in
    if (cur st).kind = Token.PIPE then (bump st; parse_type_union st acc)
    else Ok (List.rev acc)

let parse_handler_header st ~is_rethrow =
  let lp = cur st in
  if lp.kind <> Token.LPAREN then
    if is_rethrow then
      err_at lp ~hint:"use 'rethrow (e: Exception) { ... }' or 'rethrow;' inside a catch block"
        (Printf.sprintf "expected '(' after 'rethrow', found %s" (Token.kind_to_string lp.kind))
    else Ok (None, [])
  else begin
    bump st;
    let id_tok = cur st in
    match id_tok.kind with
    | Token.IDENT bname ->
      bump st;
      let col = cur st in
      if col.kind <> Token.COLON then
        err_at col ~hint:"specify exception type, e.g. 'catch (e: AppError) { ... }'"
          (Printf.sprintf "expected ':' after exception variable '%s', found %s" bname (Token.kind_to_string col.kind))
      else begin
        bump st;
        match parse_type_union st [] with
        | Error e -> Error e
        | Ok tys ->
          let rp = cur st in
          if rp.kind <> Token.RPAREN then
            err_at rp (Printf.sprintf "expected ')' after exception type(s), found %s" (Token.kind_to_string rp.kind))
          else (bump st; Ok (Some (bname, id_tok.span), tys))
      end
    | _ ->
      err_at id_tok (Printf.sprintf "expected exception variable name after '(', found %s" (Token.kind_to_string id_tok.kind))
  end

let parse_try_stmt ~parse_block hooks st kw_tok : (Ast.stmt, Diagnostic.t) result =
  match parse_block_stmts ~parse_block hooks st with
  | Error e -> Error e
  | Ok (try_body, try_end) ->
    let end_sp = ref try_end in
    let rec parse_handlers acc =
      let t = cur st in
      match t.kind with
      | Token.KW_CATCH | Token.KW_RETHROW ->
        let is_rethrow = t.kind = Token.KW_RETHROW in
        bump st;
        (match parse_handler_header st ~is_rethrow with
         | Error e -> Error e
         | Ok (eh_bind, eh_types) ->
           (match parse_block_stmts ~parse_block hooks st with
            | Error e -> Error e
            | Ok (eh_body, bsp) ->
              end_sp := bsp;
              let h =
                { Ast.eh_kind = (if is_rethrow then Ast.HandlerRethrow else Ast.HandlerCatch);
                  eh_bind; eh_types; eh_body; eh_span = Span.merge t.span bsp }
              in
              parse_handlers (h :: acc)))
      | _ -> Ok (List.rev acc)
    in
    match parse_handlers [] with
    | Error e -> Error e
    | Ok try_handlers ->
      let fin_res =
        if (cur st).kind = Token.KW_FINALLY then begin
          bump st;
          match parse_block_stmts ~parse_block hooks st with
          | Error e -> Error e
          | Ok (fb, fsp) -> end_sp := fsp; Ok (Some fb)
        end else Ok None
      in
      match fin_res with
      | Error e -> Error e
      | Ok try_finally ->
        if try_handlers = [] && Option.is_none try_finally then
          Error (Diagnostic.error ~code:"E0165" ~span:(Span.merge kw_tok.Token.span !end_sp)
                   ~hint:"add at least one 'catch', 'rethrow', or 'finally' block"
                   "'try' block must have at least one 'catch', 'rethrow', or 'finally' clause")
        else
          Ok { Ast.desc = Ast.StmtTry { try_body; try_handlers; try_finally }; span = Span.merge kw_tok.Token.span !end_sp }

let parse_throw_stmt hooks st kw_tok : (Ast.stmt, Diagnostic.t) result =
  match hooks.parse_expr st with
  | Error e -> Error e
  | Ok e ->
    (match expect_semi st kw_tok.Token.span with
     | Error err -> Error err
     | Ok full_span -> Ok { Ast.desc = Ast.StmtThrow e; span = full_span })

let parse_rethrow_stmt st kw_tok : (Ast.stmt, Diagnostic.t) result =
  match expect_semi st kw_tok.Token.span with
  | Error err -> Error err
  | Ok full_span -> Ok { Ast.desc = Ast.StmtRethrow; span = full_span }
