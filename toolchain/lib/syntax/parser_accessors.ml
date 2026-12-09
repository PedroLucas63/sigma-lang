open Sigma_common
open Sigma_diagnostics
open Parser_state

let parse_opt_visibility st : (Ast.visibility * Span.t) option =
  let tok = cur st in
  match tok.kind with
  | Token.KW_PUBLIC -> bump st; Some (Ast.VisPublic, tok.span)
  | Token.KW_PROTECTED -> bump st; Some (Ast.VisProtected, tok.span)
  | Token.KW_PRIVATE -> bump st; Some (Ast.VisPrivate, tok.span)
  | Token.KW_INTERNAL -> bump st; Some (Ast.VisInternal, tok.span)
  | _ -> None

let parse_accessor_blk hooks st : (Ast.accessor_spec list * Span.t, Diagnostic.t) result =
  let open_tok = cur st in
  bump st;
  let rec loop acc =
    let tok = cur st in
    if tok.kind = Token.RBRACE then begin
      bump st;
      if acc = [] then
        err_at open_tok ~hint:"declare at least one accessor, e.g. '{ get; set; }' or '{ get; }'"
          "property accessor block cannot be empty"
      else Ok (List.rev acc, tok.span)
    end else if is_eof st then
      err_at open_tok "unclosed '{' in property accessor block"
    else
      let vis_opt = parse_opt_visibility st in
      let acc_tok = cur st in
      let kind_res =
        match acc_tok.kind with
        | Token.IDENT "get" -> Ok Ast.AccGet
        | Token.IDENT "set" -> Ok Ast.AccSet
        | Token.IDENT "init" -> Ok Ast.AccInit
        | _ ->
          err_at acc_tok ~hint:"expected 'get', 'set', or 'init' inside accessor block"
            (Printf.sprintf "unexpected token %s in accessor block" (Token.kind_to_string acc_tok.kind))
      in
      match kind_res with
      | Error e -> Error e
      | Ok acc_kind ->
        bump st;
        let sp0 = match vis_opt with Some (_, sp) -> sp | None -> acc_tok.span in
        let body_res =
          match (cur st).kind with
          | Token.SEMI ->
            Result.map (fun sp -> (Ast.AccAuto, sp)) (expect_semi st sp0)
          | Token.FAT_ARROW ->
            bump st;
            (match hooks.parse_expr st with
             | Error e -> Error e
             | Ok expr ->
               Result.map (fun sp -> (Ast.AccExpr expr, sp)) (expect_semi st sp0))
          | Token.LBRACE ->
            let ob = cur st in
            bump st;
            (match hooks.parse_block_stmt st ob with
             | Error e -> Error e
             | Ok { Ast.desc = Ast.StmtBlock body; span } ->
               Ok (Ast.AccBlock body, Span.merge sp0 span)
             | Ok _ -> err_at ob "internal error: accessor body must be a block")
          | _ ->
            err_at (cur st) ~hint:"use ';', '=> expr;', or '{ ... }' after accessor"
              (Printf.sprintf "expected ';', '=>', or '{' after accessor, found %s"
                 (Token.kind_to_string (cur st).kind))
        in
        (match body_res with
         | Error e -> Error e
         | Ok (acc_body, acc_span) ->
           let spec : Ast.accessor_spec =
             { acc_kind; acc_vis = Option.map fst vis_opt; acc_body; acc_span }
           in
           loop (spec :: acc))
  in
  loop []

let try_parse_multi_assign hooks st open_tok : (Ast.stmt, Diagnostic.t) result option =
  let saved = st.idx in
  bump st;
  let rec parse_targets acc =
    let t = cur st in
    let item_res =
      match t.kind with
      | Token.IDENT "_" -> bump st; Ok (Ast.TargetDiscard t.span)
      | _ ->
        (match hooks.parse_expr st with
         | Error e -> Error e
         | Ok e ->
           (match expr_to_lvalue e with
            | Some lv -> Ok (Ast.TargetLVal lv)
            | None -> Error (Diagnostic.error ~code:"E0002" ~span:e.span "invalid target in multiple assignment")))
    in
    match item_res with
    | Error _ -> None
    | Ok item ->
      let acc = item :: acc in
      let nt = cur st in
      if nt.kind = Token.COMMA then begin
        bump st;
        if (cur st).kind = Token.RPAREN then (bump st; Some (List.rev acc))
        else parse_targets acc
      end else if nt.kind = Token.RPAREN then begin
        bump st;
        Some (List.rev acc)
      end else None
  in
  match parse_targets [] with
  | Some targets when List.length targets >= 2 && (cur st).kind = Token.EQUAL ->
    bump st;
    Some
      (match hooks.parse_expr st with
       | Error e -> Error e
       | Ok ma_rhs ->
         (match expect_semi st open_tok.Token.span with
          | Error e -> Error e
          | Ok full_sp ->
            Ok ({ Ast.desc = Ast.StmtMultiAssign { ma_targets = targets; ma_rhs }; span = full_sp } : Ast.stmt)))
  | _ ->
    st.idx <- saved;
    None

let parse_call_arg_list hooks st ~close_kind ~close_str ~ctx_label =
  bump st;
  let rec loop acc =
    let tok = cur st in
    if tok.kind = close_kind then begin
      bump st;
      Ok (List.rev acc, tok.span)
    end else begin
      let named =
        match tok.kind with
        | Token.IDENT n when (peek_next st).kind = Token.EQUAL ->
          bump st; bump st; Some (n, tok.span)
        | _ -> None
      in
      match hooks.parse_expr st with
      | Error e -> Error e
      | Ok v ->
        let arg : Ast.call_arg = { arg_name = named; arg_mode = Ast.ArgVal; arg_value = v; arg_spread = false } in
        let acc = arg :: acc in
        let nt = cur st in
        if nt.kind = Token.COMMA then (bump st; loop acc)
        else if nt.kind = close_kind then (bump st; Ok (List.rev acc, nt.span))
        else
          err_at nt
            (Printf.sprintf "expected ',' or '%s' in %s, found %s"
               close_str ctx_label (Token.kind_to_string nt.kind))
    end
  in
  loop []

let parse_ctor_params hooks st ~ctx_name : (Ast.ctor_param list * Span.t, Diagnostic.t) result =
  bump st;
  let rec loop acc =
    let tok = cur st in
    if tok.kind = Token.RPAREN then (bump st; Ok (List.rev acc, tok.span))
    else
      match tok.kind with
      | Token.IDENT cp_name ->
        bump st;
        if (cur st).kind <> Token.COLON then
          err_at (cur st) (Printf.sprintf "expected ':' after parameter '%s' in %s" cp_name ctx_name)
        else begin
          bump st;
          match Parser_types.parse_type_expr st with
          | Error e -> Error e
          | Ok cp_type ->
            let def_res =
              if (cur st).kind = Token.EQUAL then begin
                bump st;
                match hooks.parse_expr st with Error e -> Error e | Ok e -> Ok (Some e)
              end else Ok None
            in
            (match def_res with
             | Error e -> Error e
             | Ok cp_default ->
               let end_sp = match cp_default with Some e -> e.span | None -> Ast.type_expr_span cp_type in
               let cp : Ast.ctor_param = { cp_name; cp_span = Span.merge tok.span end_sp; cp_type; cp_default } in
               let acc = cp :: acc in
               let nt = cur st in
               if nt.kind = Token.COMMA then (bump st; loop acc)
               else if nt.kind = Token.RPAREN then (bump st; Ok (List.rev acc, nt.span))
               else err_at nt (Printf.sprintf "expected ',' or ')' in %s parameters" ctx_name))
        end
      | _ ->
        err_at tok (Printf.sprintf "expected parameter name in %s, found %s" ctx_name (Token.kind_to_string tok.kind))
  in
  loop []

let parse_ctor_decl hooks st ~vis_opt name_tok cd_name : (Ast.ctor_decl, Diagnostic.t) result =
  let sp0 = match vis_opt with Some (_, sp) -> sp | None -> name_tok.Token.span in
  match parse_ctor_params hooks st ~ctx_name:("constructor " ^ cd_name) with
  | Error e -> Error e
  | Ok (cd_params, _) ->
    let chain_res =
      if (cur st).kind = Token.COLON then begin
        bump st;
        let chain_tok = cur st in
        if chain_tok.kind <> Token.KW_THIS && chain_tok.kind <> Token.KW_SUPER then
          err_at chain_tok ~hint:"delegate using ': this(...)' or ': super(...)'"
            (Printf.sprintf "expected 'this' or 'super' after ':' in constructor '%s'" cd_name)
        else begin
          let is_super = chain_tok.kind = Token.KW_SUPER in
          bump st;
          if (cur st).kind <> Token.LPAREN then
            err_at (cur st) (Printf.sprintf "expected '(' after ': %s' in constructor '%s'" (if is_super then "super" else "this") cd_name)
          else
            match parse_call_arg_list hooks st ~close_kind:Token.RPAREN ~close_str:")" ~ctx_label:(if is_super then "super(...)" else "this(...)") with
            | Error e -> Error e
            | Ok (cargs, _) -> Ok (Some cargs, is_super)
        end
      end else Ok (None, false)
    in
    (match chain_res with
     | Error e -> Error e
     | Ok (cd_chain, cd_chain_is_super) ->
       let ob = cur st in
       if ob.kind <> Token.LBRACE then err_at ob (Printf.sprintf "expected '{' to start body of constructor '%s'" cd_name)
       else begin
         bump st;
         match hooks.parse_block_stmt st ob with
         | Error e -> Error e
         | Ok { Ast.desc = Ast.StmtBlock cd_body; span } ->
           Ok { Ast.cd_vis = Option.map fst vis_opt; cd_name; cd_name_span = name_tok.Token.span;
                cd_params; cd_chain; cd_chain_is_super; cd_body; cd_span = Span.merge sp0 span }
         | Ok _ -> err_at ob "internal error: constructor body must be a block"
       end)

let parse_import_target st : (string * bool * Span.t, Diagnostic.t) result =
  let tok = cur st in
  match tok.kind with
  | Token.IDENT name -> bump st; Ok (name, false, tok.span)
  | Token.STRING path -> bump st; Ok (path, true, tok.span)
  | _ ->
    err_at tok ~hint:"specify a module name (e.g. 'math') or path string (e.g. '\"sub/math.sgm\"')"
      (Printf.sprintf "expected module name or path string, found %s" (Token.kind_to_string tok.kind))

let parse_opt_alias st : ((string * Span.t) option, Diagnostic.t) result =
  if (cur st).kind <> Token.KW_AS then Ok None
  else begin
    bump st;
    let tok = cur st in
    match tok.kind with
    | Token.IDENT alias -> bump st; Ok (Some (alias, tok.span))
    | _ -> err_at tok (Printf.sprintf "expected alias identifier after 'as', found %s" (Token.kind_to_string tok.kind))
  end

let parse_import_stmt st kw_tok : (Ast.stmt, Diagnostic.t) result =
  match parse_import_target st with
  | Error e -> Error e
  | Ok (mod_path, mod_is_path, mod_span) ->
    (match parse_opt_alias st with
     | Error e -> Error e
     | Ok mod_alias ->
       (match expect_semi st kw_tok.Token.span with
        | Error e -> Error e
        | Ok full_span ->
          Ok { Ast.desc = Ast.StmtImport (Ast.ImportModule { mod_path; mod_is_path; mod_span; mod_alias });
               span = full_span }))

let parse_from_import_stmt st kw_tok : (Ast.stmt, Diagnostic.t) result =
  match parse_import_target st with
  | Error e -> Error e
  | Ok (mod_path, mod_is_path, mod_span) ->
    let imp_tok = cur st in
    if imp_tok.kind <> Token.KW_IMPORT then
      err_at imp_tok ~hint:"use 'from <module> import <sym1>, <sym2>;'"
        (Printf.sprintf "expected 'import' after module target, found %s" (Token.kind_to_string imp_tok.kind))
    else begin
      bump st;
      let rec loop acc =
        let tok = cur st in
        match tok.kind with
        | Token.STAR when acc = [] ->
          bump st;
          Ok [ { Ast.imp_name = "*"; imp_name_span = tok.span; imp_alias = None } ]
        | Token.IDENT imp_name ->
          bump st;
          (match parse_opt_alias st with
           | Error e -> Error e
           | Ok imp_alias ->
             let item : Ast.import_item = { imp_name; imp_name_span = tok.span; imp_alias } in
             let acc = item :: acc in
             if (cur st).kind = Token.COMMA then begin
               bump st;
               if (cur st).kind = Token.SEMI then Ok (List.rev acc) else loop acc
             end else Ok (List.rev acc))
        | _ ->
          err_at tok (Printf.sprintf "expected symbol name in 'from ... import', found %s" (Token.kind_to_string tok.kind))
      in
      match loop [] with
      | Error e -> Error e
      | Ok [] -> err_at imp_tok "expected at least one symbol after 'import'"
      | Ok mod_items ->
        (match expect_semi st kw_tok.Token.span with
         | Error e -> Error e
         | Ok full_span ->
           Ok { Ast.desc = Ast.StmtImport (Ast.ImportFrom { mod_path; mod_is_path; mod_span; mod_items });
                span = full_span })
    end
