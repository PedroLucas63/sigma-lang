open Sigma_common
open Sigma_diagnostics
open Parser_state

let is_primitive_type_name = function
  | "int" | "float" | "double" | "decimal" | "bool" | "char" | "str" | "object" -> true
  | _ -> false

let is_pattern_end_tok = function
  | Token.COLON | Token.FAT_ARROW | Token.PIPE | Token.KW_WHEN -> true
  | _ -> false

let is_non_simple_type_expr (te : Ast.type_expr) =
  match te with
  | Ast.TypeNamed (name, _) -> is_primitive_type_name name
  | _ -> true

let parse_pattern hooks st : (Ast.switch_pattern, Diagnostic.t) result =
  let tok = cur st in
  match tok.kind with
  | Token.KW_NULL ->
    bump st;
    Ok (Ast.PatNull tok.span)
  | Token.KW_VAR ->
    bump st;
    let vt = cur st in
    (match vt.kind with
     | Token.IDENT vname ->
       bump st;
       Ok (Ast.PatBind (vname, Span.merge tok.span vt.span))
     | _ ->
       err_at vt (Printf.sprintf "expected variable name after 'var' in switch pattern, found %s" (Token.kind_to_string vt.kind)))
  | _ ->
    (* Try type pattern with binding (e.g. 'Cachorro c') or unambiguous type pattern (e.g. 'int', 'Box<int>') *)
    let saved_idx = st.idx in
    let saved_gt = st.pending_gt in
    let type_try =
      match Parser_types.parse_type_expr st with
      | Ok ty ->
        let next_tok = cur st in
        (match next_tok.kind with
         | Token.IDENT bname ->
           bump st;
           Some (Ast.PatType { pat_ty = ty; pat_bind = Some (bname, next_tok.span); pat_span = Span.merge tok.span next_tok.span })
         | _ when is_pattern_end_tok next_tok.kind && is_non_simple_type_expr ty ->
           Some (Ast.PatType { pat_ty = ty; pat_bind = None; pat_span = Span.merge tok.span (Ast.type_expr_span ty) })
         | _ -> None)
      | Error _ -> None
    in
    (match type_try with
     | Some pat -> Ok pat
     | None ->
       st.idx <- saved_idx;
       st.pending_gt <- saved_gt;
       (match hooks.parse_expr st with
        | Error e -> Error e
        | Ok lo ->
          if (cur st).kind = Token.DOT_DOT then begin
            bump st;
            (match hooks.parse_expr st with
             | Error e -> Error e
             | Ok hi ->
               Ok (Ast.PatRange (lo, hi, Span.merge lo.span hi.span)))
          end else
            Ok (Ast.PatValue lo)))

let rec parse_pattern_list hooks st acc : (Ast.switch_pattern list, Diagnostic.t) result =
  match parse_pattern hooks st with
  | Error e -> Error e
  | Ok pat ->
    let acc = pat :: acc in
    if (cur st).kind = Token.PIPE then begin
      bump st;
      parse_pattern_list hooks st acc
    end else
      Ok (List.rev acc)

let parse_arm_head hooks st : (bool * Ast.switch_pattern list * Ast.expr option * Span.t, Diagnostic.t) result =
  let tok = cur st in
  match tok.kind with
  | Token.KW_DEFAULT ->
    bump st;
    Ok (true, [], None, tok.span)
  | Token.KW_CASE ->
    bump st;
    (match parse_pattern_list hooks st [] with
     | Error e -> Error e
     | Ok pats ->
       if (cur st).kind = Token.KW_WHEN then begin
         bump st;
         (match hooks.parse_expr st with
          | Error e -> Error e
          | Ok g -> Ok (false, pats, Some g, Span.merge tok.span g.span))
       end else
         Ok (false, pats, None, tok.span))
  | _ ->
    err_at tok ~hint:"expected 'case <pattern>' or 'default' inside switch"
      (Printf.sprintf "expected 'case' or 'default' in switch, found %s" (Token.kind_to_string tok.kind))

let parse_scrutinee hooks st kw_tok : (Ast.expr, Diagnostic.t) result =
  let open_p = cur st in
  if open_p.kind <> Token.LPAREN then
    err_at open_p ~hint:"wrap switch target in parentheses, e.g. 'switch (x) { ... }'"
      (Printf.sprintf "expected '(' after '%s', found %s" (Token.kind_to_string kw_tok.Token.kind) (Token.kind_to_string open_p.kind))
  else begin
    bump st;
    match hooks.parse_expr st with
    | Error e -> Error e
    | Ok scrut ->
      let close_p = cur st in
      if close_p.kind <> Token.RPAREN then
        err_at close_p (Printf.sprintf "expected ')' after switch expression, found %s" (Token.kind_to_string close_p.kind))
      else begin
        bump st;
        Ok scrut
      end
  end

let parse_switch_stmt hooks st kw_tok : (Ast.stmt, Diagnostic.t) result =
  match parse_scrutinee hooks st kw_tok with
  | Error e -> Error e
  | Ok sw_expr ->
    let ob = cur st in
    if ob.kind <> Token.LBRACE then
      err_at ob (Printf.sprintf "expected '{' to start switch body, found %s" (Token.kind_to_string ob.kind))
    else begin
      bump st;
      let rec parse_arms acc =
        let t = cur st in
        if t.kind = Token.RBRACE then begin
          bump st;
          Ok (List.rev acc, t.span)
        end else if is_eof st then
          err_at ob "unclosed 'switch' block '{' (missing closing '}')"
        else
          match parse_arm_head hooks st with
          | Error e -> Error e
          | Ok (is_default, pats, guard, arm_sp) ->
            let col = cur st in
            if col.kind <> Token.COLON then
              err_at col ~hint:"use ':' after 'case'/'default' in switch statement, or '=>' in switch expression"
                (Printf.sprintf "expected ':' after switch case, found %s" (Token.kind_to_string col.kind))
            else begin
              bump st;
              let rec parse_body bacc =
                let bt = cur st in
                if bt.kind = Token.KW_CASE || bt.kind = Token.KW_DEFAULT || bt.kind = Token.RBRACE || is_eof st then
                  Ok (List.rev bacc)
                else
                  match hooks.parse_stmt st with
                  | Error e -> Error e
                  | Ok s -> parse_body (s :: bacc)
              in
              match parse_body [] with
              | Error e -> Error e
              | Ok sa_body ->
                let arm = { Ast.sa_is_default = is_default; sa_patterns = pats; sa_guard = guard; sa_body; sa_span = arm_sp } in
                parse_arms (arm :: acc)
            end
      in
      match parse_arms [] with
      | Error e -> Error e
      | Ok (sw_arms, close_sp) ->
        Ok { Ast.desc = Ast.StmtSwitch { sw_expr; sw_arms }; span = Span.merge kw_tok.Token.span close_sp }
    end

let parse_switch_expr hooks st kw_tok : (Ast.expr, Diagnostic.t) result =
  match parse_scrutinee hooks st kw_tok with
  | Error e -> Error e
  | Ok sw_expr ->
    let ob = cur st in
    if ob.kind <> Token.LBRACE then
      err_at ob (Printf.sprintf "expected '{' to start switch expression, found %s" (Token.kind_to_string ob.kind))
    else begin
      bump st;
      let rec parse_earms acc =
        let t = cur st in
        if t.kind = Token.RBRACE then begin
          bump st;
          Ok (List.rev acc, t.span)
        end else if is_eof st then
          err_at ob "unclosed 'switch' expression '{' (missing closing '}')"
        else
          match parse_arm_head hooks st with
          | Error e -> Error e
          | Ok (is_default, pats, guard, arm_sp) ->
            let arr = cur st in
            if arr.kind <> Token.FAT_ARROW then
              err_at arr ~hint:"use '=>' after 'case'/'default' in a switch expression"
                (Printf.sprintf "expected '=>' in switch expression arm, found %s" (Token.kind_to_string arr.kind))
            else begin
              bump st;
              match hooks.parse_expr st with
              | Error e -> Error e
              | Ok sea_expr ->
                let earm = { Ast.sea_is_default = is_default; sea_patterns = pats; sea_guard = guard; sea_expr; sea_span = Span.merge arm_sp sea_expr.span } in
                let acc = earm :: acc in
                let next_t = cur st in
                if next_t.kind = Token.COMMA then (bump st; parse_earms acc)
                else if next_t.kind = Token.RBRACE then (bump st; Ok (List.rev acc, next_t.span))
                else err_at next_t (Printf.sprintf "expected ',' or '}' after switch expression arm, found %s" (Token.kind_to_string next_t.kind))
            end
      in
      match parse_earms [] with
      | Error e -> Error e
      | Ok (sw_earms, close_sp) ->
        Ok { Ast.desc = Ast.ExprSwitch { sw_expr; sw_earms }; span = Span.merge kw_tok.Token.span close_sp }
    end
