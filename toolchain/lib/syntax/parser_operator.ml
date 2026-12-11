open Sigma_common
open Sigma_diagnostics
open Parser_state

let parse_op_symbol st : (string * string * Span.t, Diagnostic.t) result =
  let tok = cur st in
  match tok.kind with
  | Token.PLUS -> bump st; Ok ("+", "plus", tok.span)
  | Token.MINUS -> bump st; Ok ("-", "minus", tok.span)
  | Token.STAR -> bump st; Ok ("*", "__op_mul", tok.span)
  | Token.SLASH -> bump st; Ok ("/", "__op_div", tok.span)
  | Token.SLASH_SLASH -> bump st; Ok ("//", "__op_idiv", tok.span)
  | Token.PERCENT -> bump st; Ok ("%", "__op_mod", tok.span)
  | Token.CARET -> bump st; Ok ("^", "__op_pow", tok.span)
  | Token.EQ_EQ -> bump st; Ok ("==", "__op_eq", tok.span)
  | Token.BANG_EQ -> bump st; Ok ("!=", "__op_ne", tok.span)
  | Token.LT -> bump st; Ok ("<", "__op_lt", tok.span)
  | Token.GT -> bump st; Ok (">", "__op_gt", tok.span)
  | Token.LT_EQ -> bump st; Ok ("<=", "__op_le", tok.span)
  | Token.GT_EQ -> bump st; Ok (">=", "__op_ge", tok.span)
  | Token.PLUS_PLUS -> bump st; Ok ("++", "__op_inc", tok.span)
  | Token.MINUS_MINUS -> bump st; Ok ("--", "__op_dec", tok.span)
  | Token.PLUS_EQ -> bump st; Ok ("+=", "__op_add_assign", tok.span)
  | Token.MINUS_EQ -> bump st; Ok ("-=", "__op_sub_assign", tok.span)
  | Token.STAR_EQ -> bump st; Ok ("*=", "__op_mul_assign", tok.span)
  | Token.SLASH_EQ -> bump st; Ok ("/=", "__op_div_assign", tok.span)
  | Token.SLASH_SLASH_EQ -> bump st; Ok ("//=", "__op_idiv_assign", tok.span)
  | Token.PERCENT_EQ -> bump st; Ok ("%=", "__op_mod_assign", tok.span)
  | Token.CARET_EQ -> bump st; Ok ("^=", "__op_pow_assign", tok.span)
  | Token.LBRACKET ->
    bump st;
    let rb = cur st in
    if rb.kind <> Token.RBRACKET then
      err_at rb (Printf.sprintf "expected ']' after '[' in operator declaration, found %s" (Token.kind_to_string rb.kind))
    else begin
      bump st;
      if (cur st).kind = Token.EQUAL then (
        let eq = cur st in
        bump st;
        Ok ("[]=", "__op_idx_set", Span.merge tok.span eq.span)
      ) else
        Ok ("[]", "__op_idx_get", Span.merge tok.span rb.span)
    end
  | _ ->
    err_at tok
      ~hint:"overloadable operators are +, -, *, /, //, %, ^, ==, !=, <, >, <=, >=, ++, --, +=, -=, *=, /=, //=, %=, ^=, [], []="
      (Printf.sprintf "expected overloadable operator after 'operator', found %s" (Token.kind_to_string tok.kind))

let parse_operator_decl hooks st ~md_vis ~is_static ~md_mod ~start_span _kw_tok =
  if md_mod <> Ast.MModNone && md_mod <> Ast.MModStatic then
    err_at (cur st) "'operator' cannot be combined with 'abstract', 'virtual', 'sealed', or 'override'"
  else
    match parse_op_symbol st with
    | Error e -> Error e
    | Ok (op_sym, raw_name, op_span) ->
      let lp = cur st in
      if lp.kind <> Token.LPAREN then
        err_at lp (Printf.sprintf "expected '(' after 'operator %s', found %s" op_sym (Token.kind_to_string lp.kind))
      else begin
        bump st;
        match Parser_decl.parse_fun_params ~hooks st with
        | Error e -> Error e
        | Ok ps ->
          let fd_name =
            match raw_name, List.length ps with
            | "plus", 1 -> "__op_pos"
            | "plus", _ -> "__op_add"
            | "minus", 1 -> "__op_neg"
            | "minus", _ -> "__op_sub"
            | n, _ -> n
          in
          let ret_res =
            if (cur st).kind = Token.COLON then begin
              bump st;
              Result.map Option.some (Parser_types.parse_type_expr st)
            end else Ok None
          in
          (match ret_res with
           | Error e -> Error e
           | Ok fd_ret ->
             let ob = cur st in
             if ob.kind <> Token.LBRACE then
               err_at ob (Printf.sprintf "expected '{' to start body of 'operator %s', found %s" op_sym (Token.kind_to_string ob.kind))
             else begin
               bump st;
               match hooks.parse_block_stmt st ob with
               | Error e -> Error e
               | Ok { Ast.desc = Ast.StmtBlock fd_body; span } ->
                 let md_fun : Ast.fun_decl =
                   { Ast.fd_name; fd_name_span = op_span; fd_type_params = []; fd_params = ps;
                     fd_ret; fd_where = []; fd_body }
                 in
                 Ok { Ast.md_vis; md_is_static = is_static; md_mod; md_fun; md_span = Span.merge start_span span }
               | Ok _ -> err_at ob "internal error: operator body must be a block"
             end)
      end
