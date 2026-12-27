open Sigma_common
open Sigma_diagnostics
open Parser_state

let parse_opt_type_list st : (Ast.type_expr list, Diagnostic.t) result =
  if (cur st).kind <> Token.COLON then Ok []
  else begin
    bump st;
    let rec loop acc =
      match Parser_types.parse_type_expr st with
      | Error e -> Error e
      | Ok te ->
        let acc = te :: acc in
        if (cur st).kind = Token.COMMA then (bump st; loop acc)
        else Ok (List.rev acc)
    in
    loop []
  end

let parse_iface_prop_accs st : (Ast.accessor_spec list * Span.t, Diagnostic.t) result =
  let open_tok = cur st in
  bump st;
  let rec loop acc =
    let tok = cur st in
    if tok.kind = Token.RBRACE then begin
      bump st;
      if acc = [] then
        err_at open_tok "interface property accessor block cannot be empty"
      else Ok (List.rev acc, tok.span)
    end else if is_eof st then
      err_at open_tok "unclosed '{' in interface property accessor block"
    else
      let kind_res =
        match tok.kind with
        | Token.IDENT "get" -> Ok Ast.AccGet
        | Token.IDENT "set" -> Ok Ast.AccSet
        | Token.IDENT "init" -> Ok Ast.AccInit
        | _ ->
          err_at tok ~hint:"expected 'get', 'set', or 'init' in interface property"
            (Printf.sprintf "unexpected token %s in interface property" (Token.kind_to_string tok.kind))
      in
      match kind_res with
      | Error e -> Error e
      | Ok acc_kind ->
        bump st;
        (match expect_semi st tok.span with
         | Error e -> Error e
         | Ok sp ->
           let spec : Ast.accessor_spec =
             { acc_kind; acc_vis = None; acc_body = Ast.AccAuto; acc_span = sp }
           in
           loop (spec :: acc))
  in
  loop []

let parse_iface_method st kw_tok ~is_act : (Ast.method_decl, Diagnostic.t) result =
  let kw = if is_act then "act" else "fn" in
  let name_tok = cur st in
  match name_tok.kind with
  | Token.IDENT fd_name ->
    bump st;
    (match Parser_generics.parse_opt_type_params st with
     | Error e -> Error e
     | Ok fd_type_params ->
       if (cur st).kind <> Token.LPAREN then
         err_at (cur st) (Printf.sprintf "expected '(' after '%s %s'" kw fd_name)
       else begin
         bump st;
         match Parser_decl.parse_fun_params st with
         | Error e -> Error e
         | Ok fd_params ->
           let ret_res =
             if is_act then Ok None
             else if (cur st).kind <> Token.COLON then
               err_at (cur st) ~hint:(Printf.sprintf "annotate return type, e.g. 'fun %s(...): int;'" fd_name)
                 (Printf.sprintf "expected ':' and return type in interface method '%s'" fd_name)
             else (bump st; Result.map (fun t -> Some t) (Parser_types.parse_type_expr st))
           in
           match ret_res with
           | Error e -> Error e
           | Ok fd_ret ->
             (match Parser_generics.parse_opt_where_clauses ~parse_type_expr:Parser_types.parse_type_expr st with
              | Error e -> Error e
              | Ok fd_where ->
                if (cur st).kind = Token.LBRACE then
                  err_at (cur st) ~hint:"end interface method signatures with ';'"
                    (Printf.sprintf "interface method '%s' cannot have a body" fd_name)
                else
                  match expect_semi st kw_tok.Token.span with
                  | Error e -> Error e
                  | Ok full_span ->
                    let fd : Ast.fun_decl =
                      { fd_name; fd_name_span = name_tok.Token.span; fd_type_params;
                        fd_params; fd_ret; fd_where; fd_body = [] }
                    in
                    Ok { Ast.md_vis = Some Ast.VisPublic; md_is_static = false; md_mod = Ast.MModNone; md_fun = fd; md_span = full_span })
       end)
  | _ ->
    err_at name_tok (Printf.sprintf "expected method name after '%s'" kw)

let parse_iface_prop st name_tok field_name : (Ast.field_decl, Diagnostic.t) result =
  if (cur st).kind <> Token.COLON then
    err_at (cur st) (Printf.sprintf "expected ':' after property name '%s' in interface" field_name)
  else begin
    bump st;
    match Parser_types.parse_type_expr st with
    | Error e -> Error e
    | Ok field_type ->
      if (cur st).kind <> Token.LBRACE then
        err_at (cur st) ~hint:(Printf.sprintf "declare accessors, e.g. '%s: %s { get; }'" field_name (Ast.type_expr_to_string field_type))
          (Printf.sprintf "expected '{ get; ... }' for property '%s' in interface" field_name)
      else
        match parse_iface_prop_accs st with
        | Error e -> Error e
        | Ok (accs, end_sp) ->
          let full_span =
            if (cur st).kind = Token.SEMI then
              let st_tok = cur st in
              bump st;
              Span.merge name_tok.Token.span st_tok.span
            else Span.merge name_tok.Token.span end_sp
          in
          Ok
            { Ast.field_vis = Some Ast.VisPublic; field_is_weak = false; field_is_positional = false; field_name;
              field_span = full_span; field_type; field_accessors = Some accs; field_default = None }
  end

let parse_interface_decl st ~td_vis ~start_span ~td_type_params name name_tok : (Ast.stmt, Diagnostic.t) result =
  match parse_opt_type_list st with
  | Error e -> Error e
  | Ok td_implements ->
    (match Parser_generics.parse_opt_where_clauses ~parse_type_expr:Parser_types.parse_type_expr st with
     | Error e -> Error e
     | Ok td_where ->
       let open_tok = cur st in
       if open_tok.kind <> Token.LBRACE then
         err_at open_tok (Printf.sprintf "expected '{' after 'interface %s'" name)
       else begin
         bump st;
         let rec loop fields methods =
           let tok = cur st in
           if tok.kind = Token.RBRACE then begin
             bump st;
             let td : Ast.type_decl =
               { td_vis; td_mod = Ast.ModNone; td_kind = Ast.KindInterface; td_name = name; td_name_span = name_tok.Token.span;
                 td_type_params; td_implements; td_where; td_ctor_params = None;
                 td_fields = List.rev fields; td_ctors = []; td_methods = List.rev methods; td_nested = []; td_enums = [] }
             in
             Ok { Ast.desc = Ast.StmtTypeDecl td; span = Span.merge start_span tok.span }
           end else if is_eof st then
             err_at open_tok (Printf.sprintf "unclosed '{' in interface '%s'" name)
           else
             match tok.kind with
             | Token.KW_FUN ->
               bump st;
               (match parse_iface_method st tok ~is_act:false with
                | Error e -> Error e
                | Ok m -> loop fields (m :: methods))
             | Token.KW_ACT ->
               bump st;
               (match parse_iface_method st tok ~is_act:true with
                | Error e -> Error e
                | Ok m -> loop fields (m :: methods))
             | Token.IDENT pname ->
               bump st;
               (match parse_iface_prop st tok pname with
                | Error e -> Error e
                | Ok f -> loop (f :: fields) methods)
             | _ ->
               err_at tok ~hint:"declare 'fn', 'act', or 'prop: Type { get; }' inside interface"
                 (Printf.sprintf "unexpected token %s in interface '%s'" (Token.kind_to_string tok.kind) name)
         in
         loop [] []
       end)
