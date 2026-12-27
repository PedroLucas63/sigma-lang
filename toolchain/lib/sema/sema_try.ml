open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let in_catch_depth = ref 0

let exception_src =
  "class Exception {\n\
  \  pub message: str;\n\
  \  pub Exception(message: str) { self.message = message; }\n\
  \  override fn toString(): str { return self.message; }\n\
   }\n"

let has_exception_decl (prog : Ast.program) =
  List.exists
    (function
      | { Ast.desc = Ast.StmtTypeDecl { td_name = "Exception"; _ }; _ } -> true
      | { Ast.desc = Ast.StmtVis (_, { Ast.desc = Ast.StmtTypeDecl { td_name = "Exception"; _ }; _ }); _ } -> true
      | _ -> false)
    prog

let with_exception_class (prog : Ast.program) : Ast.program =
  if has_exception_decl prog then prog
  else
    let src = Source.of_string ~filename:"<builtin:exception>" ~content:exception_src in
    match Lexer.tokenize src with
    | Error _ -> prog
    | Ok toks ->
      (match Parser.parse toks with
       | Error _ -> prog
       | Ok exn_ast -> exn_ast @ prog)

let is_exception_subtype cname =
  cname = "Exception" || Sema_inheritance.is_class_subtype cname "Exception"

let common_exn_supertype names =
  let rec anc visited cname =
    if List.mem cname visited then List.rev visited
    else match Hashtbl.find_opt user_types cname with
      | Some { ut_parent = Some p; _ } -> anc (cname :: visited) p
      | _ -> List.rev (cname :: visited)
  in
  match names with
  | [] -> Ty.User (Ty.KindClass, "Exception")
  | first :: rest ->
    let common =
      List.fold_left
        (fun acc cname ->
          let a = anc [] cname in
          List.filter (fun x -> List.mem x a) acc)
        (anc [] first) rest
    in
    match common with
    | top :: _ -> Ty.User (Ty.KindClass, top)
    | [] -> Ty.User (Ty.KindClass, "Exception")

let check_block hooks env loop_stack next_loop_id stmts =
  let bvars = ref [] and ts = ref [] and errs = ref [] in
  List.iter
    (fun s ->
      match hooks.check_stmt env bvars loop_stack next_loop_id s with
      | Ok t -> ts := t :: !ts
      | Error es -> errs := List.rev_append es !errs)
    stmts;
  List.iter (Hashtbl.remove env) !bvars;
  (List.rev !ts, List.rev !errs)

let check_try_stmt hooks env _scope_vars loop_stack next_loop_id span try_body try_handlers try_finally =
  let errs = ref [] in
  let ttry_body, body_errs = check_block hooks (Hashtbl.copy env) loop_stack next_loop_id try_body in
  errs := List.rev_append body_errs !errs;
  let thandlers =
    List.filter_map
      (fun (h : Ast.exn_handler) ->
        let tnames = ref [] and h_ok = ref true in
        List.iter
          (fun te ->
            match Sema_types.resolve_type_expr te None with
            | Error d -> h_ok := false; errs := d :: !errs
            | Ok (Ty.User (Ty.KindClass, cname)) when is_exception_subtype cname ->
              tnames := cname :: !tnames
            | Ok other ->
              h_ok := false;
              errs :=
                Diagnostic.error ~code:"E0164" ~span:(Ast.type_expr_span te)
                  ~hint:"exception types in 'catch'/'rethrow' must be 'Exception' or a subclass of 'Exception'"
                  (Printf.sprintf "type '%s' is not 'Exception' or a subclass" (Ty.to_string other))
                :: !errs)
          h.eh_types;
        if not !h_ok then None
        else
          let names = List.rev !tnames in
          let h_env = Hashtbl.copy env in
          let teh_bind =
            match h.eh_bind with
            | None -> None
            | Some (bn, bsp) ->
              let bty = common_exn_supertype names in
              Hashtbl.replace h_env bn { ty = bty; decl_span = bsp; is_const = true; const_kind = ShallowConst; is_ref_param = false; const_int = None };
              Some (bn, bty)
          in
          let prev_depth = !in_catch_depth in
          if h.eh_kind = Ast.HandlerCatch then incr in_catch_depth;
          let teh_body, herrs = check_block hooks h_env loop_stack next_loop_id h.eh_body in
          in_catch_depth := prev_depth;
          errs := List.rev_append herrs !errs;
          Some { Typed_ast.teh_is_rethrow = (h.eh_kind = Ast.HandlerRethrow); teh_bind; teh_types = names; teh_body })
      try_handlers
  in
  let ttry_finally =
    match try_finally with
    | None -> None
    | Some fstmts ->
      let tfs, ferrs = check_block hooks (Hashtbl.copy env) loop_stack next_loop_id fstmts in
      errs := List.rev_append ferrs !errs;
      Some tfs
  in
  match List.rev !errs with
  | _ :: _ as es -> Error es
  | [] -> Ok { Typed_ast.desc = Typed_ast.TStmtTry { ttry_body; ttry_handlers = thandlers; ttry_finally }; span }

let check_throw_stmt hooks env span e =
  match hooks.check_expr env e with
  | Error d -> Error [ d ]
  | Ok te ->
    (match te.ty with
     | Ty.User (Ty.KindClass, cname) when is_exception_subtype cname ->
       Ok { Typed_ast.desc = Typed_ast.TStmtThrow te; span }
     | other ->
       Error
         [ Diagnostic.error ~code:"E0163" ~span:te.span
             ~hint:"only 'Exception' or a subclass of 'Exception' can be thrown (e.g. 'throw new Exception(\"msg\");')"
             (Printf.sprintf "cannot throw value of type '%s'; expected 'Exception' or a subclass" (Ty.to_string other)) ])

let check_rethrow_stmt span =
  if !in_catch_depth <= 0 then
    Error
      [ Diagnostic.error ~code:"E0167" ~span
          ~hint:"use 'rethrow;' only inside a 'catch' block"
          "'rethrow' can only be used inside a 'catch' block" ]
  else
    Ok { Typed_ast.desc = Typed_ast.TStmtRethrow; span }
