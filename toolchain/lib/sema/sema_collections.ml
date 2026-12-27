open Sigma_common
open Sigma_syntax
open Sema_env

let rec lookup_method_hierarchy (visited : string list) (cname : string) (mname : string) : user_method option =
  if List.mem cname visited then None
  else
    match Hashtbl.find_opt user_types cname with
    | None -> None
    | Some info ->
      (match List.find_opt (fun m -> m.um_name = mname && not m.um_is_static && m.um_params = []) info.ut_methods with
       | Some m -> Some m
       | None ->
         let parents =
           (match info.ut_parent with Some p -> [ p ] | None -> []) @ info.ut_implements
         in
        List.find_map (fun p -> lookup_method_hierarchy (cname :: visited) p mname) parents)

let is_iterable_type (ty : Ty.t) : bool =
  match ty with
  | Ty.User (_, cname) ->
    (match lookup_method_hierarchy [] cname "iterator" with
     | None -> false
     | Some it_m ->
       (match it_m.um_ret with
        | Ty.User (_, it_name) ->
          (match lookup_method_hierarchy [] it_name "hasNext",
                 lookup_method_hierarchy [] it_name "next" with
           | Some hn, Some _ -> hn.um_ret = Ty.Bool
           | _ -> false)
        | _ -> false))
  | _ -> false

let desugar_foreach_iterable ~(loop_id : int) ~(span : Span.t) ~(label : (string * Span.t) option)
    ~(head : Ast.foreach_head) ~(collection : Ast.expr) ~(body : Ast.stmt) : Ast.stmt =
  let it_name = Printf.sprintf "__sgm_it_%d" loop_id in
  let mk_e desc : Ast.expr = { Ast.desc; span } in
  let it_ident = mk_e (Ast.ExprIdent it_name) in
  let it_init = mk_e (Ast.ExprCall (mk_e (Ast.ExprField (collection, "iterator")), [])) in
  let it_decl =
    {
      Ast.desc =
        Ast.StmtVarDecl
          {
            is_const = true;
            name = it_name;
            name_span = span;
            ty_annot = None;
            init = Some it_init;
          };
      span;
    }
  in
  let has_next_call = mk_e (Ast.ExprCall (mk_e (Ast.ExprField (it_ident, "hasNext")), [])) in
  let next_call = mk_e (Ast.ExprCall (mk_e (Ast.ExprField (it_ident, "next")), [])) in
  let bind_stmt =
    match head.binding with
    | Ast.ForeachVar (name, name_span) ->
      {
        Ast.desc =
          Ast.StmtVarDecl
            {
              is_const = head.is_const;
              name;
              name_span;
              ty_annot = head.ty_annot;
              init = Some next_call;
            };
        span;
      }
    | Ast.ForeachDestruct names ->
      {
        Ast.desc =
          Ast.StmtDestruct
            {
              is_const = head.is_const;
              names;
              ty_annot = head.ty_annot;
              init = Some next_call;
            };
        span;
      }
  in
  let while_body = { Ast.desc = Ast.StmtBlock [ bind_stmt; body ]; span } in
  let while_stmt =
    {
      Ast.desc = Ast.StmtWhile { label; cond = has_next_call; body = while_body };
      span;
    }
  in
  { Ast.desc = Ast.StmtBlock [ it_decl; while_stmt ]; span }
