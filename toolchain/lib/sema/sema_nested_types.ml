open Sigma_common
open Sigma_diagnostics
open Sigma_syntax
open Sema_env

let vis_str = function
  | Ast.VisPublic -> "public"
  | Ast.VisInternal -> "internal"
  | Ast.VisProtected -> "protected"
  | Ast.VisPrivate -> "private"

let ty_kind_of_ast = function
  | Ast.KindClass -> Ty.KindClass
  | Ast.KindStruct -> Ty.KindStruct
  | Ast.KindRecord -> Ty.KindRecord
  | Ast.KindInterface -> Ty.KindInterface
  | Ast.KindEnum -> Ty.KindEnum

let enclosing_prefixes (cur : string) : string list =
  let rec loop acc s =
    let acc' = s :: acc in
    match String.rindex_opt s '.' with
    | None -> List.rev acc'
    | Some idx -> loop acc' (String.sub s 0 idx)
  in
  loop [] cur

let lookup_in_ctx (find_fn : string -> 'a option) (name : string) : 'a option =
  match find_fn name with
  | Some _ as hit -> hit
  | None ->
    (match !current_type_ctx with
     | None -> None
     | Some (cur_t, _, _) ->
       let rec try_prefixes = function
         | [] -> None
         | p :: rest ->
           (match find_fn (p ^ "." ^ name) with
            | Some _ as hit -> hit
            | None -> try_prefixes rest)
       in
       try_prefixes (enclosing_prefixes cur_t))

let lookup_user_type (name : string) : user_type_info option =
  lookup_in_ctx (Hashtbl.find_opt user_types) name

let lookup_generic_type (name : string) : Ast.type_decl option =
  lookup_in_ctx (Hashtbl.find_opt Sema_generics.generic_types) name

let check_type_access ~(span : Span.t) (info : user_type_info) : (unit, Diagnostic.t) result =
  match String.rindex_opt info.ut_name '.' with
  | None -> Ok ()
  | Some idx ->
    let parent = String.sub info.ut_name 0 idx in
    match info.ut_vis with
    | Ast.VisPublic | Ast.VisInternal -> Ok ()
    | Ast.VisProtected | Ast.VisPrivate ->
      (match !current_type_ctx with
       | Some (cur_t, _, _)
         when cur_t = parent || String.starts_with ~prefix:(parent ^ ".") cur_t ->
         Ok ()
       | _ ->
         Error
           (Diagnostic.error ~code:"E0124" ~span
              (Printf.sprintf "nested type '%s' is %s and inaccessible"
                 info.ut_name (vis_str info.ut_vis))))

let rec collect_dotted_expr (e : Ast.expr) : (string * string list) option =
  match e.desc with
  | Ast.ExprIdent id -> Some (id, [ id ])
  | Ast.ExprField (base, fld) ->
    (match collect_dotted_expr base with
     | Some (root, parts) -> Some (root, parts @ [ fld ])
     | None -> None)
  | _ -> None

let type_path_of_expr (env : env) (e : Ast.expr) : string option =
  match collect_dotted_expr e with
  | None -> None
  | Some (root, parts) ->
    if Hashtbl.mem env root then None
    else
      let full = String.concat "." parts in
      if Hashtbl.mem module_aliases root
         || Option.is_some (lookup_user_type full)
         || Option.is_some (lookup_generic_type full)
      then Some full
      else None

let qualify_type_decl ~(outer_name : string) (ntd : Ast.type_decl) : Ast.type_decl =
  let qname = outer_name ^ "." ^ ntd.td_name in
  let td_vis = Some (Option.value ~default:Ast.VisPrivate ntd.td_vis) in
  { ntd with td_name = qname; td_vis }

let preregister_nested ~(outer_td : Ast.type_decl) ~(seen_members : (string, unit) Hashtbl.t)
    : (Ast.type_decl list, Diagnostic.t list) result =
  let errs = ref [] in
  let q_decls = ref [] in
  List.iter
    (fun (ntd : Ast.type_decl) ->
      if Hashtbl.mem seen_members ntd.td_name then
        errs := Diagnostic.error ~code:"E0103" ~span:ntd.td_name_span
                  (Printf.sprintf "duplicate member or nested type '%s' in '%s'"
                     ntd.td_name outer_td.td_name) :: !errs
      else begin
        Hashtbl.replace seen_members ntd.td_name ();
        let qtd = qualify_type_decl ~outer_name:outer_td.td_name ntd in
        if qtd.td_type_params = [] then begin
          if Hashtbl.mem user_types qtd.td_name then
            errs := Diagnostic.error ~code:"E0103" ~span:qtd.td_name_span
                      (Printf.sprintf "nested type '%s' is already defined" qtd.td_name) :: !errs
          else begin
            let nvis = Option.value ~default:Ast.VisPrivate qtd.td_vis in
            Hashtbl.replace user_types qtd.td_name
              { ut_kind = ty_kind_of_ast qtd.td_kind; ut_mod = qtd.td_mod; ut_vis = nvis;
                ut_name = qtd.td_name; ut_span = qtd.td_name_span;
                ut_parent = None; ut_implements = []; ut_fields = []; ut_ctors = []; ut_methods = [] };
            q_decls := qtd :: !q_decls
          end
        end else
          q_decls := qtd :: !q_decls
      end)
    outer_td.td_nested;
  List.iter
    (fun (ed : Ast.enum_decl) ->
      if Hashtbl.mem seen_members ed.ed_name then
        errs := Diagnostic.error ~code:"E0103" ~span:ed.ed_name_span
                  (Printf.sprintf "duplicate member or nested enum '%s' in '%s'" ed.ed_name outer_td.td_name) :: !errs
      else Hashtbl.replace seen_members ed.ed_name ())
    outer_td.td_enums;
  match List.rev !errs with
  | _ :: _ as es -> Error es
  | [] -> Ok (List.rev !q_decls)

let flatten_top_type_blocks (stmts : Typed_ast.stmt list) : Typed_ast.stmt list =
  let rec is_only_type_decls s =
    match s.Typed_ast.desc with
    | Typed_ast.TStmtTypeDecl _ -> true
    | Typed_ast.TStmtVarDecl v when String.starts_with ~prefix:"__sgm_ev_" v.name -> true
    | Typed_ast.TStmtBlock ss -> List.for_all is_only_type_decls ss
    | _ -> false
  in
  let rec flatten s =
    match s.Typed_ast.desc with
    | Typed_ast.TStmtBlock ss when is_only_type_decls s ->
      List.concat_map flatten ss
    | _ -> [ s ]
  in
  List.concat_map flatten stmts

let check_registered_nested ~check_type_decl ~check_enum_decl hooks (env : env)
    ~(outer_td : Ast.type_decl) ~(outer_kind : Ty.user_type_kind)
    (q_decls : Ast.type_decl list) : (Typed_ast.stmt list, Diagnostic.t list) result =
  let saved_ctx = !current_type_ctx in
  current_type_ctx := Some (outer_td.td_name, outer_kind, true);
  let results = ref [] in
  let check_errs = ref [] in
  List.iter
    (fun (qtd : Ast.type_decl) ->
      if qtd.td_type_params = [] then Hashtbl.remove user_types qtd.td_name;
      match check_type_decl hooks env ~is_top_level:true qtd.td_name_span qtd with
      | Error es -> check_errs := List.rev_append es !check_errs
      | Ok ts -> results := ts :: !results)
    q_decls;
  List.iter
    (fun (ed : Ast.enum_decl) ->
      let qed = { ed with ed_name = outer_td.td_name ^ "." ^ ed.ed_name; ed_vis = Some (Option.value ~default:Ast.VisPrivate ed.ed_vis) } in
      match check_enum_decl hooks env ~is_top_level:true qed.ed_name_span qed with
      | Error es -> check_errs := List.rev_append es !check_errs
      | Ok ts -> results := ts :: !results)
    outer_td.td_enums;
  current_type_ctx := saved_ctx;
  match List.rev !check_errs with
  | _ :: _ as es -> Error es
  | [] -> Ok (flatten_top_type_blocks (List.rev !results))

let wrap_with_nested ~span nested_stmts main_stmt =
  match nested_stmts with
  | [] -> main_stmt
  | _ -> { Typed_ast.desc = Typed_ast.TStmtBlock (nested_stmts @ [ main_stmt ]); span }
