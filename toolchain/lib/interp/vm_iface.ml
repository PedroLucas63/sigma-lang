open Vm_state

let reg_type_meta (st : state) ~(type_name : string)
    ~(fields : (string * int * string option * string option) list) ~(methods : (string * string) list) : unit =
  let vt_fields = Hashtbl.create (List.length fields + 2) in
  List.iter (fun (fn, idx, g, s) -> Hashtbl.replace vt_fields fn (idx, g, s)) fields;
  let vt_methods = Hashtbl.create (List.length methods + 2) in
  List.iter (fun (mn, mangled) -> Hashtbl.replace vt_methods mn mangled) methods;
  Hashtbl.replace st.type_vtables type_name { vt_fields; vt_methods }

let exec_call_iface (st : state) pop_n exec_call (mname : string) (argc : int) : (unit, string) result =
  match pop_n argc st.stack with
  | Some (args_rev, VUser u :: rest) ->
    (match Hashtbl.find_opt st.type_vtables u.uv_type with
     | None -> Error (Printf.sprintf "VM error: no vtable for type '%s'" u.uv_type)
     | Some vt ->
       (match Hashtbl.find_opt vt.vt_methods mname with
        | None -> Error (Printf.sprintf "VM error: method '%s' not found on '%s'" mname u.uv_type)
        | Some fn_name ->
          (match find_var st fn_name with
           | None -> Error (Printf.sprintf "VM error: function '%s' not found" fn_name)
           | Some fv ->
             st.stack <- List.rev_append args_rev (VUser u :: fv :: rest);
             let idxs = List.init (argc + 1) Fun.id in
             exec_call st idxs)))
  | _ -> Error "VM stack underflow or type error on OP_CALL_IFACE"

let exec_get_iface_prop (st : state) exec_call (pname : string) : (unit, string) result =
  match st.stack with
  | VUser u :: rest ->
    (match Hashtbl.find_opt st.type_vtables u.uv_type with
     | None -> Error (Printf.sprintf "VM error: no vtable for type '%s'" u.uv_type)
     | Some vt ->
       (match Hashtbl.find_opt vt.vt_fields pname with
        | None -> Error (Printf.sprintf "VM error: property '%s' not found on '%s'" pname u.uv_type)
        | Some (_, Some gfn, _) ->
          (match find_var st gfn with
           | None -> Error (Printf.sprintf "VM error: getter '%s' not found" gfn)
           | Some fv ->
             st.stack <- VUser u :: fv :: rest;
             exec_call st [ 0 ])
        | Some (idx, None, _) ->
          st.stack <- u.uv_fields.(idx) :: rest;
          Ok ()))
  | _ -> Error "VM stack underflow or type error on OP_GET_IFACE_PROP"

let exec_set_iface_prop (st : state) exec_call (pname : string) : (unit, string) result =
  match st.stack with
  | v :: VUser u :: rest ->
    (match Hashtbl.find_opt st.type_vtables u.uv_type with
     | None -> Error (Printf.sprintf "VM error: no vtable for type '%s'" u.uv_type)
     | Some vt ->
       (match Hashtbl.find_opt vt.vt_fields pname with
        | None -> Error (Printf.sprintf "VM error: property '%s' not found on '%s'" pname u.uv_type)
        | Some (_, _, Some sfn) ->
          (match find_var st sfn with
           | None -> Error (Printf.sprintf "VM error: setter '%s' not found" sfn)
           | Some fv ->
             st.stack <- v :: VUser u :: fv :: rest;
             exec_call st [ 0; 1 ])
        | Some (idx, _, None) ->
          u.uv_fields.(idx) <- v;
          st.stack <- v :: rest;
          Ok ()))
  | _ -> Error "VM stack underflow or type error on OP_SET_IFACE_PROP"

let reg_subtype (st : state) (sub : string) (parent : string) : unit =
  let cur = match Hashtbl.find_opt st.type_parents sub with Some ps -> ps | None -> [] in
  if not (List.mem parent cur) then Hashtbl.replace st.type_parents sub (parent :: cur)

let rec is_subtype_visited (st : state) visited actual target =
  if actual = target then true
  else if List.mem actual visited then false
  else
    match Hashtbl.find_opt st.type_parents actual with
    | None -> false
    | Some ps -> List.exists (fun p -> is_subtype_visited st (actual :: visited) p target) ps

let exec_is_type (st : state) (target : string) : (unit, string) result =
  match st.stack with
  | VUser u :: rest ->
    st.stack <- VBool (is_subtype_visited st [] u.uv_type target) :: rest;
    Ok ()
  | _ :: rest ->
    st.stack <- VBool false :: rest;
    Ok ()
  | [] -> Error "VM stack underflow on OP_IS_TYPE"

let exec_cast_type (st : state) (target : string) : (unit, string) result =
  match st.stack with
  | VUser u :: _ ->
    if is_subtype_visited st [] u.uv_type target then Ok ()
    else Error (Printf.sprintf "Runtime error: cannot cast '%s' to '%s'" u.uv_type target)
  | _ -> Error "VM stack underflow or type error on OP_CAST_TYPE"
