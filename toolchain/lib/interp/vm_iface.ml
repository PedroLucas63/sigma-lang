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

let value_matches_type (st : state) (v : value) (target : string) : bool =
  if target = "object" then true
  else
    match v, target with
    | VInt _, "int"
    | VFloat _, "float"
    | VDouble _, "double"
    | VDecimal _, "decimal"
    | VBool _, "bool"
    | VChar _, "char"
    | VString _, "str" -> true
    | VUser u, t -> is_subtype_visited st [] u.uv_type t
    | _ -> false

let exec_is_null (st : state) : (unit, string) result =
  match st.stack with
  | VNull :: rest -> st.stack <- VBool true :: rest; Ok ()
  | _ :: rest -> st.stack <- VBool false :: rest; Ok ()
  | [] -> Error "VM stack underflow on OP_IS_NULL"

let exec_as_type (st : state) (target : string) : (unit, string) result =
  match st.stack with
  | v :: rest ->
    st.stack <- (if value_matches_type st v target then v else VNull) :: rest;
    Ok ()
  | [] -> Error "VM stack underflow on OP_AS_TYPE"

let exec_is_type (st : state) (target : string) : (unit, string) result =
  match st.stack with
  | v :: rest ->
    st.stack <- VBool (value_matches_type st v target) :: rest;
    Ok ()
  | [] -> Error "VM stack underflow on OP_IS_TYPE"

let exec_cast_type (st : state) (target : string) : (unit, string) result =
  match st.stack with
  | v :: _ ->
    if value_matches_type st v target then Ok ()
    else
      let actual =
        match v with
        | VInt _ -> "int" | VFloat _ -> "float" | VDouble _ -> "double"
        | VDecimal _ -> "decimal" | VBool _ -> "bool" | VChar _ -> "char"
        | VString _ -> "str" | VUser u -> u.uv_type | VNull -> "null"
        | VTuple _ -> "tuple" | VArray _ -> "array" | VFun _ -> "fn" | VRef _ -> "ref"
      in
      Error (Printf.sprintf "Runtime error: cannot cast '%s' to '%s'" actual target)
  | [] -> Error "VM stack underflow on OP_CAST_TYPE"

let hash_mix h x =
  let h1 = Int64.logxor h x in
  Int64.mul h1 0x100000001b3L

let hash_string (s : string) : int64 =
  let h = ref 0xcbf29ce484222325L in
  String.iter (fun c -> h := hash_mix !h (Int64.of_int (Char.code c))) s;
  !h

let rec value_hash (v : value) : int64 =
  match v with
  | VInt i -> hash_mix 0x9e3779b97f4a7c15L i
  | VFloat f -> hash_mix 0x9e3779b97f4a7c15L (Int64.bits_of_float f)
  | VDouble d -> hash_mix 0x9e3779b97f4a7c15L (Int64.bits_of_float d)
  | VDecimal m -> hash_string (Sigma_common.Decimal.to_string m)
  | VBool b -> if b then 1231L else 1237L
  | VChar c -> hash_string c
  | VString s -> hash_string s
  | VNull -> 0L
  | VTuple arr | VArray arr ->
    Array.fold_left (fun acc x -> hash_mix acc (value_hash x)) 0xcbf29ce484222325L arr
  | VUser u ->
    if u.uv_kind = Sigma_sema.Ty.KindClass then
      Int64.of_int (Hashtbl.hash u)
    else
      let h0 = hash_string u.uv_type in
      Array.fold_left (fun acc x -> hash_mix acc (value_hash x)) h0 u.uv_fields
  | VFun f -> Int64.of_int (Hashtbl.hash f)
  | VRef r -> value_hash !r

let find_obj_override (st : state) (u : user_value) (keys : string list) : value option =
  match Hashtbl.find_opt st.type_vtables u.uv_type with
  | None -> None
  | Some vt ->
    let rec go = function
      | [] -> None
      | k :: ks ->
        (match Hashtbl.find_opt vt.vt_methods k with
         | Some fn_name -> find_var st fn_name
         | None -> go ks)
    in
    go keys

let exec_obj_to_str (st : state) exec_call : (unit, string) result =
  match st.stack with
  | VUser u :: rest ->
    (match find_obj_override st u [ "toString()"; "toString" ] with
     | Some fv ->
       st.stack <- VUser u :: fv :: rest;
       exec_call st [ 0 ]
     | None ->
       st.stack <- VString (value_to_string (VUser u)) :: rest;
       Ok ())
  | v :: rest ->
    st.stack <- VString (value_to_string v) :: rest;
    Ok ()
  | [] -> Error "VM stack underflow on OP_OBJ_TO_STR"

let exec_obj_hash (st : state) exec_call : (unit, string) result =
  match st.stack with
  | VUser u :: rest ->
    (match find_obj_override st u [ "hash()"; "hash" ] with
     | Some fv ->
       st.stack <- VUser u :: fv :: rest;
       exec_call st [ 0 ]
     | None ->
       st.stack <- VInt (value_hash (VUser u)) :: rest;
       Ok ())
  | v :: rest ->
    st.stack <- VInt (value_hash v) :: rest;
    Ok ()
  | [] -> Error "VM stack underflow on OP_OBJ_HASH"

let exec_obj_equals (st : state) exec_call : (unit, string) result =
  match st.stack with
  | rhs :: VUser u :: rest ->
    (match find_obj_override st u [ "equals(object)"; "equals" ] with
     | Some fv ->
       st.stack <- rhs :: VUser u :: fv :: rest;
       exec_call st [ 0; 1 ]
     | None ->
       st.stack <- VBool (value_equal (VUser u) rhs) :: rest;
       Ok ())
  | rhs :: lhs :: rest ->
    st.stack <- VBool (value_equal lhs rhs) :: rest;
    Ok ()
  | _ -> Error "VM stack underflow on OP_OBJ_EQUALS"
