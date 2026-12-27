open Sigma_common

type param_mode =
  | ParamVal
  | ParamRef
  | ParamOut

type user_type_kind =
  | KindClass
  | KindStruct
  | KindRecord
  | KindInterface
  | KindEnum

type fun_param = {
  pty : t;
  pmode : param_mode;
}

and t =
  | Int
  | Float
  | Double
  | Decimal
  | Bool
  | Char
  | String
  | Tuple of t list
  | Array of t * int
  | DynArray of t
  | User of user_type_kind * string
  | WildcardUser of user_type_kind * string
  | Fun of fun_param list * t
  | Object
  | Nullable of t
  | Null
  | Void

let rec equal a b =
  match a, b with
  | Int, Int
  | Float, Float
  | Double, Double
  | Decimal, Decimal
  | Bool, Bool
  | Char, Char
  | String, String -> true
  | Tuple xs, Tuple ys ->
    List.length xs = List.length ys && List.for_all2 equal xs ys
  | Array (ta, na), Array (tb, nb) ->
    na = nb && equal ta tb
  | DynArray ta, DynArray tb ->
    equal ta tb
  | User (ka, na), User (kb, nb) ->
    ka = kb && na = nb
  | WildcardUser (ka, na), WildcardUser (kb, nb) ->
    ka = kb && na = nb
  | Fun (pa, ra), Fun (pb, rb) ->
    List.length pa = List.length pb
    && List.for_all2 (fun p1 p2 -> p1.pmode = p2.pmode && equal p1.pty p2.pty) pa pb
    && equal ra rb
  | Object, Object
  | Null, Null
  | Void, Void -> true
  | Nullable a', Nullable b' -> equal a' b'
  | (Int | Float | Double | Decimal | Bool | Char | String | Tuple _ | Array _ | DynArray _ | User _ | WildcardUser _ | Fun _ | Object | Nullable _ | Null | Void), _ -> false

let iface_implements_hook : (string -> string -> bool) ref = ref (fun _ _ -> false)
let class_subtype_hook : (string -> string -> bool) ref = ref (fun _ _ -> false)
let wildcard_compat_hook : (string -> string -> bool) ref = ref (fun _ _ -> false)

let rec is_compatible ~expected ~actual =
  match expected, actual with
  | Object, (Void | Null | Nullable _) -> false
  | Object, _ -> true
  | Nullable _, Null -> true
  | Nullable e', Nullable a' -> is_compatible ~expected:e' ~actual:a'
  | Nullable e', a' -> is_compatible ~expected:e' ~actual:a'
  | _, (Null | Nullable _) -> false
  | DynArray e', Array (a', _) -> equal e' a'
  | User (KindInterface, iname), User (_, cname) ->
    iname = cname || !iface_implements_hook cname iname
  | User (KindClass, bname), User (KindClass, cname) ->
    bname = cname || !class_subtype_hook cname bname
  | WildcardUser (KindInterface, iname), User (_, cname) ->
    cname = iname || String.starts_with ~prefix:(iname ^ "__") cname || !iface_implements_hook cname iname
  | WildcardUser (ke, ne), User (ka, na) ->
    ke = ka && (na = ne || String.starts_with ~prefix:(ne ^ "__") na || !wildcard_compat_hook ne na)
  | WildcardUser (ke, ne), WildcardUser (ka, na) ->
    ke = ka && ne = na
  | Tuple xs, Tuple ys ->
    List.length xs = List.length ys
    && List.for_all2 (fun e a -> is_compatible ~expected:e ~actual:a) xs ys
  | Array (te, ne), Array (ta, na) ->
    ne = na && is_compatible ~expected:te ~actual:ta
  | DynArray te, DynArray ta ->
    is_compatible ~expected:te ~actual:ta
  | Fun (pe, re), Fun (pa, ra) ->
    List.length pe = List.length pa
    && List.for_all2 (fun p1 p2 -> p1.pmode = p2.pmode && is_compatible ~expected:p1.pty ~actual:p2.pty) pe pa
    && is_compatible ~expected:re ~actual:ra
  | _ -> equal expected actual

let rec to_string = function
  | Int -> "int"
  | Float -> "float"
  | Double -> "double"
  | Decimal -> "decimal"
  | Bool -> "bool"
  | Char -> "char"
  | String -> "str"
  | Tuple tys ->
    "(" ^ String.concat ", " (List.map to_string tys) ^ ")"
  | User (_, name) -> name
  | WildcardUser (_, name) -> name ^ "<?>"
  | Object -> "object"
  | Nullable inner -> to_string inner ^ "?"
  | Null -> "null"
  | Void -> "void"
  | Fun (params, ret) ->
    let p_strs =
      List.map
        (fun p ->
          let pfx =
            match p.pmode with
            | ParamVal -> ""
            | ParamRef -> "ref "
            | ParamOut -> "out "
          in
          pfx ^ to_string p.pty)
        params
    in
    to_string ret ^ "(" ^ String.concat ", " p_strs ^ ")"
  | Array _ as arr_ty ->
    let rec collect_dims acc = function
      | Array (inner, n) ->
        collect_dims (Printf.sprintf "[%d]" n :: acc) inner
      | base -> (to_string base, List.rev acc)
    in
    let base_s, dims = collect_dims [] arr_ty in
    base_s ^ String.concat "" dims
  | DynArray inner -> to_string inner ^ "[]"

let of_string = function
  | "int" -> Some Int
  | "float" -> Some Float
  | "double" -> Some Double
  | "decimal" -> Some Decimal
  | "bool" -> Some Bool
  | "char" -> Some Char
  | "str" -> Some String
  | "object" -> Some Object
  | _ -> None

let default_int_value = 0L
let default_float_value = 0.0
let default_decimal_value = Decimal.zero
let default_bool_value = false
let default_char_value = ""
let default_string_value = ""
