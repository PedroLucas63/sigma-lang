(** Sistema de tipos estáticos da linguagem Sigma. *)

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
  | Fun of fun_param list * t  (** Função/procedimento: parâmetros restantes e retorno ([Void] para [act]). *)
  | Object  (** Tipo raiz universal; qualquer valor exceto [Void] é compatível via boxing transparente. *)
  | Nullable of t  (** Tipo anulável [T?]; aceita valores de [T] ou o literal [null]. *)
  | Null  (** Tipo interno exclusivo do literal [null]; compatível apenas com [Nullable _]. *)
  | Void  (** Retorno de [act]; só aparece como retorno de [Fun] ou como tipo de chamada de [act]. *)

val iface_implements_hook : (string -> string -> bool) ref
val class_subtype_hook : (string -> string -> bool) ref
val wildcard_compat_hook : (string -> string -> bool) ref
val equal : t -> t -> bool
val is_compatible : expected:t -> actual:t -> bool
val to_string : t -> string
val of_string : string -> t option
val default_int_value : int64
val default_float_value : float
val default_decimal_value : Decimal.t
val default_bool_value : bool
val default_char_value : string
val default_string_value : string
