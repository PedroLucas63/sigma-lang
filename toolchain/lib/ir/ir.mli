(** Representação Intermediária (IR) linear e tipada da Sigma. *)

open Sigma_common
open Sigma_syntax
open Sigma_sema

type opcode =
  | OP_CONST_I64 of int64
  | OP_CONST_F32 of float
  | OP_CONST_F64 of float
  | OP_CONST_DEC of Decimal.t
  | OP_CONST_BOOL of bool
  | OP_CONST_CHAR of string
  | OP_CONST_STR of string
  | OP_CONST_NULL
  | OP_MAKE_TUPLE of int
  | OP_MAKE_ARRAY of int
  | OP_SPREAD
  | OP_INDEX_GET
  | OP_INDEX_SET
  | OP_ARRAY_LEN
  | OP_GET_ARGS
  | OP_SET_EXIT_CODE
  | OP_ARRAY_CONCAT
  | OP_ARRAY_REPEAT
  | OP_TO_STR
  | OP_FMT_SPEC of Ast.format_spec
  | OP_CONCAT_STR of int
  | OP_INPUT_PACK of {
      ip_has_prompt : bool;
      ip_has_mask : bool;
      ip_targets : Ty.t list;
    }
  | OP_I64_TO_F32
  | OP_I64_TO_F64
  | OP_I64_TO_DEC
  | OP_F32_TO_F64
  | OP_NEG_I64
  | OP_NEG_F32
  | OP_NEG_F64
  | OP_NEG_DEC
  | OP_ADD_I64
  | OP_ADD_F32
  | OP_ADD_F64
  | OP_ADD_DEC
  | OP_SUB_I64
  | OP_SUB_F32
  | OP_SUB_F64
  | OP_SUB_DEC
  | OP_MUL_I64
  | OP_MUL_F32
  | OP_MUL_F64
  | OP_MUL_DEC
  | OP_DIV_F32
  | OP_DIV_F64
  | OP_DIV_DEC
  | OP_IDIV_I64
  | OP_IDIV_F32
  | OP_IDIV_F64
  | OP_IDIV_DEC
  | OP_MOD_I64
  | OP_MOD_F32
  | OP_MOD_F64
  | OP_MOD_DEC
  | OP_POW_I64
  | OP_POW_F32
  | OP_POW_F64
  | OP_POW_DEC
  | OP_CHAR_ADD_I64
  | OP_CHAR_SUB_I64
  | OP_CHAR_DIFF
  | OP_REPEAT_STR
  | OP_NOT_BOOL
  | OP_AND_BOOL
  | OP_OR_BOOL
  | OP_XOR_BOOL
  | OP_NOT_I64
  | OP_AND_I64
  | OP_OR_I64
  | OP_XOR_I64
  | OP_SHL_I64
  | OP_SHR_I64
  | OP_EQ_I64
  | OP_EQ_F32
  | OP_EQ_F64
  | OP_EQ_DEC
  | OP_EQ_BOOL
  | OP_EQ_CHAR
  | OP_EQ_STR
  | OP_EQ_OBJ
  | OP_NE_I64
  | OP_NE_F32
  | OP_NE_F64
  | OP_NE_DEC
  | OP_NE_BOOL
  | OP_NE_CHAR
  | OP_NE_STR
  | OP_NE_OBJ
  | OP_NEW_USER of {
      type_name : string;
      kind : Ty.user_type_kind;
      field_count : int;
    }
  | OP_GET_FIELD of int
  | OP_SET_FIELD of int
  | OP_COPY_STRUCT
  | OP_LT_I64
  | OP_LT_F32
  | OP_LT_F64
  | OP_LT_DEC
  | OP_LT_CHAR
  | OP_GT_I64
  | OP_GT_F32
  | OP_GT_F64
  | OP_GT_DEC
  | OP_GT_CHAR
  | OP_LE_I64
  | OP_LE_F32
  | OP_LE_F64
  | OP_LE_DEC
  | OP_LE_CHAR
  | OP_GE_I64
  | OP_GE_F32
  | OP_GE_F64
  | OP_GE_DEC
  | OP_GE_CHAR
  | OP_JUMP of int
  | OP_JUMP_IF_FALSE of int
  | OP_JUMP_IF_TRUE of int
  | OP_SET_TEMP of int
  | OP_GET_TEMP of int
  | OP_DEF_GLOBAL_I64 of string
  | OP_DEF_GLOBAL_F32 of string
  | OP_DEF_GLOBAL_F64 of string
  | OP_DEF_GLOBAL_DEC of string
  | OP_DEF_GLOBAL_BOOL of string
  | OP_DEF_GLOBAL_CHAR of string
  | OP_DEF_GLOBAL_STR of string
  | OP_DEF_GLOBAL_OBJ of string
  | OP_GET_GLOBAL_I64 of string
  | OP_GET_GLOBAL_F32 of string
  | OP_GET_GLOBAL_F64 of string
  | OP_GET_GLOBAL_DEC of string
  | OP_GET_GLOBAL_BOOL of string
  | OP_GET_GLOBAL_CHAR of string
  | OP_GET_GLOBAL_STR of string
  | OP_GET_GLOBAL_OBJ of string
  | OP_GET_REF of string
  | OP_SET_GLOBAL_I64 of string
  | OP_SET_GLOBAL_F32 of string
  | OP_SET_GLOBAL_F64 of string
  | OP_SET_GLOBAL_DEC of string
  | OP_SET_GLOBAL_BOOL of string
  | OP_SET_GLOBAL_CHAR of string
  | OP_SET_GLOBAL_STR of string
  | OP_SET_GLOBAL_OBJ of string
  | OP_UNDEF_GLOBAL of string
  | OP_POP
  | OP_MAKE_FUN of {
      entry : int;
      fname : string;
      params : string list;
      captures : string list;
    }
  | OP_CALL of int list
  | OP_CALL_EXTERN of {
      ext_lang : string;
      ext_from : string option;
      ext_symbol : string;
      ext_params : Sigma_sema.Ty.t list;
      ext_ret : Sigma_sema.Ty.t;
    }
  | OP_REG_TYPE_META of {
      rtm_type : string;
      rtm_fields : (string * int * string option * string option) list;
      rtm_methods : (string * string) list;
    }
  | OP_CALL_IFACE of string * int
  | OP_GET_IFACE_PROP of string
  | OP_SET_IFACE_PROP of string
  | OP_REG_SUBTYPE of string * string
  | OP_IS_TYPE of string
  | OP_CAST_TYPE of string
  | OP_OBJ_TO_STR
  | OP_OBJ_EQUALS
  | OP_OBJ_HASH
  | OP_IS_NULL
  | OP_AS_TYPE of string
  | OP_TRY_ENTER of int
  | OP_TRY_EXIT
  | OP_THROW
  | OP_GET_EXN
  | OP_RETURN
  | OP_RETURN_VOID
  | OP_PRINT_I64
  | OP_PRINT_F32
  | OP_PRINT_F64
  | OP_PRINT_DEC
  | OP_PRINT_BOOL
  | OP_PRINT_CHAR
  | OP_PRINT_STR
  | OP_PRINT_OBJ
  | OP_PRINT_SPACE
  | OP_PRINT_NEWLINE
  | OP_READ_LINE
  | OP_READ_BLOCK
  | OP_PARSE_I64
  | OP_PARSE_F32
  | OP_PARSE_F64
  | OP_PARSE_DEC
  | OP_PARSE_BOOL
  | OP_PARSE_CHAR
  | OP_TRY_PARSE_I64
  | OP_TRY_PARSE_F32
  | OP_TRY_PARSE_F64
  | OP_TRY_PARSE_DEC
  | OP_TRY_PARSE_BOOL
  | OP_TRY_PARSE_CHAR
  | OP_ASSERT_EQ
  | OP_ASSERT_ERR of {
      expected_code : string;
      actual_codes : string list;
      passed : bool;
    }
  | OP_HALT

type instr = {
  op : opcode;
  span : Span.t;
}

type program = instr array

val pp_opcode : Format.formatter -> opcode -> unit
val pp_program : Format.formatter -> program -> unit
