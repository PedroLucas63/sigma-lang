open Sigma_common

type kind =
  | KW_VAR
  | KW_CONST
  | KW_IF
  | KW_ELSE
  | KW_SWITCH
  | KW_CASE
  | KW_DEFAULT
  | KW_WHEN
  | KW_TRY
  | KW_CATCH
  | KW_RETHROW
  | KW_FINALLY
  | KW_THROW
  | KW_WHILE
  | KW_FOR
  | KW_FOREACH
  | KW_IN
  | KW_BREAK
  | KW_CONTINUE
  | KW_FUN
  | KW_ACT
  | KW_RETURN
  | KW_REF
  | KW_OUT
  | KW_CLASS
  | KW_STRUCT
  | KW_RECORD
  | KW_INTERFACE
  | KW_ENUM
  | KW_NEW
  | KW_PUBLIC
  | KW_PROTECTED
  | KW_PRIVATE
  | KW_INTERNAL
  | KW_STATIC
  | KW_ABSTRACT
  | KW_SEALED
  | KW_VIRTUAL
  | KW_OVERRIDE
  | KW_OPERATOR
  | KW_THIS
  | KW_SUPER
  | KW_IS
  | KW_EXTENDS
  | KW_IMPORT
  | KW_FROM
  | KW_AS
  | KW_EXTERN
  | KW_ASSERT
  | KW_ASSERT_ERROR
  | KW_AND
  | KW_OR
  | KW_XOR
  | KW_NOT
  | KW_NULL
  | IDENT of string
  | INT of int64
  | FLOAT of float
  | DOUBLE of float
  | DECIMAL of Decimal.t
  | BOOL of bool
  | CHAR of string
  | STRING of string
  | INTERP_STRING of interp_segment list
  | COLON
  | FAT_ARROW
  | EQUAL
  | COLON_EQUAL
  | PLUS_EQ
  | MINUS_EQ
  | STAR_EQ
  | SLASH_EQ
  | SLASH_SLASH_EQ
  | PERCENT_EQ
  | CARET_EQ
  | KW_AND_EQ
  | KW_OR_EQ
  | KW_XOR_EQ
  | LSHIFT_EQ
  | RSHIFT_EQ
  | PLUS_PLUS
  | MINUS_MINUS
  | PLUS
  | MINUS
  | STAR
  | SLASH
  | SLASH_SLASH
  | CARET
  | PERCENT
  | LSHIFT
  | RSHIFT
  | EQ_EQ
  | BANG_EQ
  | LT
  | GT
  | LT_EQ
  | GT_EQ
  | LPAREN
  | RPAREN
  | LBRACE
  | RBRACE
  | LBRACKET
  | RBRACKET
  | DOT
  | DOT_DOT
  | ELLIPSIS
  | QUESTION
  | QUESTION_DOT
  | QUESTION_QUESTION
  | QUESTION_QUESTION_EQ
  | PIPE
  | COMMA
  | SEMI
  | EOF

and interp_segment =
  | SegLit of string
  | SegTokens of t list * (string * Span.t) option * Span.t

and t = {
  kind : kind;
  span : Span.t;
}

let kind_to_string = function
  | KW_VAR -> "'var'"
  | KW_CONST -> "'const'"
  | KW_IF -> "'if'"
  | KW_ELSE -> "'else'"
  | KW_SWITCH -> "'switch'"
  | KW_CASE -> "'case'"
  | KW_DEFAULT -> "'default'"
  | KW_WHEN -> "'when'"
  | KW_TRY -> "'try'"
  | KW_CATCH -> "'catch'"
  | KW_RETHROW -> "'rethrow'"
  | KW_FINALLY -> "'finally'"
  | KW_THROW -> "'throw'"
  | KW_WHILE -> "'while'"
  | KW_FOR -> "'for'"
  | KW_FOREACH -> "'foreach'"
  | KW_IN -> "'in'"
  | KW_BREAK -> "'break'"
  | KW_CONTINUE -> "'continue'"
  | KW_FUN -> "'fn'"
  | KW_ACT -> "'act'"
  | KW_RETURN -> "'return'"
  | KW_REF -> "'ref'"
  | KW_OUT -> "'out'"
  | KW_CLASS -> "'class'"
  | KW_STRUCT -> "'struct'"
  | KW_RECORD -> "'record'"
  | KW_INTERFACE
  | KW_ENUM -> "'interface'"
  | KW_NEW -> "'new'"
  | KW_PUBLIC -> "'pub'"
  | KW_PROTECTED -> "'prot'"
  | KW_PRIVATE -> "'priv'"
  | KW_INTERNAL -> "'pkg'"
  | KW_STATIC -> "'static'"
  | KW_ABSTRACT -> "'abstract'"
  | KW_SEALED -> "'sealed'"
  | KW_VIRTUAL -> "'virtual'"
  | KW_OVERRIDE -> "'override'"
  | KW_OPERATOR -> "'operator'"
  | KW_THIS -> "'self'"
  | KW_SUPER -> "'super'"
  | KW_IS -> "'is'"
  | KW_EXTENDS -> "'extends'"
  | KW_IMPORT -> "'import'"
  | KW_FROM -> "'from'"
  | KW_AS -> "'as'"
  | KW_EXTERN -> "'extern'"
  | KW_ASSERT -> "'assert'"
  | KW_ASSERT_ERROR -> "'assert_error'"
  | KW_AND -> "'and'"
  | KW_OR -> "'or'"
  | KW_XOR -> "'xor'"
  | KW_NOT -> "'not'"
  | KW_NULL -> "'null'"
  | IDENT s -> Printf.sprintf "identifier '%s'" s
  | INT n -> Printf.sprintf "integer '%Ld'" n
  | FLOAT f -> Printf.sprintf "float '%.6g'" f
  | DOUBLE d -> Printf.sprintf "double '%.15g'" d
  | DECIMAL m -> Printf.sprintf "decimal '%s'" (Decimal.to_string m)
  | BOOL b -> Printf.sprintf "boolean '%B'" b
  | CHAR c -> Printf.sprintf "char '%s'" c
  | STRING s -> Printf.sprintf "string %S" s
  | INTERP_STRING _ -> "interpolated string"
  | COLON -> "':'"
  | FAT_ARROW -> "'=>'"
  | EQUAL -> "'='"
  | COLON_EQUAL -> "':='"
  | PLUS_EQ -> "'+='"
  | MINUS_EQ -> "'-='"
  | STAR_EQ -> "'*='"
  | SLASH_EQ -> "'/='"
  | SLASH_SLASH_EQ -> "'//='"
  | PERCENT_EQ -> "'%='"
  | CARET_EQ -> "'^='"
  | KW_AND_EQ -> "'and='"
  | KW_OR_EQ -> "'or='"
  | KW_XOR_EQ -> "'xor='"
  | LSHIFT_EQ -> "'<<='"
  | RSHIFT_EQ -> "'>>='"
  | PLUS_PLUS -> "'++'"
  | MINUS_MINUS -> "'--'"
  | PLUS -> "'+'"
  | MINUS -> "'-'"
  | STAR -> "'*'"
  | SLASH -> "'/'"
  | SLASH_SLASH -> "'//'"
  | CARET -> "'^'"
  | PERCENT -> "'%'"
  | LSHIFT -> "'<<'"
  | RSHIFT -> "'>>'"
  | EQ_EQ -> "'=='"
  | BANG_EQ -> "'!='"
  | LT -> "'<'"
  | GT -> "'>'"
  | LT_EQ -> "'<='"
  | GT_EQ -> "'>='"
  | LPAREN -> "'('"
  | RPAREN -> "')'"
  | LBRACE -> "'{'"
  | RBRACE -> "'}'"
  | LBRACKET -> "'['"
  | RBRACKET -> "']'"
  | DOT -> "'.'"
  | DOT_DOT -> "'..'"
  | ELLIPSIS -> "'...'"
  | QUESTION -> "'?'"
  | QUESTION_DOT -> "'?.'"
  | QUESTION_QUESTION -> "'??'"
  | QUESTION_QUESTION_EQ -> "'??='"
  | PIPE -> "'|'"
  | COMMA -> "','"
  | SEMI -> "';'"
  | EOF -> "end of file"

let pp_kind fmt k = Format.fprintf fmt "%s" (kind_to_string k)
