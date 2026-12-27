# Especificação Viva da Gramática, Tipos e IR — Sigma (`.context/GRAMMAR.md`)

> **Instrução para a IA:** Este arquivo é o contrato compartilhado entre `toolchain/`, `editors/vscode/`, `docs/` e `web/` para arquivos `.sgm`. Sempre que adicionar um token, regra sintática, nó de AST ou opcode de IR, atualize este arquivo.

## 1. Tokens Léxicos (M1 — Variáveis, Primitivos e Operações Aritméticas)

| Categoria | Token OCaml | Representação Textual |
| :--- | :--- | :--- |
| Palavra-chave | `KW_VAR` | `var` |
| Palavra-chave | `KW_CONST` | `const` |
| Palavra-chave | `KW_IF` | `if` |
| Palavra-chave | `KW_ELSE` | `else` |
| Palavra-chave | `KW_SWITCH` | `switch` |
| Palavra-chave | `KW_CASE` | `case` |
| Palavra-chave | `KW_DEFAULT` | `default` |
| Palavra-chave | `KW_WHEN` | `when` |
| Palavra-chave | `KW_TRY` | `try` |
| Palavra-chave | `KW_CATCH` | `catch` |
| Palavra-chave | `KW_RETHROW` | `rethrow` |
| Palavra-chave | `KW_FINALLY` | `finally` |
| Palavra-chave | `KW_THROW` | `throw` |
| Palavra-chave | `KW_WHILE` | `while` |
| Palavra-chave | `KW_FOR` | `for` |
| Palavra-chave | `KW_FOREACH` | `foreach` |
| Palavra-chave | `KW_IN` | `in` |
| Palavra-chave | `KW_BREAK` | `break` |
| Palavra-chave | `KW_CONTINUE` | `continue` |
| Palavra-chave | `KW_FUN` | `fn` |
| Palavra-chave | `KW_ACT` | `act` |
| Palavra-chave | `KW_RETURN` | `return` |
| Palavra-chave | `KW_REF` | `ref` |
| Palavra-chave | `KW_OUT` | `out` |
| Palavra-chave | `KW_CLASS` | `class` |
| Palavra-chave | `KW_STRUCT` | `struct` |
| Palavra-chave | `KW_RECORD` | `record` |
| Palavra-chave | `KW_INTERFACE` | `interface` |
| Palavra-chave | `KW_ENUM` | `enum` |
| Palavra-chave | `KW_NEW` | `new` |
| Palavra-chave | `KW_PUBLIC` | `pub` |
| Palavra-chave | `KW_PROTECTED` | `prot` |
| Palavra-chave | `KW_PRIVATE` | `priv` |
| Palavra-chave | `KW_INTERNAL` | `pkg` |
| Palavra-chave | `KW_STATIC` | `static` |
| Palavra-chave | `KW_ABSTRACT` | `abstract` |
| Palavra-chave | `KW_SEALED` | `sealed` |
| Palavra-chave | `KW_VIRTUAL` | `virtual` |
| Palavra-chave | `KW_OVERRIDE` | `override` |
| Palavra-chave | `KW_OPERATOR` | `operator` |
| Palavra-chave | `KW_THIS` | `self` |
| Palavra-chave | `KW_SUPER` | `super` |
| Palavra-chave | `KW_IS` | `is` |
| Palavra-chave | `KW_EXTENDS` | `extends` |
| Palavra-chave | `KW_IMPORT` | `import` |
| Palavra-chave | `KW_FROM` | `from` |
| Palavra-chave | `KW_AS` | `as` |
| Palavra-chave | `KW_EXTERN` | `extern` |
| Palavra-chave | `KW_ASSERT` | `assert` |
| Palavra-chave | `KW_ASSERT_ERROR` | `assert_error` |
| Palavra-chave | `KW_AND` | `and` |
| Palavra-chave | `KW_OR` | `or` |
| Palavra-chave | `KW_XOR` | `xor` |
| Palavra-chave | `KW_NOT` | `not` |
| Literal | `BOOL of bool` | `true` \| `false` |
| Identificador | `IDENT of string` | `[a-zA-Z_][a-zA-Z0-9_]*` |
| Literal | `INT of int64` | `[0-9](_?[0-9])*` |
| Literal | `FLOAT of float` | `DEC_REAL "f"? \| DIGITS "f"` (32-bit float) |
| Literal | `DOUBLE of float` | `(DEC_REAL \| DIGITS) "d"` (64-bit double) |
| Literal | `DECIMAL of Decimal.t` | `(DEC_REAL \| DIGITS) "m"` (128-bit base-10 decimal exato) |
| Literal | `CHAR of string` | `'...'` (1 code point Unicode UTF-8 ou escape `\n`, `\r`, `\t`, `\\`, `\'`, `\"`, `\0`, `\$`) |
| Literal | `STRING of string` | `"..."` (UTF-8 arbitrário com escapes, sem `${...}`) |
| Literal | `INTERP_STRING of interp_segment list` | `"...${expr}..."` (string formatada/interpolada UTF-8) |
| Pontuação | `COLON` | `:` |
| Operador | `FAT_ARROW` | `=>` |
| Operador | `EQUAL` | `=` |
| Operador | `COLON_EQUAL` | `:=` |
| Operador | `PLUS_EQ` | `+=` |
| Operador | `MINUS_EQ` | `-=` |
| Operador | `STAR_EQ` | `*=` |
| Operador | `SLASH_EQ` | `/=` |
| Operador | `SLASH_SLASH_EQ` | `//=` |
| Operador | `PERCENT_EQ` | `%=` |
| Operador | `CARET_EQ` | `^=` |
| Operador | `KW_AND_EQ` | `and=` |
| Operador | `KW_OR_EQ` | `or=` |
| Operador | `KW_XOR_EQ` | `xor=` |
| Operador | `LSHIFT_EQ` | `<<=` |
| Operador | `RSHIFT_EQ` | `>>=` |
| Operador | `PLUS_PLUS` | `++` |
| Operador | `MINUS_MINUS` | `--` |
| Operador | `PLUS` | `+` |
| Operador | `MINUS` | `-` |
| Operador | `STAR` | `*` |
| Operador | `SLASH` | `/` |
| Operador | `SLASH_SLASH` | `//` |
| Operador | `CARET` | `^` |
| Operador | `PERCENT` | `%` |
| Operador | `LSHIFT` | `<<` |
| Operador | `RSHIFT` | `>>` |
| Operador | `EQ_EQ` | `==` |
| Operador | `BANG_EQ` | `!=` |
| Operador | `LT` | `<` |
| Operador | `GT` | `>` |
| Operador | `LT_EQ` | `<=` |
| Operador | `GT_EQ` | `>=` |
| Delimitador | `LPAREN` | `(` |
| Delimitador | `RPAREN` | `)` |
| Delimitador | `LBRACE` | `{` |
| Delimitador | `RBRACE` | `}` |
| Delimitador | `LBRACKET` | `[` |
| Delimitador | `RBRACKET` | `]` |
| Operador | `DOT` | `.` |
| Operador | `DOT_DOT` | `..` |
| Operador | `ELLIPSIS` | `...` |
| Delimitador | `QUESTION` | `?` |
| Operador | `PIPE` | `\|` |
| Delimitador | `COMMA` | `,` |
| Delimitador | `SEMI` | `;` |
| Controle | `EOF` | Fim de arquivo |

*Comentários de linha `# ...` até o fim da linha e comentários multi-linha `/* ... */` são ignorados pelo Lexer.*

## 2. Gramática EBNF

```ebnf
program       ::= stmt* EOF ;

stmt          ::= type_decl
                | decl_stmt ";"
                | import_stmt ";"
                | non_decl_stmt ;

decl_stmt     ::= visibility? ( var_decl | const_decl | destruct_decl | fun_decl | act_decl ) ;

import_target ::= IDENT | STRING ;
import_item   ::= IDENT ( "as" IDENT )? ;
import_stmt   ::= "import" import_target ( "as" IDENT )?
                | "from" import_target "import" import_item ( "," import_item )* ","? ;
extern_item   ::= ( "fn" | "act" ) IDENT "(" [ param_list ] ")" [ ":" type_expr ] [ "as" STRING ] ";" ;
type_params   ::= "<" type_param ( "," type_param )* ">" ;
type_param    ::= IDENT "..."? ;
where_clause  ::= "where" IDENT "is" type_constr ( "," IDENT "is" type_constr )* ;
type_constr   ::= "numeric" | "class" | "struct" | "record" | type_expr | "(" type_expr ( "|" type_expr )* ")" ;
type_args     ::= "<" type_arg ( "," type_arg )* ">" ;
type_arg      ::= "?" ( ( "extends" | "super" ) type_expr )? | type_expr ;
extern_decl   ::= [ visibility ] "extern" STRING [ "from" STRING ] ( "{" { extern_item } "}" | extern_item ) ;

visibility    ::= "pub" | "prot" | "priv" | "pkg" ;

ctor_param    ::= IDENT ":" type_expr ( "=" expr )? ;
ctor_params   ::= "(" ( ctor_param ( "," ctor_param )* ","? )? ")" ;

type_decl     ::= visibility? ( "abstract" | "sealed" )? ( "class" | "struct" ) IDENT type_params? ctor_params? ( ":" type_list )? where_clause* "{" member_decl* "}"
                | visibility? "record" IDENT type_params? "(" record_params? ")" ( ":" type_list )? where_clause* ( "{" member_decl* "}" | ";" )
                | visibility? "interface" IDENT type_params? ( ":" type_list )? where_clause* "{" iface_member* "}"
                | enum_decl ;
enum_decl     ::= visibility? "enum" IDENT ( ":" type_expr )? ( "(" record_params? ")" )?
                  "{" enum_member ( "," enum_member )* ","? ";"? "}" ;
enum_member   ::= IDENT ( "=" expr )? ( "(" call_args? ")" )? ;
type_list     ::= type_expr ( "," type_expr )* ;
iface_member  ::= ( "fn" IDENT type_params? "(" params? ")" ":" type_expr where_clause*
                  | "act" IDENT type_params? "(" params? ")" where_clause* ) ";"
                | IDENT ":" type_expr "{" ( ( "get" | "set" | "init" ) ";" )+ "}" ";"? ;
member_decl      ::= field_decl | ctor_decl | method_decl | operator_decl | nested_type_decl ;
nested_type_decl ::= visibility? "static"? type_decl ;
field_decl    ::= visibility? IDENT ":" type_expr ( accessor_blk ( "=" expr )? ";"? | ( "=" expr )? ";" ) ;
ctor_decl     ::= visibility? IDENT "(" params? ")" ( ":" ( "self" | "super" ) "(" call_args? ")" )? block_stmt ;
method_decl   ::= visibility? ( "static" | "abstract" | "virtual" | "sealed"? "override" )?
                  ( "fn" IDENT "(" params? ")" ":" type_expr ( ";" | block_stmt )
                  | "act" IDENT "(" params? ")" ( ";" | block_stmt ) ) ;
operator_decl ::= visibility? "static"? "operator" overloadable_op "(" params? ")" ( ":" type_expr )? block_stmt ;
overloadable_op ::= "+" | "-" | "*" | "/" | "//" | "%" | "^"
                  | "==" | "!=" | "<" | ">" | "<=" | ">="
                  | "++" | "--"
                  | "+=" | "-=" | "*=" | "/=" | "//=" | "%=" | "^="
                  | "[]" | "[]=" ;
accessor_blk  ::= "{" accessor+ "}" ;
accessor_body ::= ";" | "=>" expr ";" | block ;
accessor      ::= visibility? ( "get" | "set" | "init" ) accessor_body ;
record_params ::= record_param ( "," record_param )* ","? ;
record_param  ::= visibility? IDENT ":" type_expr ( "=" expr )? ;

non_decl_stmt ::= if_stmt
                | switch_stmt
                | try_stmt
                | throw_stmt ";"
                | rethrow_stmt ";"
                | loop_stmt
                | break_stmt ";"
                | continue_stmt ";"
                | return_stmt ";"
                | block_stmt
                | assert_stmt ";"
                | multi_assign ";"
                | expr_stmt ";" ;

lval_target   ::= "_" | lvalue ;
multi_lhs     ::= "(" lval_target ( "," lval_target )+ ","? ")" ;
multi_assign  ::= multi_lhs "=" expr ;

if_stmt       ::= "if" "(" expr ")" non_decl_stmt ( "else" non_decl_stmt )? ;

switch_stmt   ::= "switch" "(" expr ")" "{" switch_arm* "}" ;
switch_arm    ::= ( "case" pattern_list ( "when" expr )? | "default" ) ":" stmt* ;
switch_expr   ::= "switch" "(" expr ")" "{" switch_earm ( "," switch_earm )* ","? "}" ;
switch_earm   ::= ( "case" pattern_list ( "when" expr )? | "default" ) "=>" expr ;

try_stmt       ::= "try" block_stmt handler_clause* ( "finally" block_stmt )? ;
handler_clause ::= "catch" ( "(" IDENT ":" type_expr ( "|" type_expr )* ")" )? block_stmt
                 | "rethrow" "(" IDENT ":" type_expr ( "|" type_expr )* ")" block_stmt ;
throw_stmt     ::= "throw" expr ;
rethrow_stmt   ::= "rethrow" ;
pattern_list  ::= pattern ( "|" pattern )* ;
pattern       ::= "null"
                | "var" IDENT
                | expr ".." expr
                | type_expr IDENT?
                | expr ;

loop_stmt     ::= ( IDENT ":" )? ( while_stmt | for_stmt | foreach_stmt ) ;
while_stmt    ::= "while" "(" expr ")" non_decl_stmt ;
for_stmt      ::= "for" "(" for_init ";" expr ";" expr ")" non_decl_stmt ;
for_init      ::= var_decl
                | const_decl
                | destruct_decl
                | expr ;
foreach_stmt  ::= "foreach" "(" foreach_head "in" expr ")" non_decl_stmt ;
foreach_head  ::= ( "var" | "const" ) IDENT ( ":" type_expr )?
                | ( "var" | "const" ) "(" IDENT ( "," IDENT )+ ","? ")" ( ":" type_expr )? ;
break_stmt    ::= "break" IDENT? ;
continue_stmt ::= "continue" IDENT? ;
return_stmt   ::= "return" expr? ;

block_stmt    ::= "{" stmt* "}" ;

fun_decl      ::= "fn" IDENT "(" params? ")" ":" type_expr block_stmt ;
act_decl      ::= "act" IDENT "(" params? ")" block_stmt ;
params        ::= param ( "," param )* ","? ;
param         ::= ( "ref" | "out" )? IDENT ":" type_expr ( "=" expr )? ;

var_decl      ::= "var" IDENT ( ":" type_expr ( "=" expr )? | ":=" expr ) ;
const_decl    ::= "const" IDENT ( ":" type_expr "=" expr | ":=" expr ) ;
destruct_decl ::= ( "var" | "const" ) "(" IDENT ( "," IDENT )+ ","? ")"
                  ( ":" type_expr ( "=" expr )? | ":=" expr ) ;

type_expr     ::= base_type fn_suffix? ( "[" INT? "]" )* ;
fn_suffix     ::= "(" ( type_expr ( "," type_expr )* )? ")" ;
base_type     ::= IDENT type_args? ( "." IDENT type_args? )*
                | "?"
                | "(" type_expr ( "," type_expr )* ","? ")" ;

assert_stmt   ::= "assert" "(" expr ( "," expr ( "," expr )? )? ")"
                | "assert_error" "(" STRING "," STRING ( "," expr )? ")" ;

expr_stmt     ::= expr ;

expr          ::= assignment ;
assignment    ::= lvalue ASSIGN_OP assignment
                | ternary ;
ternary       ::= logical_or ( "?" expr ":" ternary )? ;
lvalue        ::= IDENT ( "[" expr "]" | "." IDENT )* ;
ASSIGN_OP     ::= "=" | "+=" | "-=" | "*=" | "/=" | "//=" | "%=" | "^="
                | "and=" | "or=" | "xor=" | "<<=" | ">>=" ;
logical_or    ::= logical_xor ( "or" logical_xor )* ;
logical_xor   ::= logical_and ( "xor" logical_and )* ;
logical_and   ::= logical_not ( "and" logical_not )* ;
logical_not   ::= "not" logical_not
                | relational ;
relational    ::= shift ( REL_OP shift ( REL_OP shift )? | "is" ( "not"? "null" | type_expr IDENT? ) | "as" type_expr )? ;
REL_OP        ::= "==" | "!=" | "<" | ">" | "<=" | ">=" ;
shift         ::= additive ( ( "<<" | ">>" ) additive )* ;
additive      ::= mult ( ( "+" | "-" ) mult )* ;
mult          ::= unary ( ( "*" | "/" | "//" | "%" ) unary )* ;
unary         ::= ( "+" | "-" | "++" | "--" ) unary
                | "(" type_expr ")" unary
                | power ;
power         ::= postfix ( "^" unary )? ;
postfix       ::= primary ( "[" expr "]" | "." IDENT | "++" | "--" | "(" call_args? ")" )* ;
call_args     ::= call_arg ( "," call_arg )* ","? ;
call_arg      ::= ( IDENT "=" )? ( "ref" expr | "out" ( "var" IDENT ( ":" type_expr )? | expr ) | expr ) ;
primary       ::= INT
                | FLOAT
                | DOUBLE
                | DECIMAL
                | BOOL
                | CHAR
                | STRING
                | INTERP_STRING
                | IDENT
                | "self"
                | new_expr
                | switch_expr
                | lambda_expr
                | "(" expr ")"
                | "(" elem_or_spread ( "," elem_or_spread )* ","? ")"
                | "[" ( elem_or_spread ( "," elem_or_spread )* ","? )? "]" ;

lambda_expr   ::= "fn" "(" params? ")" ( ":" type_expr )? "=>" lambda_body
                | "act" "(" params? ")" "=>" lambda_body ;
new_expr      ::= "new" IDENT ( "." IDENT )* type_args? "(" call_args? ")" ( "{" call_args? "}" )?
                | "new" IDENT ( "." IDENT )* type_args? "{" call_args? "}" ;
lambda_body   ::= block_stmt
                | inline_stmt
                | expr ;

elem_or_spread ::= ".." expr | expr ;

BOOL          ::= "true" | "false" ;
CHAR          ::= "'" ( UNICODE_SCALAR | ESCAPE ) "'" ;
STRING        ::= '"' ( UNICODE_CHAR | ESCAPE )* '"' ;
INTERP_STRING ::= '"' ( STRING_PART | "${" expr ( ":" FORMAT_SPEC )? "}" )* '"' ;
FORMAT_SPEC   ::= ( FILL? ( "<" | ">" | "^" ) )? "+"? "0"? DIGITS? ( "." DIGITS )? ;
ESCAPE        ::= "\" ( "n" | "r" | "t" | "\" | "'" | '"' | "0" | "$" ) ;
INT           ::= DIGITS ;
FLOAT         ::= DEC_REAL "f"? | DIGITS "f" ;
DOUBLE        ::= ( DEC_REAL | DIGITS ) "d" ;
DECIMAL       ::= ( DEC_REAL | DIGITS ) "m" ;

DEC_REAL      ::= DIGITS "." DIGITS? EXP?
                | DIGITS EXP ;
EXP           ::= ( "e" | "E" ) ( "+" | "-" )? DIGITS ;
DIGITS        ::= DIGIT ( "_"? DIGIT )* ;
DIGIT         ::= [0-9] ;
```

## 3. Nós da AST (`Sigma_syntax.Ast`)

```ocaml
type unop =
  | UnPos
  | UnNeg
  | UnNot

type binop =
  | BinAdd
  | BinSub
  | BinMul
  | BinDiv
  | BinIntDiv
  | BinPow
  | BinMod
  | BinShl
  | BinShr
  | BinEq
  | BinNe
  | BinLt
  | BinGt
  | BinLe
  | BinGe
  | BinAnd
  | BinXor
  | BinOr

type assign_op =
  | AssignEq
  | AssignAdd
  | AssignSub
  | AssignMul
  | AssignDiv
  | AssignIntDiv
  | AssignMod
  | AssignPow
  | AssignAnd
  | AssignOr
  | AssignXor
  | AssignShl
  | AssignShr

type incdec_op =
  | PreInc
  | PreDec
  | PostInc
  | PostDec

type align =
  | AlignLeft
  | AlignRight
  | AlignCenter

type format_spec = {
  fill : string;
  align : align option;
  sign_plus : bool;
  zero_pad : bool;
  width : int option;
  precision : int option;
  span : Sigma_common.Span.t;
}

type mask_part =
  | MaskLit of string
  | MaskType of string * Sigma_common.Span.t

type input_mode =
  | InputLine
  | InputTypes of (string * Sigma_common.Span.t) list
  | InputMask of mask_part list * Sigma_common.Span.t

type type_expr =
  | TypeNamed of string * Sigma_common.Span.t
  | TypeTuple of type_expr list * Sigma_common.Span.t
  | TypeArray of type_expr * int option * Sigma_common.Span.t

type collection_item =
  | ItemExpr of expr
  | ItemSpread of expr * Sigma_common.Span.t

and lvalue =
  | LValIdent of string * Sigma_common.Span.t
  | LValIndex of expr * expr * Sigma_common.Span.t
  | LValField of expr * string * Sigma_common.Span.t

and expr_desc =
  | ExprInt of int64
  | ExprFloat of float
  | ExprDouble of float
  | ExprDecimal of Sigma_common.Decimal.t
  | ExprBool of bool
  | ExprChar of string
  | ExprString of string
  | ExprInterp of interp_part list
  | ExprIdent of string
  | ExprTuple of collection_item list
  | ExprArray of collection_item list
  | ExprIndex of expr * expr
  | ExprField of expr * string
  | ExprStructInit of string * call_arg list
  | ExprCall of expr * call_arg list
  | ExprLambda of lambda_expr
  | ExprUnary of unop * expr
  | ExprBinary of binop * expr * expr
  | ExprChainCmp of expr * binop * expr * binop * expr
  | ExprAssign of lvalue * assign_op * expr
  | ExprIncDec of incdec_op * lvalue
  | ExprInput of {
      prompt : expr option;
      mode : input_mode;
    }

and interp_part =
  | InterpLit of string
  | InterpExpr of expr * format_spec option

and expr = {
  desc : expr_desc;
  span : Sigma_common.Span.t;
}

type var_decl = {
  name : string;
  name_span : Sigma_common.Span.t;
  is_const : bool;
  ty_annot : type_expr option;
  init : expr option;
}

type destruct_decl = {
  names : (string * Sigma_common.Span.t) list;
  is_const : bool;
  ty_annot : type_expr option;
  init : expr option;
}

type for_init =
  | ForInitVarDecl of var_decl
  | ForInitDestruct of destruct_decl
  | ForInitExpr of expr

type foreach_binding =
  | ForeachVar of string * Sigma_common.Span.t
  | ForeachDestruct of (string * Sigma_common.Span.t) list

type foreach_head = {
  binding : foreach_binding;
  is_const : bool;
  ty_annot : type_expr option;
}

type stmt_desc =
  | StmtVarDecl of var_decl
  | StmtDestruct of destruct_decl
  | StmtBlock of stmt list
  | StmtIf of {
      cond : expr;
      then_branch : stmt;
      else_branch : stmt option;
    }
  | StmtWhile of {
      label : (string * Sigma_common.Span.t) option;
      cond : expr;
      body : stmt;
    }
  | StmtFor of {
      label : (string * Sigma_common.Span.t) option;
      init : for_init;
      cond : expr;
      step : expr;
      body : stmt;
    }
  | StmtForeach of {
      label : (string * Sigma_common.Span.t) option;
      head : foreach_head;
      collection : expr;
      body : stmt;
    }
  | StmtBreak of (string * Sigma_common.Span.t) option
  | StmtContinue of (string * Sigma_common.Span.t) option
  | StmtPrint of {
      newline : bool;
      args : expr list;
    }
  | StmtAssert of {
      actual : expr;
      expected : expr option;
      message : expr option;
    }
  | StmtAssertError of {
      expected_code : string;
      code_span : Sigma_common.Span.t;
      snippet : string;
      snippet_span : Sigma_common.Span.t;
      message : expr option;
    }
  | StmtExpr of expr

and stmt = {
  desc : stmt_desc;
  span : Sigma_common.Span.t;
}
```

## 4. Tipos (`Sigma_sema.Ty`) & Semântica

- `Ty.Int`: Inteiro de 64 bits com sinal (`int64` / `int64_t`), *unboxed*.
- `Ty.Float`: Ponto flutuante de 32 bits (`float` IEEE 754), *unboxed*. Literais reais sem sufixo (`10.0`, `1e1`, `1.e1`) ou com sufixo `f` (`10f`, `1.0f`).
- `Ty.Double`: Ponto flutuante de 64 bits (`double` IEEE 754), *unboxed*. Literais com sufixo `d` (`10d`, `10.5d`).
- `Ty.Decimal`: Ponto flutuante decimal de alta precisão (`decimal`), *unboxed*. Literais com sufixo `m` (`10.9m`, `10m`).
- `Ty.Bool`: Booleano (`bool` nativo em OCaml e `<stdbool.h>` em C99), *unboxed*.
- `Ty.Char`: Caractere Unicode completo (1 code point UTF-8 de 1 a 4 bytes, aceitando qualquer idioma, acento, símbolo ou emoji).
- `Ty.String`: Texto imutável UTF-8 de tamanho arbitrário, suportando interpolação `${expr}` de qualquer tipo.
- `Ty.Object`: Tipo raiz universal (todas as estruturas e primitivos são compatíveis via boxing transparente), com métodos padrão sobrescrevíveis via `override`: `toString(): str`, `equals(other: object): bool` e `hash(): int`. Ramos heterogêneos no ternário `cond ? a : b` unificam para `object`.
- `Ty.Nullable of t` (`T?`) & `Ty.Null` (`null`): Todos os tipos (incluindo `object`) são não-anuláveis por padrão. Suporta `?.`, `??`, `??=`, narrowing em `if (x != null)` / `if (x == null) ... else ...`, e safe cast `expr as Tipo` retornando `Tipo?`. Sobrecargas diferindo apenas entre `T` e `T?` são proibidas (`E0103`).
- `Ty.Tuple of t list`: Tupla ordenada heterogênea `(T1, T2, ...)` com elementos imutáveis (`E0107` ao tentar `tuple[0] = val`). Suporta indexação inteira `tuple[i]`, desempacotamento `var (a, b, _) := tuple;` e operador spread `..tuple`.
- `Ty.Array of t * int`: Array homogêneo de tamanho estático `T[N]` com semântica de referência (objeto mutável *in-place* via `arr[i] = val`) e anotação `T[N]` ou `T[]` (quando acompanhado de inicializador). Suporta concatenação `a + b -> T[N+M]`, repetição por inteiro constante `a * k -> T[N*k]`, igualdade profunda `==`/`!=`, desempacotamento e spread `..arr`.
- **Operadores Unários (`+x`, `-x`):** Aplicáveis a `int`, `float`, `double`, `decimal`, preservando o tipo.
- **Operadores Binários (`+`, `-`, `*`, `/`, `//`, `^`, `%`):**
  - Hierarquia IEEE-754: `int < float < double` (exceto `/` onde `int / int -> float`, e `//` onde qualquer combinação resulta em `int` com truncamento em direção a zero).
  - Hierarquia Base-10 Exata: `int` promove para `decimal`; `float` e `double` **nunca** se misturam com `decimal` (`E0104`).
  - Módulo (`%`): Sempre não-negativo (Euclidiano: $0 \le a \bmod |b| < |b|$).
  - Operações com `char` e `string`: `char + char -> string`, `char - char -> int`, `char +/- int -> char`, `char + string -> string`, `string + char -> string`, `string + string -> string`, `char * int -> string`, `string * int -> string`.
  - Operações com `array`: `T[N] + T[M] -> T[N+M]`, `T[N] * k -> T[N*k]`, `k * T[N] -> T[N*k]`, `T[N] == T[N] -> bool`, `T[N] != T[N] -> bool`.

## 5. Instruções de IR (`Sigma_ir.Ir`)

```ocaml
type opcode =
  | OP_CONST_I64 of int64
  | OP_CONST_F32 of float
  | OP_CONST_F64 of float
  | OP_CONST_DEC of Sigma_common.Decimal.t
  | OP_CONST_BOOL of bool
  | OP_CONST_CHAR of string
  | OP_CONST_STR of string
  | OP_MAKE_TUPLE of int
  | OP_MAKE_ARRAY of int
  | OP_SPREAD
  | OP_INDEX_GET
  | OP_INDEX_SET
  | OP_ARRAY_CONCAT
  | OP_ARRAY_REPEAT
  | OP_TO_STR
  | OP_FMT_SPEC of fmt_spec
  | OP_CONCAT_STR of int
  | OP_INPUT of input_spec
  | OP_I64_TO_F32
  | OP_I64_TO_F64
  | OP_I64_TO_DEC
  | OP_F32_TO_F64
  | OP_NEG_I64 | OP_NEG_F32 | OP_NEG_F64 | OP_NEG_DEC
  | OP_ADD_I64 | OP_ADD_F32 | OP_ADD_F64 | OP_ADD_DEC
  | OP_SUB_I64 | OP_SUB_F32 | OP_SUB_F64 | OP_SUB_DEC
  | OP_MUL_I64 | OP_MUL_F32 | OP_MUL_F64 | OP_MUL_DEC
  | OP_DIV_F32 | OP_DIV_F64 | OP_DIV_DEC
  | OP_IDIV_I64 | OP_IDIV_F32 | OP_IDIV_F64 | OP_IDIV_DEC
  | OP_MOD_I64 | OP_MOD_F32 | OP_MOD_F64 | OP_MOD_DEC
  | OP_POW_I64 | OP_POW_F32 | OP_POW_F64 | OP_POW_DEC
  | OP_CHAR_ADD_I64 | OP_CHAR_SUB_I64 | OP_CHAR_DIFF
  | OP_REPEAT_STR
  | OP_NOT_BOOL | OP_AND_BOOL | OP_OR_BOOL | OP_XOR_BOOL
  | OP_NOT_I64 | OP_AND_I64 | OP_OR_I64 | OP_XOR_I64 | OP_SHL_I64 | OP_SHR_I64
  | OP_EQ_* | OP_NE_* | OP_LT_* | OP_GT_* | OP_LE_* | OP_GE_*
  | OP_EQ_OBJ | OP_NE_OBJ
  | OP_NEW_USER of { type_name : string; kind : user_kind; field_count : int }
  | OP_GET_FIELD of int
  | OP_SET_FIELD of int
  | OP_COPY_STRUCT
  | OP_JUMP of int | OP_JUMP_IF_FALSE of int | OP_JUMP_IF_TRUE of int
  | OP_SET_TEMP of int | OP_GET_TEMP of int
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
  | OP_ARRAY_LEN
  | OP_GET_ARGS
  | OP_SET_EXIT_CODE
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
```
