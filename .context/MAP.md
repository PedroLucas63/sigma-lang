# Mapa de Arquitetura e Símbolos — Sigma (`.context/MAP.md`)

> **Instrução para a IA:** Consulte este índice antes de usar `find` ou ler implementações `.ml`. Ao criar ou alterar qualquer `.mli` ou módulo importante, atualize a tabela correspondente abaixo.

## 1. Identidade da Linguagem
- **Nome:** Sigma
- **Extensão de Arquivo:** `.sgm`
- **Executável CLI Unificador:** `sigma` (`toolchain/bin/main.ml`)
- **Domínio:** Propósito geral com recursos nativos para computação científica e estatística, sintaxe simples e desempenho compilado nível C/C++.

## 2. Índice de Módulos e Interfaces Públicas (`toolchain/lib/`)

| Biblioteca Dune | Módulo | Arquivo `.mli` | Assinaturas e Tipos Exportados |
| :--- | :--- | :--- | :--- |
| `sigma_common` | `Span` | [`span.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/common/span.mli) | `pos`, `t`, `dummy`, `make`, `merge`, `to_string`, `pp` |
| `sigma_common` | `Source` | [`source.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/common/source.mli) | `t`, `of_string`, `load`, `get_line` |
| `sigma_common` | `Decimal` | [`decimal.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/common/decimal.mli) | `t` (128-bit base-10 exact decimal), `zero`, `is_zero`, `negate`, `compare`, `of_int64`, `add`, `sub`, `mul`, `div`, `div_trunc_i64`, `rem`, `pow`, `of_string_opt`, `to_string` |
| `sigma_diagnostics` | `Diagnostic` | [`diagnostic.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/diagnostics/diagnostic.mli) | `severity`, `t`, `error`, `warning`, `render`, `pp` |
| `sigma_syntax` | `Token` | [`token.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/syntax/token.mli) | `kind` (`KW_VAR..KW_RETURN`, `KW_CLASS..KW_INTERFACE`, `KW_NEW`, `KW_PUBLIC..KW_INTERNAL`, `KW_STATIC`, `KW_ABSTRACT`, `KW_SEALED`, `KW_VIRTUAL`, `KW_OVERRIDE`, `KW_THIS`, `KW_SUPER`, `KW_IS`, `KW_EXTENDS`, `KW_IMPORT..KW_ASSERT_ERROR`, `KW_AND..KW_NOT`, `IDENT`, `INT..INTERP_STRING`, operadores e delimitadores), `t` |
| `sigma_syntax` | `Ast` | [`ast.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/syntax/ast.mli) | `unop`, `binop`, `assign_op`, `incdec_op`, `align`, `format_spec`, `param_mode`, `arg_mode`, `visibility`, `accessor_kind`, `accessor_spec`, `type_expr` (`TypeFun`), `fun_param`, `call_arg`, `collection_item`, `lvalue`, `lambda_expr`, `expr` (`ExprCall`, `ExprLambda`, `InterpExpr`), `var_decl`, `destruct_decl`, `for_init`, `foreach_binding`, `foreach_head`, `stmt` (`StmtFunDecl`, `StmtReturn`), `type_decl` (`td_ctor_params`, `td_ctors`, `td_methods`, `td_nested`), `ctor_param`, `ctor_decl`, `program` |
| `sigma_syntax` | `Lexer` | [`lexer.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/syntax/lexer.mli) | `tokenize : Source.t -> (Token.t list, Diagnostic.t list) result` |
| `sigma_syntax` | `Parser` | [`parser.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/syntax/parser.mli) | `parse : Token.t list -> (Ast.program, Diagnostic.t list) result` |
| `sigma_syntax` | `Parser_operator` | [`parser_operator.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/syntax/parser_operator.mli) | `parse_operator_decl` |
| `sigma_sema` | `Ty` | [`ty.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/ty.mli) | `param_mode = ParamVal | ParamRef | ParamOut`, `fun_param`, `t = Int | Float | Double | Decimal | Bool | Char | String | Tuple of t list | Array of t * int | DynArray of t | Fun of fun_param list * t | Void`, `equal`, `to_string`, `of_string`, `default_*_value` |
| `sigma_sema` | `Typed_ast` | [`typed_ast.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/typed_ast.mli) | `typed_param`, `typed_call_arg`, `intrinsic_kind` (`IntrPrintPack`, `IntrInput`), `collection_item`, `lvalue`, `fun_decl`, `expr` (`TExprCall`, `TExprLambda`, `TExprIntrinsic`, `TInterpExpr`), `var_decl`, `destruct_binding`, `destruct_decl`, `for_init`, `foreach_head`, `stmt` (`TStmtFunDecl`, `TStmtReturn`), `type_decl` (`td_ctor_params`, `td_ctors`, `td_methods`), `ctor_param`, `ctor_decl`, `program` |
| `sigma_sema` | `Sema_intrinsics` | [`sema_intrinsics.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_intrinsics.mli) | `spec`, `is_intrinsic`, `lookup`, `check_call` (`__PRINT_*`, `__READ_*`, `__PARSE_*`, `__TRY_PARSE_*`) |
| `sigma_sema` | `Sema_stdlib_io` | [`sema_stdlib_io.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_stdlib_io.mli) | `validate_mask_literal`, `check_print_call`, `check_input_call`, `check_io_call` |
| `sigma_sema` | `Sema_interfaces` | [`sema_interfaces.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_interfaces.mli) | `type_implements_iface`, `resolve_implements_list`, `verify_implements`, `find_iface_method`, `find_iface_field`, `check_iface_method_call` |
| `sigma_sema` | `Sema_nested_types` | [`sema_nested_types.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_nested_types.mli) | `lookup_user_type`, `lookup_generic_type`, `check_type_access`, `type_path_of_expr`, `preregister_nested`, `check_registered_nested`, `wrap_with_nested`, `flatten_top_type_blocks` |
| `sigma_sema` | `Sema_inheritance` | [`sema_inheritance.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_inheritance.mli) | `is_class_subtype`, `resolve_extends_and_implements`, `inherit_fields`, `check_and_merge_methods`, `build_vtable`, `check_is_expr`, `check_cast_expr`, `check_super_method_call`, `extract_smart_casts`, `build_super_ctor_init` |
| `sigma_sema` | `Sema_enums` | [`sema_enums.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_enums.mli) | `lookup_variant`, `check_enum_decl` |
| `sigma_sema` | `Sema_operator_validate` | [`sema_operator_validate.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_operator_validate.mli) | `is_op_name`, `validate_operator_sigs` |
| `sigma_sema` | `Sema_operator` | [`sema_operator.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/sema_operator.mli) | `resolve_unary_op`, `resolve_binary_op`, `resolve_chain_cmp`, `resolve_index_get`, `resolve_index_set`, `resolve_compound_assign`, `resolve_incdec`, `resolve_assign_user`, `resolve_incdec_user` |
| `sigma_sema` | `Typecheck` | [`typecheck.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/sema/typecheck.mli) | `entry_point`, `check_program : Ast.program -> (Typed_ast.program, Diagnostic.t list) result`, `detect_entry_point : Typed_ast.program -> entry_point option` |
| `sigma_ir` | `Ir` | [`ir.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/ir/ir.mli) | `opcode` (`OP_CONST_*`, `OP_MAKE_TUPLE`, `OP_MAKE_ARRAY`, `OP_SPREAD`, `OP_INDEX_GET`, `OP_INDEX_SET`, `OP_ARRAY_LEN`, `OP_GET_ARGS`, `OP_SET_EXIT_CODE`, `OP_ARRAY_CONCAT`, `OP_ARRAY_REPEAT`, `OP_MAKE_FUN`, `OP_GET_REF`, `OP_CALL`, `OP_RETURN`, `OP_RETURN_VOID`, `OP_TO_STR`, `OP_FMT_SPEC`, `OP_CONCAT_STR`, `OP_INPUT_PACK`, `OP_READ_LINE`, `OP_READ_BLOCK`, `OP_PARSE_*`, `OP_TRY_PARSE_*`, `OP_*_TO_*`, `OP_NEG_*`, `OP_ADD..POW_*`, `OP_CHAR_*`, `OP_REPEAT_STR`, `OP_{NOT,AND,OR,XOR}_{BOOL,I64}`, `OP_{SHL,SHR}_I64`, `OP_{EQ,NE,LT,GT,LE,GE}_*`, `OP_{EQ,NE}_OBJ`, `OP_JUMP*`, `OP_{SET,GET}_TEMP`, `OP_{DEF,GET,SET}_GLOBAL_*`, `OP_UNDEF_GLOBAL`, `OP_POP`, `OP_PRINT_*`, `OP_ASSERT_EQ`, `OP_ASSERT_ERR`, `OP_HALT`), `type_decl` (`td_ctor_params`, `td_ctors`, `td_methods`), `ctor_param`, `ctor_decl`, `program` |
| `sigma_ir` | `Lower` | [`lower.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/ir/lower.mli) | `lower_program : Typed_ast.program -> Ir.program` |
| `sigma_interp` | `Vm` | [`vm.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/interp/vm.mli) | `value` (`VInt..VString`, `VTuple of value array`, `VArray of value array`, `VFun of ...`, `VRef of value ref`), `assertion_result`, `test_report`, `state`, `create_state`, `step`, `run : ?stdin_lines:string list -> ?stream_stdout:bool -> Ir.program -> (string, string) result`, `run_tests : ?stdin_lines:string list -> Ir.program -> (test_report, string) result` |
| `sigma_codegen` | `Codegen_c` | [`codegen_c.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/codegen/codegen_c.mli) | `emit_c`, `write_c_file`, `compile_executable : ?test_mode:bool -> output_path:string -> Typed_ast.program -> (unit, string) result` |
| `sigma_linter` | `Linter` | [`linter.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/linter/linter.mli) | `lint_program : Typed_ast.program -> Diagnostic.t list` (`W0001` unused var) |
| `sigma_debugger` | `Debugger` | [`debugger.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/debugger/debugger.mli) | `trace_execution : Ir.program -> (string, string) result` |
| `sigma_pkg` | `Manifest` | [`manifest.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/pkg/manifest.mli) | `t`, `script_target`, `default`, `to_toml`, `parse_toml`, `load`, `find_script`, `resolve_script`, `scaffold_project` |
| `sigma_driver` | `Driver` | [`driver.mli`](file:///var/home/pedrolcs/Dev/ocaml/toolchain/lib/driver/driver.mli) | `compile_frontend`, `run_source`, `build_source`, `emit_c_source`, `lint_source`, `debug_source`, `test_mode`, `file_test_result`, `test_source`, `render_test_suite` |

## 3. Catálogo de Códigos de Diagnóstico Ativos
- `E0001`: Caractere ilegal, literal malformado (`_`, sufixos, overflow) ou comentário de bloco `/*` não fechado no Lexer.
- `E0002`: Erro de sintaxe em expressão ou declaração `var` (ex: `var x = 10;` sem tipo ou parênteses não fechados).
- `E0003`: Instrução sem ponto-e-vírgula `;` final.
- `E0101`: Tipo desconhecido ou ainda não suportado (ex: `matrix`).
- `E0102`: Uso de variável não declarada.
- `E0103`: Redeclaração de variável já existente no mesmo escopo ou duplicata em padrão de desempacotamento.
- `E0104`: Incompatibilidade de tipos em declaração, operação unária/binária, elementos de array ou aridade de desempacotamento.
- `E0105`: Divisão ou módulo por zero detectado em tempo de compilação.
- `E0106`: Declaração de constante sem inicializador ou tipo de array `T[]` com tamanho omitido sem expressão inicializadora.
- `E0107`: Tentativa de modificação, atribuição ou incremento/decremento em símbolo constante imutável ou elemento de tupla.
- `E0108`: Índice constante fora dos limites, índice de tupla não-constante, tamanho de array `<= 0` ou repetição de array por fator `<= 0`.
- `E0109`: Uso de `break` ou `continue` fora de um laço de repetição ou referenciando um rótulo de laço inexistente/inativo.
- `E0110`: Função `fun` sem instrução `return` válida em todos os caminhos de execução ou tipo de retorno incompatível.
- `E0111`: Instrução `return` fora do corpo de uma função `fun` ou procedimento `act`, ou tentativa de retornar expressão com valor dentro de um `act`.
- `E0112`: Parâmetro duplicado na assinatura de `fun`/`act` ou argumento nomeado repetido na chamada.
- `E0113`: Uso ilegal do tipo `void` como variável, elemento de coleção ou retorno de `fun` (apenas válido como assinatura de retorno implícita/explícita de `act`).
- `E0114`: Parâmetro nomeado desconhecido ou número excessivo de argumentos fornecidos para a função/procedimento.
- `E0115`: Argumento para parâmetro 'ref' ou 'out' deve ser um lvalue mutável (identificador de variável mutável ou índice).
- `E0116`: Incompatibilidade no modo de passagem de argumento ('ref'/'out'/valor) entre chamada e declaração.
- `E0117`: Parâmetro 'out' deve ser definitivamente atribuído em todos os caminhos de execução antes do término/retorno da função.
- `E0118`: Não é permitido capturar parâmetros 'ref' ou 'out' no escopo de closures internas.
- `E0123`: Ponto de entrada explícito (`--entry` / `sigma.toml`) não encontrado, com assinatura incompatível ou em arquivo com instruções soltas no topo.
- `E0124`: Acesso ilegal a membro ou acessor (`get`/`set`/`init`) restrito por `private`, `protected` ou ausência de acessor `get`.
- `E0125`: Modificação ilegal de propriedade somente-leitura (`{ get; }`), `init`-only fora do `new`, ou uso de `set` em `record` imutável.
- `E0126`: Declaração inválida de acessores (acessor duplicado, `set` e `init` simultâneos, ou acessor mais permissivo que o membro).
- `E0127`: Uso incorreto de método estático em instância, método de instância no nome do tipo, ou binding inválido de método.
- `E0128`: Uso ilegal de `this` fora de método de instância ou dentro de método `static`.
- `E0129`: Módulo não encontrado, erro de leitura ou ciclo de importação detectado.
- `E0130`: Símbolo importado/acessado inexistente no módulo ou inacessível por não ser `public`/`internal`.
- `E0131`: Linguagem ou ABI `extern` desconhecida ou não suportada.
- `E0132`: Tipo ou modo de parâmetro (`ref`/`out`) incompatível com a fronteira FFI `extern`.
- `E0133`: Fonte/biblioteca nativa não encontrada, erro de compilação C/C++ ou símbolo ausente no binário.
- `E0134`: Esquema de URL inválido ou não suportado em `import` remoto (apenas `http://` e `https://`).
- `E0135`: Erro estrutural ou de compilação de biblioteca (`--lib` com instruções soltas no topo ou falha no linker).
- `E0136`: Erro ao localizar, extrair ou carregar pacote `.sgmpkg`.
- `E0137`: Expressão SemVer inválida ou `sigma.lock` ausente/desatualizado no modo `--frozen`.
- `E0138`: Dependência não encontrada no store/origem ou conflito de versão SemVer.
- `E0139`: Falha ao clonar repositório Git direto, `tag`/`branch`/`rev` inválida ou `sigma.toml` ausente.
- `E0140`: Erro de configuração/consulta de mirror ou pacote não encontrado nos mirrors ativos.
- `E0141`: Aridade incorreta de argumentos de tipo genérico ou falha ao inferir parâmetro de tipo.
- `E0142`: Tipo concreto não satisfaz a restrição `where` declarada no parâmetro de tipo.
- `E0143`: Parâmetro de tipo genérico duplicado ou uso inválido de wildcard `<?>` em instanciação.
- `E0144`: Inicializador ou inicialização em `new` em propriedade puramente computada (sem *backing field*).
- `E0145`: Tipo concreto não implementa membro obrigatório de interface, assinatura incompatível, visibilidade não-`public` ou acessor ausente.
- `E0146`: Tentativa de instanciar `interface` diretamente via `new`.
- `E0147`: Ciclo na hierarquia de interfaces/classes ou tentativa de herdar de tipo não-interface.
- `E0148`: Tentativa de herdar de classe `sealed` ou sobrescrever método `sealed` ou não-`virtual`.
- `E0149`: Tentativa de instanciar classe `abstract` diretamente ou declarar método `abstract` fora de `abstract class`.
- `E0150`: Subclasse concreta não implementa método `abstract` herdado, ou `struct`/`record` tentando herdar classe.
- `E0151`: `override` sem método base compatível, assinatura incompatível ou herança múltipla de classes.
- `E0152`: Uso inválido de `super` fora de subclasse ou chamada `super` para método `abstract`.
- `E0153`: Uso de método/construtor/`static` dentro de `enum`, `new` em `enum`, ou acesso a metadado sem `()`.
- `E0154`: Metadado ausente/incompatível em variante de `enum` ou valor subjacente inválido/duplicado.
- `E0155`: Sobrecarga ambígua (chamada ambígua, conflito de aridade com valores padrão, ou referência de primeira classe a símbolo sobrecarregado).
- `E0156`: Assinatura de operador sobrecarregado inválida (`static`/instância incorreto, aridade errada, ausência do tipo declarante, `ref`/`out`, retorno incompatível ou mutação em `record`).
- `E0157`: Acesso inseguro a membro/operação sobre tipo anulável `T?` sem narrowing ou operador nulo-seguro (`?.`/`??`).
- `E0158`: Uso inválido do modificador `weak` (permitido apenas em campos anuláveis `T?` de `class`, `interface` ou `object`).
- `E0159`: Padrão de `switch` incompatível com o tipo do escrutínio (inclui `null` em não-anulável e faixa em não-ordenável).
- `E0160`: Bindings inconsistentes em padrão multi-pattern `|` no `switch`.
- `E0161`: Expressão guard `when` no `switch` não avalia para `bool`.
- `E0162`: `switch` expressão não exaustivo (ausência de braço `default =>`).
- `E0163`: `throw` de valor que não é `Exception` nem subclasse.
- `E0164`: Tipo em `catch`/`rethrow` que não é `Exception` nem subclasse.
- `E0165`: Bloco `try` sem nenhuma cláusula `catch`, `rethrow` ou `finally`.
- `E0167`: Uso de `rethrow;` fora de um bloco `catch`.
- `W0001`: Variável declarada e não utilizada (ignorada se prefixada com `_` ou curinga `_`).

## Módulos Adicionados na `v0.5.0`
- `syntax/parser_switch.ml` — parser de `switch` (statement/expr, `..`, `when`, `|`, `default`).
- `syntax/parser_try.ml` — parser de `try`/`catch`/`rethrow`/`finally`/`throw`.
- `sema/sema_object.{mli,ml}` — tipo raiz `object` e validação de `override` (`toString`, `equals`, `hash`).
- `sema/sema_null.{mli,ml}` — null safety (`T?`, `null`, `?.`, `??`, `??=`, `as`, narrowing, `weak`).
- `sema/sema_switch.{mli,ml}` — checagem e desugaring de `switch` (statement e expressão via IIFE).
- `sema/sema_try.{mli,ml}` — injeção de `Exception` em Sigma puro e checagem de `try`/`catch`/`rethrow`/`throw`.
- `sema/stdlib_{math,complex,types}.ml` — carregadores dos módulos `stdlib/{math,complex,types}.sgm` (100% Sigma, `camelCase`).
- `ir/lower_try.ml` — lowering de `try`/`catch`/`rethrow`/`finally` para `OP_TRY_ENTER`/`OP_TRY_EXIT`/`OP_THROW`/`OP_GET_EXN`.
- `codegen/c_rt_mem.ml` — RC intrusivo, string arena com *frame mark/reset*, `weak_rc`/`alive` e `-DSIGMA_DEBUG_MEM`.
- `codegen/c_rt_exn.ml` — exceções C99 via `setjmp`/`longjmp` (`_sgm_exn_bufs`, `sgm_throw`).
- `codegen/codegen_c_escape.ml` — análise de escape, liberação por escopo e *move elision* em `return`.

## Módulos Adicionados na `v0.6.0`
- `stdlib/collections.sgm` & `sema/stdlib_collections.ml` — contratos base 100% em Sigma (`Iterator`, `Iterable`, `ReadOnlyCollection`, `Collection`, `Sequence`, `Set`, `Map`, `MapEntry`, `Comparable`, `Comparator`).
- `sema/sema_collections.ml` — detecção de `Iterable<T>` e desugaring de `foreach` para `iterator()`/`hasNext()`/`next()`.
