# Estado Atual do Projeto — Sigma (`.context/STATE.md`)

> **Instrução para a IA:** Mantenha este arquivo sempre abaixo de 80 linhas. Substitua itens concluídos por um resumo de 1 linha no histórico recente.

## Fase Atual
- **Linguagem:** **Sigma** (`.sgm`) — Propósito geral + Computação Científica & Estatística (performance compilada nível C/C++).
- **Milestone:** `v0.4.0 — Fase C (stdlib io, biblioteca de primitivos, nested types, interface, herança, enum, anotações)`
- **Git Flow:** Branch `develop` (Issue `#5` concluída).
- **Ambiente:** OCaml `5.5.1`, Dune `3.24.2`, Opam `2.6.1`, GCC & Clang operacionais.

## Funcionalidades Prontas na CLI Unificada (`sigma`)
- [x] Comentários de linha `# ...` e comentários de bloco `/* ... */`.
- [x] Declaração de variáveis `int`, `float`, `double`, `decimal`, `bool`, `char`, `string` com `: <ty> =`, `:=` e zero-init `: <ty>;`.
- [x] Operações aritméticas unárias (`+`, `-`) e binárias (`+`, `-`, `*`, `/`, `//`, `^`, `%`) com parênteses `(expr)` e precedência matemática (`^` assoc. direita > unários > `* / // %` > `+ -`).
- [x] Divisão inteira `//` com truncamento em direção a zero e módulo `%` sempre não-negativo (Euclidiano) para `int`, `float`, `double` e `decimal`.
- [x] Isolamento estrito entre ponto flutuante binário (`float`/`double`) e base-10 exata (`decimal`, 128 bits) (`E0104`), permitindo apenas `int` com `decimal`.
- [x] Operações sobre `char` e `string`: concatenação (`+`), distância entre code points (`char - char -> int`), deslocamento Unicode (`char +/- int -> char`) e repetição (`char * int -> string`, `string * int -> string`).
- [x] Especificadores de formatação em strings interpoladas `"${expr : [fill][<|>|^][+][0][width][.prec]}"`: alinhamento à esquerda (`<`), direita (`>`) e centralizado (`^`) com caractere UTF-8 de preenchimento `fill`, sinal `+`, zero-padding `0` e precisão `.N` para `float`, `double`, `decimal` e truncamento de `string`.
- [x] Entrada de dados estaticamente tipada via biblioteca padrão `io` (`input(out ...)`, `input("{}/{}/{}", out ...)`, `input("{1}:{0}", out ...)`, `prompt(...)`, `read_line()`, `read_block()`) com suporte a `# @stdin:` em suítes `.sgm`.
- [x] Operadores lógicos e bitwise: `not`, `and`, `xor` e `or` (precedência `not > and > xor > or`) sobrecarregados com tipagem estrita para `bool` (lógicos, com curto-circuito em `and`/`or`) e `int` (bitwise 64-bit), além de shifts `<<` e `>>` (aritmético) exclusivos para `int`.
- [x] Operadores relacionais (`==`, `!=`, `<`, `>`, `<=`, `>=`) com suporte a comparações encadeadas de até 3 operandos (`a < x <= b`) e avaliação em curto-circuito (*short-circuit*) e operador ternário condicional `cond ? a : b` (associativo à direita, curto-circuito e promoção numérica, `tests/27_ternary_operator_test.sgm`).
- [x] Operadores de atribuição e incremento/decremento como expressões: `=`, `+=`, `-=`, `*=`, `/=`, `//=`, `%=`, `^=`, `and=`, `or=`, `xor=`, `<<=`, `>>=` (associativos à direita, com curto-circuito booleano em `and=`/`or=`) e `++`/`--` pré e pós-fixados (`++x`, `--x`, `x++`, `x--`) para `int`, `float`, `double`, `decimal` e `char`.
- [x] Saída padrão explícita via `io.print(...)` e `io.println(...)` (auto-import *lazy* `from io import *`, primitivos e tipos compostos `tuple`/`array`/`class`/`struct`/`record`); `<expr>;` avalia efeitos colaterais silenciosamente (`OP_POP`).
- [x] Estruturas condicionais `if (<expr-bool>) <stmt> [else <stmt>]` (com ou sem chaves, incluindo `else if`) e blocos de escopo léxico `{ <stmt>* }` em qualquer ponto do código (sem *shadowing* `E0103` e com descarte de variáveis locais ao sair das chaves `E0102`).
- [x] Declaração de constantes imutáveis `const` com inferência `:=` e tipo explícito `: <ty> =`, exigindo inicializador obrigatório (`E0106`) e proibindo estaticamente reatribuição ou incremento/decremento (`E0107`).
- [x] Tuplas heterogêneas com elementos imutáveis `(e1, e2, ...)` e tipo `(T1, T2, ...)` (zero-init recursivo, indexação constante `tuple[0]` e proibição de mutação posicional `E0107`), desempacotamento `var/const (a, b, _) := ...` com curinga `_`, arrays estáticos `T[N]` e tamanho inferido `T[]` (com mutação por índice, concatenação `+`, repetição `*`), operador spread `..` em literais de tupla/array e semântica de objetos por referência no heap (`E0108`).
- [x] Estruturas de repetição `while (<bool-expr>) <stmt>`, `for (<init>; <bool-expr>; <step>) <stmt>` (com declaração local simples/desempacotada ou expressão em `<init>`) e `foreach (var/const <binding> [:<type>] in <array>) <stmt>` (com suporte a variável simples e desempacotamento `var (a, b) in l`), além de laços rotulados `<label>:` e `break [<label>];` / `continue [<label>];` (`E0109`).
- [x] Funções de primeira classe `fun` e procedimentos `act`, aplicação parcial automática (currying), argumentos nomeados (`f(b=10, a=20)`), e closures com captura léxica de escopo e células de referência compartilhadas (`tests/10_closures_test.sgm`).
- [x] Parâmetros `shallow const` por padrão (reatribuição `a = ...` proibida com `E0107`, mutação de elementos `a[0] = ...` permitida), modificador `ref` para passagem por referência, modificador `out` com atribuição definitiva em todos os caminhos (`E0117`) e declaração inline `out var <name> [:<type>]` (`tests/11_ref_out_parameters_test.sgm`).
- [x] Funções e procedimentos anônimos `[fun|act]({<param>})[:<return-type>] => <command>` com inferência opcional do tipo de retorno em `fun`, corpo em expressão direta, comando inline sem chaves ou bloco `{ ... }`, closures léxicas, `ref`/`out`, currying, argumentos nomeados e IIFE (`tests/12_anonymous_functions_test.sgm`).
- [x] Testes integrados nativos `assert(actual, expected [, msg])`, `assert(cond)` e `assert_error("E01xx", snippet [, msg])` com suporte total na VM e no compilador C99.
- [x] Test runner `sigma test [--native | --parity]` e gerenciador de projetos (`sigma pkg init`, `sigma.toml`, `sigma run <script>`, `sigma pkg run <script>`).
- [x] Suíte modular de testes em arquivos `.sgm` reais em `tests/` com 541 asserções cobrindo todas as funcionalidades e diagnósticos da linguagem com paridade absoluta (20 suítes).
- [x] Ponto de entrada automático `main` (`act main()`, `act main(args: string[])`, `fun main(): int`, `fun main(args: string[]): int`) quando o arquivo não possui instruções executáveis no topo, com suporte a `args[0]` + argumentos CLI e propagação de exit code (`tests/14_auto_main_test.sgm`).
- [x] Scripts com funções de entrada no `sigma.toml` (`:fn`, `arquivo.sgm:fn`) e flag `--entry <fn>` em `sigma run`/`build`/`emit-c` com diagnóstico `E0123`.
- [x] Estruturas definidas pelo usuário (`class`, `struct`, `record` — Fase 1) com instanciação obrigatória via `new` (`new T { ... }` / `new R(...)`, `E0122`), atribuição múltipla com parênteses `(a, b) = rhs;` (swap seguro e desempacotamento de tuplas, estruturas e arrays com *rest slice* no último alvo `var (a, b) := [1, 2, 3, 4]`), acesso `.campo`, operadores compostos/`++`/`--` e diagnósticos `E0119`..`E0122` (`tests/13_user_defined_types_test.sgm`).
- [x] Modificadores de acesso (`public`, `protected`, `private`, `internal`; padrão `private` em `class`/`struct` e `public` em `record` posicional) e acessores estilo C# (`get`, `set`, `init` contextuais) com diagnósticos `E0124`..`E0126` (`tests/15_access_modifiers_properties_test.sgm`).
- [x] Métodos de instância (`this` opcional quando não há *shadowing*, mutação livre em `class`/`struct` com bloqueio em `const struct`, primeira classe `obj.m`) e métodos estáticos (`static fun`/`act`, `Tipo.m`) com modificadores de acesso (`E0127`..`E0128`, `tests/16_methods_test.sgm`).
- [x] Construtores primários (estilo C#, inclusive vazios `Ponto() {}`), construtores gerais sobrecarregados (`: this(...)`) e inicialização combinada `new T(...) { campo = val }` (`tests/17_constructors_test.sgm`).
- [x] Sistema de módulos (`import`/`from ... import ...`/`as`), exportação por visibilidade (`public`/`internal`/`private` em top-level) e carregamento preguiçoso (*lazy* / *tree-shaking* em VM e C99, `E0129`..`E0130`, `tests/18_modules_test.sgm`).
- [x] Detecção estática de divisão/módulo por zero (`E0105`).
- [x] Subcomandos da CLI (`dune exec sigma -- <cmd>`): `run`, `build` (`--lib`), `emit-c` (alias `transpile`), `test`, `check`, `lint`, `debug`, `pkg init|pack|add|remove|install|update|list|mirror|run`.
- [x] Pipeline de CI/CD GitHub Actions (`.github/workflows/`): testes OCaml, testes em `.sgm`, release com empacotamento multi-formato (`.tar.gz`, `.zip`, `.deb`, `SHA256SUMS.txt`), instalador `install.sh` e deploy automático no GitHub Pages.
- [x] Sincronização completa de `editors/vscode/`, `docs/` e `web/`.

## Próximos Passos Planejados (Resumo — ver [`.context/ROADMAP.md`](file:///var/home/pedrolcs/Dev/ocaml/.context/ROADMAP.md))
- **1–12. Fase A Concluída** (`v0.2.3+`: modularização, `class`/`struct`/`record`, `main`, `sigma.toml`, acesso/propriedades, métodos, `import` *lazy*, FFI C/C++, `import` por URL, `lib` & `.sgmpkg`, gerenciador SemVer/`sigma.lock`/`.sigma_modules/`, *mirrors* & repositórios Git).
- **13 (Concluído — Issue #1):** Templates / Generics (funções/métodos/estruturas `<T>`, `<?>`, `where`, variádicos `<Ts...>`, `E0141`..`E0143`, `tests/21_generics_templates_test.sgm`).
- **14 (Concluído — Issue #2):** Acessores `get`/`set`/`init` customizados em propriedades (`get { ... }`, `get => ...`, `set { ... }`, `value`, *backing field* `field`, `E0144`, `tests/22_custom_property_accessors_test.sgm`).
- **15 (Concluído — Issue #3):** Intrínsecos nativos de I/O (`__PRINT_STRING`, `__PRINT_INT`, `__PRINT_FLOAT`, `__PRINT_DOUBLE`, `__PRINT_DECIMAL`, `__PRINT_BOOL`, `__PRINT_CHAR`, `__PRINT_NEWLINE`, `__READ_LINE`, `__READ_BLOCK`, `tests/23_native_intrinsics_test.sgm`).
- **16 (Concluído — Issue #35):** Variádicos com `ref`/`out` (`ref Ts...`, `out Ts...` com inferência `out var` e alias em `foreach`) e intrínsecos de conversão (`__PARSE_*`, `__TRY_PARSE_*`, `tests/24_variadic_ref_out_parse_test.sgm`).
- **17 (Concluído — Issue #4):** Biblioteca padrão `io` ([`stdlib/io.sgm`](file:///var/home/pedrolcs/Dev/ocaml/stdlib/io.sgm)) com auto-import *lazy* (`from io import *`), `print`/`println` para primitivos e compostos, `read_line`/`read_block` e `input`/`prompt` sobrecarregados (`out Ts...`, máscaras `{}` e `{0}`, `tests/25_stdlib_io_test.sgm`, **662 asserções em 27 suítes**).
- **18 (Concluído — Issue #6):** Contratos polimórficos com `interface` implementáveis por `class`, `struct` e `record`, herança múltipla de interfaces, propriedades `{ get; set; init; }`, `where T is MinhaInterface`, despacho polimórfico em VM e C99 (`E0145`..`E0147`, `tests/26_interfaces_test.sgm`, **686 asserções em 28 suítes**).
- **19 (Concluído — Issue #5):** Estruturas aninhadas (*Nested Types*: `class`, `struct`, `record`, `interface` dentro de estruturas, visibilidade `private` padrão/`E0124`, multinível `Outer.Middle.Inner`, genéricos, nome curto interno e sanitização C99, `tests/31_nested_types_test.sgm`, **741 asserções**).
- **20 (Concluído — Issue #7):** Herança única de classes (`abstract`, `sealed`, `virtual`, `override`, `super`, `protected`, upcast, `is`/`is Tipo var` smart cast, downcast `(Tipo) expr`, variância `<? extends/super>`, integrado a tipos aninhados, `E0148`..`E0152`, `tests/32_inheritance_test.sgm`, **768 asserções**).
- **21 (Concluído — Issue #8):** Enumerações (`enum` com valor subjacente `int`/`string`/`char`, metadados no cabeçalho acessados como método `p.massa()`, `.name()`, `.ordinal()`, `.value()`, `.values()`, sem métodos/construtores/`static`, suporte aninhado, `E0153`..`E0154`, `tests/33_enums_test.sgm`, **797 asserções**).
- **22 (Concluído — Issue #56):** Valores padrão (*default parameters*) em `fun`, `act`, métodos de instância/`static`, construtores e lambdas (`param : T = expr`), preenchimento automático em chamadas parciais/nomeadas com precedência sobre *currying*, validação de ordem/modificadores (`E0002`) e tipo (`E0104`), `tests/34_default_params_test.sgm`, **823 asserções**).
- **23–24 (Fase C — `v0.4.0`):** sobrecarga de métodos (`#24`) e sobrecarga de operadores (`#26`).
- **24–30 (Fase D1 — `v0.5.0`):** `math` (`#12`), Runtime/ARC estilo `shared_ptr` (`#13`), `object` (`#25`), `null` safety (`#27`), `switch` pattern matching (`#28`), exceções (`#29`) e biblioteca de primitivos (`#36`).
- **31–32 (Fase D2 — `v0.6.0`):** base `Collection`/`Enumeration` (`#10`) e coleções dinâmicas (`list`, `stack`, `queue`, `set`, `dict`, `#11`).
- **33 (Fase E1 — `v0.7.0`):** Biblioteca de Ciência de Dados & CSV (`#14`).
- **34–35 (Fase E2 — `v1.0.0`):** Vetores/Matrizes/GPU (`#15`) e análise aprofundada para a `v1.0` (`#16`).
- **36–42 (Fase F — `v2.0.0`):** programação WEB (`udp`/`tcp`/`http`), `async`/`await` (`Task`), concorrência (`#30`–`#32`), API de testes avançada em Sigma e reescrita de `sigma pkg` em Sigma.

## Histórico de Sessões (Resumo Compacto)
- **2026-10-19:** Inicialização do monorepo AI-First, bootstrap OCaml 5.5.1 + Dune 3.24.2, identidade **Sigma (`.sgm`)** e primitivos (`ADR-001` a `ADR-014`).
- **2026-10-20:** Operações aritméticas, lógicas/bitwise, relacionais encadeados e curto-circuito (`ADR-015` a `ADR-017`).
- **2026-10-21:** Atribuições (`=`, `<op>=`), `++`/`--`, `print`/`println`, condicionais `if`/`else` e blocos `{ ... }` (`ADR-018` a `ADR-020`).
- **2026-10-24:** Constantes `const`, testes integrados (`assert`, `assert_error`), `sigma test` (`--parity`), `sigma.toml` e CI/CD (`ADR-021` a `ADR-023`).
- **2026-10-27:** Tuplas imutáveis, desempacotamento, arrays estáticos, spread `..` e semântica de referência (`ADR-024`).
- **2026-10-29:** Laços `while`, `for`, `foreach`, rótulos `break`/`continue` (`ADR-025`), `input`/`prompt`, `${expr:spec}` (`ADR-026`) e transpilação `sigma emit-c` (`ADR-027`).
- **2026-11-02:** Streaming de stdout imediato (`v0.2.2`), funções/procedimentos (`fun`/`act`), currying, parâmetros nomeados (`ADR-028`), closures com captura léxica (`ADR-029`) e parâmetros `shallow const`, `ref`, `out` e `out var` (`ADR-030`, 334 asserções).
- **2026-11-08:** Funções e procedimentos anônimos `[fun,act]({<param>})[:<ret>] => <command>` com inferência de retorno, comandos inline/bloco e paridade VM/C99 (`ADR-031`, 379 asserções em 12 suítes).
- **2026-11-24:** Refatoração modular completa da toolchain (`syntax`, `sema`, `ir`, `interp`, `codegen`, `common`, `bin`, `test`) com 100 arquivos $\le 300$ linhas e `check_file_sizes.sh --strict` no CI (`ADR-034`), seguida da Fase 1 de `class`, `struct` e `record` com 415 asserções em 13 suítes (`ADR-035`).
- **2026-11-25:** Ponto de entrada automático `main`, scripts `sigma.toml` (`--entry`, `E0123`), modificadores de acesso e `get`/`set`/`init` (`E0124`..`E0126`), métodos (`this` implícito, primeira classe, `E0127`..`E0128`), construtores primários/gerais (`new(...) { ... }`) e sistema de módulos `import`/`from`/`as` com *tree-shaking* (`E0129`..`E0130`, **517 asserções em 18 suítes**).
