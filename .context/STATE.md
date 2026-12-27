# Estado Atual do Projeto — Sigma (`.context/STATE.md`)

> **Instrução para a IA:** Mantenha este arquivo sempre abaixo de 80 linhas. Substitua itens concluídos por um resumo de 1 linha no histórico recente.

## Fase Atual
- **Linguagem:** **Sigma** (`.sgm`) — Propósito geral + Computação Científica & Estatística (performance compilada nível C/C++).
- **Milestone:** `v0.5.0 — Fase de Estabilização` (`develop` em `ee3a88a`, todas as features de `v0.5.0` integradas).
- **Git Flow:** Branch `feature/stabilize-v050-sync` (base `develop`).
- **Ambiente:** OCaml `5.5.1`, Dune `3.24.2`, Opam `2.6.1`, GCC & Clang operacionais.
- **Baseline:** `dune runtest` PASS | **50/50 suites | 1160/1160 asserções | VM == C99 OK** | **190 arquivos | >500: 0 | 301–500: 0**.

## Funcionalidades Prontas (`v0.1.0` → `v0.5.0`)
- [x] Núcleo: comentários `#`/`/* */`, primitivos `int`/`float`/`double`/`decimal`/`bool`/`char`/`str`/`object`, literais `inf`/`nan`, aritmética (`//` trunc., `%` euclidiano, `^`), lógicos/bitwise (`and`/`or`/`xor`/`not`/`<<`/`>>`), ternário, atribuições compostas, `++`/`--`, strings interpoladas `${expr:spec}`.
- [x] Controle de fluxo: `if`/`else`, `while`, `for`, `foreach`, rótulos `break`/`continue`, `switch` moderno (statement/expr, `a..b`, `when`, `|`, `default:`), exceções `try`/`catch`/`rethrow`/`finally`/`throw` + `Exception`.
- [x] Funções & Closures: `fn`/`act`, lambdas `=>`, currying, nomeados, default params, sobrecarga, `shallow const`, `ref`/`out`/`out var`, closures léxicas.
- [x] Tipos & OOP: `class`, `struct`, `record`, `interface`, `enum`, nested types, herança única (`abstract`/`sealed`/`virtual`/`override`/`super`), generics (`<T>`, `where`), acessores customizados, sobrecarga de `operator`, `x is Tipo nome` (sem `var`), safe cast `as`.
- [x] Memória & Null Safety: RC determinístico C99 (`c_rt_mem.ml`), string arena com *frame mark/reset*, *move elision*, `T?`/`null`/`?.`/`??`/`??=`, `is null`/`is not null`, `weak T?` com control block (`alive`/`weak_rc`).
- [x] Módulos & FFI: `import`/`from ... import ...`/`as` lazy (*tree-shaking*), `extern "c"/"c++"`, import remoto por URL, `sigma.toml`, `sigma pkg`, `sigma build --lib`, `.sgmpkg`, `sigma.lock`.
- [x] Stdlib 100% em Sigma (`camelCase`): `io` (auto-import), `math` (constantes, IEEE 754, trig/hiperb., combinatória, polinômios especiais, `^` nativo), `complex` (`struct Complex` + operadores), `types` (`Int`/`Float`/`Double`/`Decimal`/`Bool`/`Char`/`Str`, sem auto-import).
- [x] CLI & CI/CD: `run`, `build`, `emit-c`, `test [--native|--parity]`, `check`, `lint`, `debug`, `pkg`; GitHub Actions com cache Opam/Dune/npm e validação Conventional Commits.

## Próximos Passos (Estabilização `v0.5.0`)
1. Concluir `feature/stabilize-v050-sync` (`.context/`, `editors/vscode/syntaxes/sigma.tmLanguage.json`).
2. Rodar bateria de testes de borda/estresse (`try`/`finally` com `return`, `switch` + `null` + `object`, `math`/`complex`/`types`).
3. Abrir `release/v0.5.0` → PR para `main` para fechar a release e issues `in-review`.
4. **Milestones futuras (17 issues abertas):** `#9`, `#10`, `#11`, `#14`–`#20`, `#30`–`#32`, `#59`, `#60`, `#64`, `#73`.

## Histórico de Sessões (Resumo Compacto)
- **2026-10-19 → 2026-11-26:** Bootstrap OCaml/Dune (`ADR-001`–`014`), aritmética/lógica/controle/laços/funções/closures/lambdas (`ADR-015`–`031`), modularização ≤300 linhas (`ADR-034`), `class`/`struct`/`record`, módulos *lazy*, FFI C/C++, URL imports, `sigma pkg` (`ADR-035`–`041`).
- **2026-11-29 → 2026-12-11:** `stdlib/io.sgm`, `interface`, nested types, herança, `enum`, defaults, sobrecarga e `operator` (`ADR-042`–`044`).
- **2026-12-27:** Keywords estilo Rust (`#66`, PR #67), RC determinístico + arena (`#13`, PRs #68–#69), `object` (`#25`, PR #70), cache CI (PR #71), null safety + `weak T?` (`#27`, PRs #72/#75), `is null`/`is not null` (`#74`, PR #76), `switch` pattern matching + `x is Tipo nome` (`#28`, PR #77), exceções `try`/`catch`/`rethrow`/`finally`/`throw` (`#29`, PR #78), `stdlib/math.sgm` (`#12`, PR #79), `inf`/`nan` + `camelCase` + `stdlib/complex.sgm` (PR #80), `stdlib/types.sgm` (`#36`, PR #81), simplificação `math` com `^` (PR #82).
