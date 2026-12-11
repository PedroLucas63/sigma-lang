# 17. Sobrecarga de Operadores (*Operator Overloading*)

Estruturas (`class`, `struct`, `record`) podem redefinir operadores aritméticos, relacionais, de incremento/decremento, indexação e atribuição composta.

---

## 1. Operadores Suportados

| Categoria | Sintaxe | Obrigatório `static`? |
| :--- | :--- | :--- |
| Unários | `static operator +(v: T): R`, `-(v: T): R` | Sim |
| Inc / Dec | `static operator ++(v: T): T`, `--(v: T): T` | Sim |
| Binários | `static operator +(a: T, b: U): R` (`+`, `-`, `*`, `/`, `//`, `%`, `^`) | Sim |
| Relacionais | `static operator ==(a: T, b: U): bool` (`==`, `!=`, `<`, `>`, `<=`, `>=`) | Sim |
| Indexação | `operator [](key: K): V` e `operator []=(key: K, val: V)` | Não (instância) |
| Composto manual | `operator +=(other: U)` (`+=`, `-=`, `*=`, `/=`, `//=`, `%=`, `^=`) | Não (instância) |

---

## 2. Regras Automáticas e Ergonomia

- **`!=` automático:** se `operator ==` for definido e `operator !=` for omitido, `a != b` é derivado automaticamente como `not (a == b)` (com suporte a override manual).
- **Atribuição composta (`+=`..`^=`):** se um operador composto manual não for definido, `a += b` deriva automaticamente de `a = a + b` quando `a` for mutável.
- **Comparações encadeadas:** `a < b <= c` avalia `b` apenas uma vez e aplica `(a < b) and (b <= c)`.
- **`record` imutável:** não permite declarar `operator []=` nem operadores compostos (`E0156`), nem sofrer `+=`/`++` (`E0125`).
- **Indexadores com qualquer chave:** `operator [](key: K)` aceita qualquer tipo de chave (`int`, `string`, tuplas, estruturas).
