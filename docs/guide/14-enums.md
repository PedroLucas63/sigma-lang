# 14. Enumerações (`enum`)

Enumerações definem um conjunto fechado de variantes nomeadas com suporte opcional a **valores subjacentes** (`int`, `str`, `char`) e **metadados no cabeçalho**.

---

## 1. Sintaxe

```sigma
pub enum Nivel { BAIXO, MEDIO, ALTO }

pub enum StatusHttp : int {
    OK = 200,
    NOT_FOUND = 404,
    ERROR = 500
}

pub enum Planeta(massa: double, raio: double) {
    MERCURIO(3.30e23d, 2.44e6d),
    TERRA(5.97e24d, 6.37e6d)
}
```

---

## 2. Métodos Internos e Metadados

| Membro | Retorno | Descrição |
| :--- | :--- | :--- |
| `v.name()` | `str` | Nome da variante (ex: `"TERRA"`). |
| `v.ordinal()` | `int` | Índice posicional 0-based. |
| `v.value()` | `T` | Valor subjacente (`int`, `str`, `char` ou ordinal). |
| `v.<meta>()` | `T` | Getter do campo de metadado declarado no cabeçalho (ex: `Planeta.TERRA.massa()`). |
| `Enum.values()` | `Enum[N]` | Array estático com todas as variantes na ordem de declaração. |

> **Restrições (`E0153` / `E0154`):** `enum` não aceita métodos customizados, construtores no corpo, membros `static` nem instanciação via `new`.
