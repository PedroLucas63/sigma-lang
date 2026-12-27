# 13. Herança de Classes (`abstract`, `sealed`, `virtual`, `override`, `super`, `is`)

A Sigma suporta **herança única** exclusiva para `class` (`struct` e `record` não herdam classes, `E0150`).

---

## 1. Modificadores de Classe e Método

| Modificador | Onde se aplica | Efeito |
| :--- | :--- | :--- |
| `abstract` | `class`, método | Impede `new` direto (`E0149`); método sem corpo obrigatório em subclasses concretas (`E0150`). |
| `sealed` | `class`, `override` | Impede herança da classe ou sobrescrita adicional do método (`E0148`). |
| `virtual` | método em `class` | Permite que subclasses sobrescrevam o método com `override`. |
| `override` | método em subclasse | Sobrescreve método `virtual` ou `abstract` da classe base (`E0151`). |

---

## 2. Exemplo Completo

```sigma
pub abstract class Forma {
    pub nome: str;

    pub Forma(nome: str) {
        self.nome = nome;
    }

    pub abstract fn area(): double;

    pub virtual fn descrever(): str {
        return "Forma: " + self.nome;
    }
}

pub sealed class Circulo : Forma {
    pub raio: double;

    pub Circulo(raio: double) : super("Circulo") {
        self.raio = raio;
    }

    pub override fn area(): double {
        return 3.14159d * self.raio * self.raio;
    }

    pub sealed override fn descrever(): str {
        return super.descrever() + " (r=" + self.raio + ")";
    }
}
```

---

## 3. Verificação de Tipo, *Smart Cast* e *Downcast*

- **Verificação:** `expr is Tipo` retorna `bool`.
- **Smart Cast:** `if (forma is Circulo var c) { ... }` vincula `c` já tipado como `Circulo` no escopo do bloco.
- **Downcast explícito:** `(Circulo) forma`.
- **Variância em genéricos:** `<? extends Base>` e `<? super Sub>`.

---

## 4. Diagnósticos Relacionados

| Código | Descrição |
| :--- | :--- |
| `E0148` | Herança de classe `sealed` ou sobrescrita de método `sealed` / não-`virtual`. |
| `E0149` | Instanciação direta de classe `abstract` ou método `abstract` em classe concreta. |
| `E0150` | Subclasse concreta sem implementação de método `abstract` ou `struct`/`record` herdando classe. |
| `E0151` | `override` sem método base compatível ou herança múltipla de classes. |
| `E0152` | Uso inválido de `super` fora de subclasse ou chamando método `abstract`. |
