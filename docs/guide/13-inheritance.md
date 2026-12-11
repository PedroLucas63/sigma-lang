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
public abstract class Forma {
    public nome: string;

    public Forma(nome: string) {
        this.nome = nome;
    }

    public abstract fun area(): double;

    public virtual fun descrever(): string {
        return "Forma: " + this.nome;
    }
}

public sealed class Circulo : Forma {
    public raio: double;

    public Circulo(raio: double) : super("Circulo") {
        this.raio = raio;
    }

    public override fun area(): double {
        return 3.14159d * this.raio * this.raio;
    }

    public sealed override fun descrever(): string {
        return super.descrever() + " (r=" + this.raio + ")";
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
