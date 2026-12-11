# 11. Interfaces (`interface`)

Uma `interface` define um contrato polimórfico de métodos (`fun`/`act`) e propriedades (`{ get; set; init; }`) que pode ser implementado por `class`, `struct` e `record`.

---

## 1. Sintaxe

```sigma
public interface Nomeavel {
    fun nome(): string;
    rotulo: string { get; }
}

public interface Serializable {
    fun to_json(): string;
}

public interface Entidade : Nomeavel, Serializable {
    id: int { get; }
}
```

- Interfaces suportam **herança múltipla** entre si (`interface A : B, C`).
- Todos os membros declarados em uma `interface` são implicitamente `public` e não possuem corpo.
- Não é possível instanciar uma `interface` diretamente via `new` (`E0146`).

---

## 2. Implementação em `class`, `struct` e `record`

```sigma
public class Usuario : Entidade {
    public id: int;
    public _nome: string;

    public Usuario(id: int, nome: string) {
        this.id = id;
        this._nome = nome;
    }

    public fun nome(): string { return this._nome; }
    public rotulo: string { get => this._nome; }
    public fun to_json(): string { return "{\"id\":" + this.id + "}"; }
}
```

- Todos os membros da interface devem ser implementados como `public` com assinatura e acessores compatíveis (`E0145`).
- Subclasses de uma `class` que implementa uma interface herdam automaticamente os contratos da classe base.

---

## 3. Restrições Genéricas (`where T is Interface`)

```sigma
fun imprimir_nome<T>(item: T): string where T is Nomeavel {
    return item.nome();
}
```

---

## 4. Diagnósticos Relacionados

| Código | Descrição |
| :--- | :--- |
| `E0145` | Membro obrigatório não implementado, assinatura incompatível, visibilidade não-`public` ou acessor ausente. |
| `E0146` | Tentativa de instanciar `interface` diretamente via `new`. |
| `E0147` | Ciclo na hierarquia de interfaces ou herança de tipo inválido. |
