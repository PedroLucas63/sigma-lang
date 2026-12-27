# 11. Interfaces (`interface`)

Uma `interface` define um contrato polimórfico de métodos (`fn`/`act`) e propriedades (`{ get; set; init; }`) que pode ser implementado por `class`, `struct` e `record`.

---

## 1. Sintaxe

```sigma
pub interface Nomeavel {
    fn nome(): str;
    rotulo: str { get; }
}

pub interface Serializable {
    fn to_json(): str;
}

pub interface Entidade : Nomeavel, Serializable {
    id: int { get; }
}
```

- Interfaces suportam **herança múltipla** entre si (`interface A : B, C`).
- Todos os membros declarados em uma `interface` são implicitamente `pub` e não possuem corpo.
- Não é possível instanciar uma `interface` diretamente via `new` (`E0146`).

---

## 2. Implementação em `class`, `struct` e `record`

```sigma
pub class Usuario : Entidade {
    pub id: int;
    pub _nome: str;

    pub Usuario(id: int, nome: str) {
        self.id = id;
        self._nome = nome;
    }

    pub fn nome(): str { return self._nome; }
    pub rotulo: str { get => self._nome; }
    pub fn to_json(): str { return "{\"id\":" + self.id + "}"; }
}
```

- Todos os membros da interface devem ser implementados como `pub` com assinatura e acessores compatíveis (`E0145`).
- Subclasses de uma `class` que implementa uma interface herdam automaticamente os contratos da classe base.

---

## 3. Restrições Genéricas (`where T is Interface`)

```sigma
fn imprimir_nome<T>(item: T): str where T is Nomeavel {
    return item.nome();
}
```

---

## 4. Diagnósticos Relacionados

| Código | Descrição |
| :--- | :--- |
| `E0145` | Membro obrigatório não implementado, assinatura incompatível, visibilidade não-`pub` ou acessor ausente. |
| `E0146` | Tentativa de instanciar `interface` diretamente via `new`. |
| `E0147` | Ciclo na hierarquia de interfaces ou herança de tipo inválido. |
