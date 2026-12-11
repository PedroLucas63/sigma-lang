# 12. Estruturas Aninhadas (*Nested Types*)

Tipos (`class`, `struct`, `record`, `interface` e `enum`) podem ser declarados dentro de outras estruturas para encapsular detalhes de implementação ou agrupar modelos auxiliares.

---

## 1. Sintaxe e Visibilidade

```sigma
public class Pedido {
    public class Item {
        public sku: string;
        public qtd: int;
    }

    private enum Estado { ABERTO, FECHADO }
}

var item := new Pedido.Item { sku = "ABC", qtd = 2 };
```

- O modificador padrão de um tipo aninhado é `private` (acessível apenas dentro da estrutura envolvente, `E0124`).
- Use `public` ou `internal` para expor o tipo aninhado externamente via `Outer.Inner` ou em múltiplos níveis (`Outer.Middle.Inner`).

---

## 2. Genéricos e Escopo

- Dentro da estrutura envolvente, o tipo aninhado pode ser referenciado pelo nome curto (`Item`) ou qualificado (`Pedido.Item`).
- Tipos aninhados podem possuir parâmetros genéricos próprios ou compor tipos genéricos da estrutura externa.
