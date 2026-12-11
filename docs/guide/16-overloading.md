# 16. Sobrecarga de Métodos e Funções (*Overloading*)

A Sigma permite declarar múltiplas funções (`fun`/`act`), métodos de instância/`static`, construtores e métodos `virtual`/`override` com o mesmo nome, desde que suas assinaturas sejam distinguíveis.

---

## 1. Critérios de Desambiguação

- **Número de parâmetros** (aridade).
- **Tipos dos parâmetros** (correspondência exata tem prioridade sobre compatibilidade por subtipo/interface).
- **Modo de passagem** (`val` vs `ref`/`out`).

```sigma
public class Logger {
    public act log(msg: string) { println(msg); }
    public act log(code: int, msg: string) { println("[${code}] ${msg}"); }
}
```

---

## 2. Diagnósticos (`E0155`)

- Assinatura duplicada ou conflito de aridade efetiva com parâmetros padrão gera `E0155`.
- Chamada ambígua ou referência de primeira classe (`var f := obj.log;`) para símbolo sobrecarregado sem assinatura única gera `E0155`.
