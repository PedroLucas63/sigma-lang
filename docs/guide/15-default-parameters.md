# 15. Valores Padrão em Parâmetros (*Default Parameters*)

Funções (`fun`), procedimentos (`act`), métodos (de instância e `static`), construtores e lambdas suportam valores padrão em parâmetros.

---

## 1. Sintaxe e Regras

```sigma
fun conectar(host: string, porta: int = 8080, ssl: bool = true): string {
    return host + ":" + porta;
}

var a := conectar("localhost");                 # porta=8080, ssl=true
var b := conectar("localhost", ssl = false);    # porta=8080, ssl=false
```

- Parâmetros com valor padrão devem vir **após** todos os parâmetros obrigatórios (`E0002`).
- Parâmetros `ref`, `out` e variádicos (`...`) não podem ter valor padrão (`E0002`).
- **Precedência sobre *currying*:** ao omitir argumentos finais que possuem valor padrão, a chamada é completada automaticamente com os valores padrão em vez de gerar aplicação parcial.
