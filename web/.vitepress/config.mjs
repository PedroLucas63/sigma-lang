import fs from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { defineConfig } from 'vitepress'

const __dirname = path.dirname(fileURLToPath(import.meta.url))
const webRoot = path.resolve(__dirname, '..')
const repoRoot = path.resolve(webRoot, '..')
const sigmaGrammar = JSON.parse(
  fs.readFileSync(path.join(repoRoot, 'editors/vscode/syntaxes/sigma.tmLanguage.json'), 'utf8')
)

export default defineConfig({
  title: 'Sigma',
  description: 'Linguagem de programação estaticamente tipada de propósito geral e computação científica com desempenho nativo C99.',
  lang: 'pt-BR',
  srcDir: '../docs',
  outDir: './.vitepress/dist',
  base: process.env.VITEPRESS_BASE || '/sigma-lang/',
  ignoreDeadLinks: true,

  markdown: {
    languages: [
      {
        ...sigmaGrammar,
        name: 'sigma',
        aliases: ['sgm']
      }
    ]
  },

  vite: {
    resolve: {
      alias: {
        vue: path.join(webRoot, 'node_modules/vue'),
        'vue/server-renderer': path.join(webRoot, 'node_modules/vue/server-renderer')
      }
    }
  },

  themeConfig: {
    search: {
      provider: 'local'
    },

    nav: [
      { text: 'Início', link: '/' },
      { text: 'Começar', link: '/guide/00-getting-started' },
      { text: 'Guia', link: '/guide/01-variables-and-types' },
      { text: 'API', link: '/api/' },
      { text: 'Especificação', link: '/spec/grammar-and-types' },
      { text: 'CLI', link: '/tools/cli-reference' },
      { text: 'Playground', link: '/playground.html', target: '_self' }
    ],

    sidebar: [
      {
        text: 'Começando',
        items: [
          { text: 'Instalação e Primeiros Passos', link: '/guide/00-getting-started' },
          { text: 'Visão Geral da Documentação', link: '/README' },
          { text: 'Referência Rápida (API)', link: '/api/' }
        ]
      },
      {
        text: 'Guia da Linguagem',
        items: [
          { text: '01. Tipos Primitivos e Variáveis', link: '/guide/01-variables-and-types' },
          { text: '02. Operadores e Expressões', link: '/guide/02-operators-and-expressions' },
          { text: '03. Condicionais, Laços e Blocos', link: '/guide/03-control-flow-and-blocks' },
          { text: '04. Testes e Projetos (sigma.toml)', link: '/guide/04-testing-and-project-management' },
          { text: '05. Tuplas, Arrays e Referências', link: '/guide/05-tuples-and-arrays' },
          { text: '06. Funções, Act, Closures e ref/out', link: '/guide/06-functions-and-actions' },
          { text: '08. Ponto de Entrada main e Scripts', link: '/guide/08-entry-points-and-scripts' },
          { text: '09. Funções do Sistema & Intrínsecos', link: '/guide/09-system-functions' },
          { text: '10. Generics e Módulos (import/FFI)', link: '/guide/10-generics-and-modules' },
          { text: '11. Interfaces (interface)', link: '/guide/11-interfaces' },
          { text: '12. Estruturas Aninhadas', link: '/guide/12-nested-types' },
          { text: '13. Herança e Polimorfismo', link: '/guide/13-inheritance' },
          { text: '14. Enumerações (enum)', link: '/guide/14-enums' },
          { text: '15. Valores Padrão em Parâmetros', link: '/guide/15-default-parameters' },
          { text: '16. Sobrecarga de Métodos e Funções', link: '/guide/16-overloading' },
          { text: '17. Sobrecarga de Operadores', link: '/guide/17-operator-overloading' }
        ]
      },
      {
        text: 'Estruturas (OOP & Dados)',
        items: [
          { text: 'Visão Geral & Comparativo', link: '/guide/structures/' },
          { text: 'class (Referência Mutável)', link: '/guide/structures/class' },
          { text: 'struct (Valor Mutável)', link: '/guide/structures/struct' },
          { text: 'record (Valor Imutável)', link: '/guide/structures/record' }
        ]
      },
      {
        text: 'Referência & Ferramentas',
        items: [
          { text: 'Gramática, Tipos e Diagnósticos', link: '/spec/grammar-and-types' },
          { text: 'Referência da CLI (sigma)', link: '/tools/cli-reference' }
        ]
      }
    ],

    socialLinks: [
      { icon: 'github', link: 'https://github.com/PedroLucas63/sigma-lang' }
    ],

    footer: {
      message: 'Linguagem Sigma v0.4.0 — Interpretador VM + Compilador Nativo C99',
      copyright: 'MIT License'
    }
  }
})
