# ARA 334 — Lógica Matemática

![ARA 334](assets/logo.svg)

> **“A verdade, passo a passo.”**

Agente de **lógica matemática** em **OCaml**, por [allyxzs](https://github.com/allyxzs).
Lógica proposicional (tabela-verdade, CNF, DPLL), lógica de primeira ordem
(unificação de Robinson, resolução) e verificação de provas em dedução
natural — tudo em OCaml puro, sem nenhuma dependência externa.

![Demo](assets/demo.gif)

![Print](assets/print.png)

## O que é lógica matemática?

A lógica estuda o que torna um argumento **válido**: não importa se as
premissas são verdadeiras no mundo real, e sim se a conclusão *tem* que ser
verdadeira sempre que as premissas forem. Este agente trabalha com três
níveis dessa ideia:

1. **Lógica proposicional** — frases inteiras viram letras (`p`, `q`) ligadas
   por conectivos: `¬` (não), `∧` (e), `∨` (ou), `→` (implica), `↔` (se e
   somente se). Uma fórmula é **tautologia** quando é verdadeira em todas as
   linhas da tabela-verdade, **contradição** quando é falsa em todas, e
   **contingente** no resto.
2. **Lógica de primeira ordem** — dentro das frases há objetos, funções e
   quantificadores (`∀` para todo, `∃` existe). **Unificação** descobre que
   valores tornam dois termos iguais; **resolução** prova teoremas
   refutando a negação do objetivo.
3. **Dedução natural** — provas passo a passo, com regras de introdução e
   eliminação para cada conectivo. O agente verifica se cada passo segue as
   regras e aponta o primeiro passo inválido.

## Instalação

Pré-requisitos: **OCaml 4.14** (só a distribuição padrão) e **Python 3 com
PIL** (só para regenerar os GIFs).

```bash
sudo apt install ocaml
git clone https://github.com/allyxzs/ara334.git
cd ara334
make build
```

## Uso

```bash
./bin/ara334 --version
./bin/ara334 demo
```

### CLI

| Comando | O que faz |
| --- | --- |
| `demo` | Demonstração completa (a saída abaixo) |
| `--version` | Mostra a versão |
| `tabela <fórmula>` | Tabela-verdade e classificação |
| `sat <fórmula>` | Decide SAT/UNSAT por DPLL |
| `cnf <fórmula>` | Forma normal conjuntiva |
| `unificar <t1> <t2>` | Unificação de Robinson |
| `provar <arquivo>` | Verifica uma prova em dedução natural |
| `serve [--port 3340]` | Sobe o servidor web local |

Conectivos (ASCII ou unicode): `~` ou `¬`, `&` ou `∧`, `|` ou `∨`,
`->` ou `→`, `<->` ou `↔`. Precedência: `¬` > `∧` > `∨` > `→` > `↔`.

Nos termos de primeira ordem: **variáveis** são letras de `t` a `z` (com
dígitos opcionais: `x`, `y`, `x1`); **constantes** são qualquer outro
identificador sem parênteses (`a`, `b`, `Joao`); **funções** são
identificadores seguidos de parênteses (`f(x)`, `g(a, b)`).

### Demonstração

```bash
$ ./bin/ara334 demo
```

```text
ARA 334 — Lógica Matemática
A verdade, passo a passo.

== Tabela-verdade: p -> q ==
p | q | p -> q
V | V | V
V | F | F
F | V | V
F | F | V

== Tautologias ==
p → p: tautologia
¬(p ∧ ¬p): tautologia
p → q ↔ ¬q → ¬p: tautologia
(p → q) ∧ p → q: tautologia

== DPLL ==
(p ∨ q) ∧ (¬p ∨ q) ∧ ¬q: UNSAT
(p ∨ q) ∧ ¬p: SAT — modelo: p = F, q = V

== Forma normal conjuntiva ==
p → q  ≡  (¬p ∨ q)
CNF de (p → q) ∧ (q → r): (¬p ∨ q) ∧ (¬q ∨ r)

== Unificação ==
f(x, g(y)) ~ f(a, g(b)): {x ↦ a, y ↦ b}

== Resolução ==
{P(a), ¬P(x) ∨ Q(x), ¬Q(a)}: refutação encontrada (7 cláusulas geradas)

== Dedução natural ==
Prova de p → p: válida (2 passos)
```

### Exemplos passo a passo

**1. A implicação só é falsa num caso.** `p → q` é falsa só quando `p` é
verdadeira e `q` é falsa — é a única linha `F` da tabela acima. Por isso
“se chove, então a rua molha” não diz nada sobre dias sem chuva.

```bash
$ ./bin/ara334 tabela "p -> q"
p | q | p → q
V | V | V
V | F | F
F | V | V
F | F | V
p → q: contingente (satisfatível)
```

**2. DPLL prova que um conjunto de cláusulas é impossível.** Em
`(p ∨ q) ∧ (¬p ∨ q) ∧ ¬q`, a terceira cláusula força `q` falso; a segunda
vira `¬p`; a primeira vira `p` — contradição. O DPLL descobre isso por
propagação de unidade, sem testar as 4 valorações.

```bash
$ ./bin/ara334 sat "(p | q) & (~p | q) & ~q"
(p ∨ q) ∧ (¬p ∨ q) ∧ ¬q: UNSAT
```

**3. Unificação encontra o casamento de padrões.** `f(x, g(y))` e
`f(a, g(b))` só combinam se `x` for `a` e `y` for `b` — o **MGU**
(unificador mais geral). Já `x` com `f(x)` não unifica: o *occurs-check*
impede uma variável de valer um termo que a contém.

```bash
$ ./bin/ara334 unificar "f(x, g(y))" "f(a, g(b))"
f(x, g(y)) ~ f(a, g(b)): {x ↦ a, y ↦ b}
```

**4. Dedução natural, passo a passo.** Uma prova é um texto: a primeira
linha diz o alvo, as demais numeram fórmulas com a regra usada e as linhas
referenciadas. Hipóteses abrem subprovas; `→I` descarrega a hipótese.

```text
alvo: p -> p
1. p [hip]
2. p -> p [->I, 1, 1]
```

```bash
$ ./bin/ara334 provar prova.txt
Prova de p → p: válida (2 passos)
```

Um passo errado é detectado na hora — por exemplo, concluir `p -> q`
a partir da hipótese `p` falha no passo 2, porque `→I` exigiria derivar
`q`, não `p`.

## API web

```bash
./bin/ara334 serve            # http://127.0.0.1:3340
./bin/ara334 serve --port 3340
```

| Rota | Exemplo |
| --- | --- |
| `GET /` | Página inicial |
| `GET /api/tabela?formula=...` | Tabela-verdade e classificação |
| `GET /api/sat?formula=...` | DPLL: SAT/UNSAT e modelo |
| `GET /api/cnf?formula=...` | Forma normal conjuntiva |
| `GET /api/unificar?t1=...&t2=...` | Unificação de Robinson |
| `GET /api/arvore.svg?formula=...` | Árvore sintática em SVG |

```bash
$ curl -s "http://127.0.0.1:3340/api/sat?formula=p%20%7C%20q"
{"formula":"p ∨ q","resultado":"SAT","modelo":{"p":true}}

$ curl -s "http://127.0.0.1:3340/api/unificar?t1=f(x,g(y))&t2=f(a,g(b))"
{"t1":"f(x, g(y))","t2":"f(a, g(b))","unifica":true,"substituicao":{"x":"a","y":"b"}}
```

Contrato de erros: `400` sem parâmetro ou com parâmetro inválido, `404` rota
desconhecida, `405` método diferente de GET.

### Árvore sintática

A rota `/api/arvore.svg` desenha a árvore da fórmula — por exemplo, a
contrapositiva `(p → q) → (¬q → ¬p)`:

![Árvore sintática](assets/arvore.svg)

## A matemática, passo a passo

### Tabela-verdade

Com `n` variáveis há `2ⁿ` linhas. Cada linha é uma valoração; a fórmula é
avaliada recursivamente: `¬A` inverte, `A ∧ B` exige os dois, `A ∨ B`
exige um, `A → B` é `¬A ∨ B`, `A ↔ B` exige valores iguais.

### NNF e CNF

A **forma normal negativa (NNF)** empurra as negações para dentro com De
Morgan (`¬(A ∧ B) ≡ ¬A ∨ ¬B`) e elimina implicações (`A → B ≡ ¬A ∨ B`).
A **forma normal conjuntiva (CNF)** distribui `∨` sobre `∧` até a fórmula
virar uma conjunção de cláusulas — o formato que o DPLL e a resolução
entendem.

### DPLL

O algoritmo de Davis–Putnam–Logemann–Loveland decide SAT sem enumerar
todas as valorações: repete **propagação de unidade** (cláusula com um só
literal força o seu valor) e **eliminação de literais puros** (literal que
só aparece com um sinal), e só ramifica quando não há mais nada forçado.
Se uma cláusula fica vazia, aquele ramo é UNSAT; se todas as cláusulas
somem, o modelo acumulado é testemunha de SAT.

### Unificação de Robinson

Dadas duas expressões, o algoritmo procura a substituição mais geral que
as torna idênticas: percorre os termos emparelhados, liga cada variável
ao termo correspondente e verifica o *occurs-check* (uma variável não pode
valer um termo que a contém, senão o termo seria infinito). Se dois
símbolos de função diferem, ou as aridades diferem, a unificação falha.

### Resolução

Para provar um objetivo, nega-se o objetivo e tenta-se derivar a cláusula
vazia: dois literais complementares (`P(...)` e `¬P(...)`) unificáveis
geram um **resolvente** sem eles. Com fatoração (unificar literais iguais
dentro de uma cláusula) e saturação, a cláusula vazia aparece se e só se o
conjunto inicial é insatisfatível — é a refutação do exemplo da demo.

### Dedução natural

Cada conectivo tem regras de **introdução** (como provar) e **eliminação**
(como usar): `∧I` junta duas provas, `∧E` extrai um lado, `→I` descarrega
uma hipótese, `→E` é o modus ponens, `¬I` prova a negação derivando o
absurdo, `RAA` prova `A` supondo `¬A` e chegando ao absurdo. O verificador
acompanha o escopo das hipóteses: uma linha só pode ser usada enquanto a
sua subprova estiver aberta, e a prova só vale quando todas as hipóteses
foram descarregadas e a última linha é o alvo.

## Testes

```bash
make test
```

112 testes próprios (sem framework externo): parser e precedência,
tabelas-verdade das tautologias clássicas, DPLL (SAT e UNSAT), CNF,
unificação (incluindo o occurs-check), resolução proposicional e de
primeira ordem, verificação de dedução natural (provas válidas e inválidas
detectadas), despachante web sem socket, bloco de demo do README igual à
saída real e SVG igual ao gerado pelo código.

## Estrutura

```text
ara334/
├── README.md
├── LICENSE
├── CHANGELOG.md
├── Makefile
├── .gitignore
├── .github/workflows/ci.yml
├── bin/ara334                  # lançador (compila se necessário)
├── src/
│   ├── main.ml                  # CLI
│   └── ara334/
│       ├── json.ml              # codificador JSON mínimo
│       ├── proposicional.ml     # parser, tabela, NNF, CNF, DPLL, SVG
│       ├── primeira_ordem.ml    # termos, unificação, resolução
│       ├── deducao.ml           # verificação de dedução natural
│       ├── demo.ml              # demonstração
│       └── web.ml               # API HTTP (Unix, só 127.0.0.1)
├── tests/test_ara334.ml
├── tools/
│   ├── make_gifs.py             # gera demo.gif e print.png (PIL)
│   └── gerar_svg.ml             # gera assets/arvore.svg
└── assets/
    ├── logo.svg
    ├── arvore.svg
    ├── demo.gif
    └── print.png
```

## Licença

MIT — veja [LICENSE](LICENSE).
