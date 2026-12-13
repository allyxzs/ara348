<p align="center">
  <img src="assets/logo.svg" alt="Logo do ARA 348" width="180">
</p>

<h1 align="center">ARA 348 — Teoria de Galois em F#</h1>

<p align="center"><em>"As raízes, em simetria."</em></p>

<p align="center">
  <img src="assets/print.png" alt="Terminal executando o demo do ARA 348" width="820">
</p>

<p align="center">
  <img src="assets/demo.gif" alt="Animação do demo do ARA 348" width="820">
</p>

Agente de **teoria de Galois** da família ARA, de **allyxzs**,
escrito em **F#** (.NET 8) com **zero pacotes NuGet externos** — só
FSharp.Core e a biblioteca padrão, com harness de testes próprio e
**aritmética exata** (racionais com `BigInteger`, sem ponto flutuante).

A teoria de Galois estuda as simetrias das raízes de um polinômio:
os automorfismos do corpo de decomposição que fixam Q formam um
**grupo**, e a estrutura desse grupo decide o que é possível —
resolver por radicais, construir com régua e compasso, e quais
subcorpos existem entre Q e o corpo todo.

## O que ele calcula

- **Polinômios sobre Q**: aritmética exata, divisão euclidiana, mdc,
  derivada e critérios de irredutibilidade — **Eisenstein**, redução
  **mod p** e **raízes racionais** — além do discriminante de cúbicas
  (quadrado ⟺ grupo dentro de A3).
- **Extensões quadráticas** Q(√d): conjugado, norma, traço, inverso e
  o automorfismo de Galois (grupo Z/2); **Q(√2,√3)** de grau 4 com
  grupo de Klein **V4** e seus três subcorpos quadráticos.
- **Corpos finitos** GF(p^n): aritmética módulo polinômio irredutível,
  **Frobenius** a ↦ a^p gerando o grupo de Galois cíclico Z/n,
  elemento primitivo e a identidade a^q = a verificada elemento a
  elemento (GF(4), GF(8), GF(9), GF(16), GF(25)).
- **Grupos de Galois concretos**: x²-2 → Z/2, x³-2 → **S3**,
  x³-3x+1 → Z/3, x⁴-2 → D4, x⁴+1 → V4, Φ5 → (Z/5)× ≅ Z/4 — com a
  **correspondência subgrupos ↔ subcorpos** do teorema fundamental.
- **Radicais e construções**: S3/S4 solúveis, S5 não (A5 é simples);
  duplicação do cubo e trissecção impossíveis (grau 3); critério de
  **Gauss–Wantzel** para polígonos construíveis (o heptadecágono de
  Gauss, 17 lados, incluído).

Tudo é **determinístico** e exato: os valores do demo são conferidos
nos testes sem nenhuma tolerância numérica.

<p align="center">
  <img src="assets/grafico.svg" alt="Reticulado de subcorpos de Q(√2,√3)" width="760">
</p>

## Demonstração

```
$ ./bin/ara348 demo
ARA 348 — Teoria de Galois em F#
"As raízes, em simetria."

== Extensões quadráticas ==
  Q(√2): (1 + √2)² = 3 + 2√2, norma = -1, traço = 2
  conjugação é o automorfismo não trivial: grupo Z/2, (1 + √2)(1 - √2) = -1
  Q(√2,√3): (√2 + √3)² = 5 + 2√6, norma = 1, grupo V4

== Irredutibilidade ==
  x^3 - 2: Eisenstein (p=2) sim e irredutível mod 7; Φ5(x) irredutível mod 2
  discriminante de x^3 - 2: -108 (não quadrado → grupo S3); de x^3 - 3x + 1: 81 = 9² (→ Z/3)

== Grupos de Galois ==
  x^2 - 2 → Z/2 · x^3 - 2 → S3 (ordem 6) · x^4 - 2 → D4 (ordem 8)
  x^4 + 1 → V4 · Φ5 → (Z/5)× ≅ Z/4 · x^3 - 3x + 1 → Z/3
  subcorpos de x^3 - 2: Q, Q(√-3), Q(∛2), Q(ω∛2), Q(ω²∛2), Q(∛2, ω)

== Corpos finitos ==
  GF(8) = F2[x]/(x^3 + x + 1): x^3 = x + 1, x^7 = 1, primitivo x (ordem 7)
  Frobenius a ↦ a² gera Gal(GF(8)/F2) ≅ Z/3; todo a satisfaz a^8 = a

== Radicais e construções ==
  S3 e S4 são solúveis; S5 não (A5 simples) → a quíntica geral não se resolve por radicais
  duplicar o cubo e trissectar 60°: grau 3, impossível; heptadecágono (17): φ(17) = 16 = 2^4, possível
```

## Comandos

| Comando | O que faz |
| --- | --- |
| `./bin/ara348 --version` | mostra a versão (`ARA 348 1.0.0`) |
| `./bin/ara348 demo` | demonstração determinística |
| `./bin/ara348 quadratica <d>` | extensão Q(√d): norma, traço, conjugação |
| `./bin/ara348 galois <nome>` | grupo de Galois (`x2-2`, `x3-2`, `x3-3x+1`, `x4-2`, `x4+1`, `phi5`) |
| `./bin/ara348 finito <p> <n>` | corpo finito GF(p^n) e Frobenius |
| `./bin/ara348 ciclotomico <n>` | Q(ζn): grau φ(n) e grupo (Z/n)× |
| `./bin/ara348 construivel <n>` | polígono regular de n lados com régua e compasso? |
| `./bin/ara348 serve [--port 3480]` | interface web em `127.0.0.1:3480` |

Comando inválido mostra a ajuda em português no stderr e sai com 1.

## Interface web

`./bin/ara348 serve` sobe um servidor HTTP próprio (só `127.0.0.1`,
via `TcpListener` da BCL):

- `/` — página inicial com o reticulado de subcorpos;
- `/api/quadratica?d=2` — Q(√d) em JSON (norma, traço, conjugado);
- `/api/galois?nome=x3-2` — grupo, ordem, corpo de decomposição;
- `/api/finito?p=2&n=3` — GF(p^n), módulo irredutível e primitivo;
- `/api/grafico.svg` — o gráfico gerado pelo código.

JSON montado à mão; parâmetros inválidos → 400, rota desconhecida →
404, método diferente de GET → 405.

## Como rodar

Requer o **.NET SDK 8** (https://dotnet.microsoft.com). O lançador usa
a variável `DOTNET`, o `dotnet` do PATH ou `~/dotnet/dotnet`, compila
na primeira execução e desativa a telemetria:

```sh
./bin/ara348 demo
make test        # harness próprio: 69/69 testes
make build       # compila build/ara348.dll
make grafico     # regenera assets/grafico.svg
make clean
```

Se o `dotnet` não estiver no PATH: `make test DOTNET=~/dotnet/dotnet`.

## Estrutura

```
ara348/
├── bin/ara348              lançador (sh): compila na 1ª execução
├── src/
│   ├── ara348.fsproj       projeto F# (.NET 8, zero pacotes externos)
│   ├── Racional.fs         racionais exatos (BigInteger)
│   ├── Polinomio.fs        polinômios sobre Q, Eisenstein, mod p
│   ├── Quadratica.fs       Q(√d) e Q(√2,√3) com grupo V4
│   ├── Finito.fs           GF(p^n), Frobenius, primitivo
│   ├── Galois.fs           grupos concretos, teorema fundamental
│   ├── Json.fs             JSON montado à mão
│   ├── Svg.fs              grafico.svg determinístico
│   ├── Demo.fs             demonstração
│   ├── Cli.fs              comandos
│   ├── Web.fs              servidor HTTP (só 127.0.0.1)
│   └── Program.fs          ponto de entrada
├── tests/
│   ├── testes.fsproj
│   └── Testes.fs           harness próprio (69 verificações)
├── tools/
│   ├── gerar_svg.fsproj
│   ├── GerarSvg.fs         regenera assets/grafico.svg
│   └── make_gifs.py        gera demo.gif/print.png (PIL, 820×460)
├── assets/                 logo.svg, grafico.svg, demo.gif, print.png
├── Makefile
└── .github/workflows/ci.yml
```

## Licença

MIT — veja [LICENSE](LICENSE). De **allyxzs**, família ARA.
