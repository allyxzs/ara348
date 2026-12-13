// Svg.fs — grafico.svg gerado à mão, determinístico byte a byte.
//
// O reticulado de subcorpos de Q(√2,√3): o teorema fundamental da
// teoria de Galois desenhado — V4 no topo, três subcorpos
// quadráticos no meio, Q embaixo.
namespace Ara348

module Svg =
    let private caixa (x: int) (y: int) (rotulo: string) (cor: string) : string list =
        [ sprintf
              "  <rect x=\"%d\" y=\"%d\" width=\"190\" height=\"44\" rx=\"10\" fill=\"#161b22\" stroke=\"%s\" stroke-width=\"2\"/>"
              (x - 95)
              (y - 22)
              cor
          sprintf
              "  <text x=\"%d\" y=\"%d\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"17\" text-anchor=\"middle\">%s</text>"
              x
              (y + 6)
              rotulo ]

    let private linha (x1: int) (y1: int) (x2: int) (y2: int) : string =
        sprintf
            "  <line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#30363d\" stroke-width=\"2\"/>"
            x1
            y1
            x2
            y2

    let gerarGraficoSvg () : string =
        let linhas =
            [ "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"760\" height=\"400\" viewBox=\"0 0 760 400\">"
              "  <rect width=\"760\" height=\"400\" fill=\"#0d1117\"/>"
              "  <text x=\"380\" y=\"38\" fill=\"#e6edf3\" font-family=\"monospace\" font-size=\"22\" font-weight=\"bold\" text-anchor=\"middle\">As raízes, em simetria</text>"
              "  <text x=\"380\" y=\"62\" fill=\"#8b949e\" font-family=\"monospace\" font-size=\"14\" text-anchor=\"middle\">subcorpos de Q(√2,√3) — grupo de Galois V4</text>"
              // arestas topo -> meio, meio -> base
              linha 380 108 150 168
              linha 380 108 380 168
              linha 380 108 610 168
              linha 150 212 380 278
              linha 380 212 380 278
              linha 610 212 380 278 ]
            @ caixa 380 86 "Q(√2, √3)" "#3fb950"
            @ caixa 150 190 "Q(√2)" "#58a6ff"
            @ caixa 380 190 "Q(√3)" "#58a6ff"
            @ caixa 610 190 "Q(√6)" "#58a6ff"
            @ caixa 380 300 "Q" "#d29922"
            @ [ "  <text x=\"380\" y=\"356\" fill=\"#8b949e\" font-family=\"monospace\" font-size=\"13\" text-anchor=\"middle\">grau 4 · três subcorpos quadráticos · V4 = Z/2 × Z/2</text>"
                "  <text x=\"380\" y=\"382\" fill=\"#8b949e\" font-family=\"monospace\" font-size=\"13\" text-anchor=\"middle\">ARA 348 — Teoria de Galois em F#</text>"
                "</svg>" ]

        String.concat "\n" linhas + "\n"
