// Demo.fs — demonstração determinística do ARA 348.
namespace Ara348

module Demo =
    let texto () : string =
        let u = Quadratica.criar 2 (Racional.DeInt 1) Racional.Um // 1 + √2
        let gf8mod = Finito.moduloConhecido 2 3 |> Option.get
        let x = Finito.geradorX 2 gf8mod
        let prim = Finito.primitivo 2 gf8mod
        let bi = Biquadratica.somar Biquadratica.raiz2 Biquadratica.raiz3
        let disc1 = Polinomio.discriminanteCubica Racional.Zero (Racional.DeInt -2)
        let disc2 = Polinomio.discriminanteCubica (Racional.DeInt -3) Racional.Um

        let linhas =
            [ "ARA 348 — Teoria de Galois em F#"
              "\"As raízes, em simetria.\""
              ""
              "== Extensões quadráticas =="
              sprintf
                  "  Q(√2): (1 + √2)² = %s, norma = %s, traço = %s"
                  (Quadratica.texto (Quadratica.multiplicar u u))
                  (string (Quadratica.norma u))
                  (string (Quadratica.traco u))
              sprintf
                  "  conjugação é o automorfismo não trivial: grupo Z/2, (1 + √2)(1 - √2) = %s"
                  (string (Quadratica.norma u))
              sprintf
                  "  Q(√2,√3): (√2 + √3)² = %s, norma = %s, grupo V4"
                  (Biquadratica.texto (Biquadratica.multiplicar bi bi))
                  (string (Biquadratica.norma bi))
              ""
              "== Irredutibilidade =="
              "  x^3 - 2: Eisenstein (p=2) sim e irredutível mod 7; Φ5(x) irredutível mod 2"
              sprintf
                  "  discriminante de x^3 - 2: %s (não quadrado → grupo S3); de x^3 - 3x + 1: %s = 9² (→ Z/3)"
                  (string disc1)
                  (string disc2)
              ""
              "== Grupos de Galois =="
              "  x^2 - 2 → Z/2 · x^3 - 2 → S3 (ordem 6) · x^4 - 2 → D4 (ordem 8)"
              "  x^4 + 1 → V4 · Φ5 → (Z/5)× ≅ Z/4 · x^3 - 3x + 1 → Z/3"
              "  subcorpos de x^3 - 2: Q, Q(√-3), Q(∛2), Q(ω∛2), Q(ω²∛2), Q(∛2, ω)"
              ""
              "== Corpos finitos =="
              sprintf
                  "  GF(8) = F2[x]/(x^3 + x + 1): x^3 = %s, x^7 = %s, primitivo %s (ordem 7)"
                  (Finito.texto (Finito.potencia x 3))
                  (Finito.texto (Finito.potencia x 7))
                  (Finito.texto prim)
              "  Frobenius a ↦ a² gera Gal(GF(8)/F2) ≅ Z/3; todo a satisfaz a^8 = a"
              ""
              "== Radicais e construções =="
              "  S3 e S4 são solúveis; S5 não (A5 simples) → a quíntica geral não se resolve por radicais"
              "  duplicar o cubo e trissectar 60°: grau 3, impossível; heptadecágono (17): φ(17) = 16 = 2^4, possível" ]

        String.concat "\n" linhas + "\n"
