// Testes.fs — harness próprio do ARA 348 (sem framework externo).
// Rode com `make test`. Sai com 0 se tudo passar, 1 se algo falhar.
// Aritmética exata: nenhum teste usa tolerância numérica.
module Testes

open System
open System.IO
open Ara348

let mutable total = 0
let mutable falhas = 0

let verifica (descricao: string) (condicao: bool) =
    total <- total + 1

    if not condicao then
        falhas <- falhas + 1
        printfn "FALHOU: %s" descricao

[<EntryPoint>]
let main _ =
    // racionais
    verifica "1/2 + 1/3 = 5/6" (Racional.criar 1 2 + Racional.criar 1 3 = Racional.criar 5 6)
    verifica "fração reduz e normaliza sinal" (Racional.criar 6 -8 = Racional.criar -3 4)
    verifica "(2/3)^3 = 8/27" (Racional.potencia (Racional.criar 2 3) 3 = Racional.criar 8 27)
    verifica "81/16 é quadrado em Q" (Racional.ehQuadrado (Racional.criar 81 16))
    verifica "2 não é quadrado em Q" (not (Racional.ehQuadrado (Racional.DeInt 2)))
    verifica "-108 não é quadrado" (not (Racional.ehQuadrado (Racional.DeInt -108)))

    // polinômios sobre Q
    let x3m2 = Polinomio.deInts [ -2; 0; 0; 1 ]
    let x2m2 = Polinomio.deInts [ -2; 0; 1 ]
    verifica "texto de x^3 - 2" (Polinomio.texto x3m2 = "x^3 - 2")
    verifica "derivada de x^3 - 2 é 3x^2" (Polinomio.derivada x3m2 = Polinomio.deInts [ 0; 0; 3 ])

    let (q, r) =
        Polinomio.dividir (Polinomio.deInts [ -1; 0; 0; 1 ]) (Polinomio.deInts [ -1; 1 ])

    verifica "(x^3-1)/(x-1) = x^2+x+1, resto 0" (q = Polinomio.deInts [ 1; 1; 1 ] && r.IsEmpty)

    verifica "mdc(x^2-1, x^2-2x+1) = x-1" (Polinomio.mdc (Polinomio.deInts [ -1; 0; 1 ]) (Polinomio.deInts [ 1; -2; 1 ]) = Polinomio.deInts [ -1; 1 ])

    verifica "mdc(x^3-2, derivada) = 1 (raízes distintas)" (Polinomio.mdc x3m2 (Polinomio.derivada x3m2) = Polinomio.um)
    verifica "avaliar x^2-2 em 3/2 = 1/4" (Polinomio.avaliar x2m2 (Racional.criar 3 2) = Racional.criar 1 4)
    verifica "Eisenstein p=2: x^3-2" (Polinomio.eisenstein 2 x3m2)
    verifica "Eisenstein p=2: x^4-2" (Polinomio.eisenstein 2 (Polinomio.deInts [ -2; 0; 0; 0; 1 ]))
    verifica "Eisenstein falha: x^2-4 (4 divisível por 4)" (not (Polinomio.eisenstein 2 (Polinomio.deInts [ -4; 0; 1 ])))
    verifica "x^3-2 irredutível mod 7" (Polinomio.irredutivelModP 7 x3m2)
    verifica "Φ5 irredutível mod 2" (Polinomio.irredutivelModP 2 (Polinomio.deInts [ 1; 1; 1; 1; 1 ]))
    verifica "x^4+1 redutível mod 3" (not (Polinomio.irredutivelModP 3 (Polinomio.deInts [ 1; 0; 0; 0; 1 ])))
    verifica "x^2-2 redutível mod 7 (3²=2)" (not (Polinomio.irredutivelModP 7 x2m2))
    verifica "raízes racionais de x^2-3x+2: 1 e 2" (Polinomio.raizesRacionais (Polinomio.deInts [ 2; -3; 1 ]) |> List.sort = [ Racional.Um; Racional.DeInt 2 ])
    verifica "x^3-2 sem raiz racional" (Polinomio.raizesRacionais x3m2).IsEmpty
    verifica "discriminante x^3-2 = -108" (Polinomio.discriminanteCubica Racional.Zero (Racional.DeInt -2) = Racional.DeInt -108)
    verifica "discriminante x^3-3x+1 = 81" (Polinomio.discriminanteCubica (Racional.DeInt -3) Racional.Um = Racional.DeInt 81)

    // Q(√2)
    let u = Quadratica.criar 2 Racional.Um Racional.Um
    verifica "(1+√2)² = 3 + 2√2" (Quadratica.multiplicar u u = Quadratica.criar 2 (Racional.DeInt 3) (Racional.DeInt 2))
    verifica "norma(1+√2) = -1" (Quadratica.norma u = Racional.DeInt -1)
    verifica "traço(1+√2) = 2" (Quadratica.traco u = Racional.DeInt 2)
    verifica "u · conjugado(u) = norma" (Quadratica.multiplicar u (Quadratica.conjugado u) = Quadratica.deRacional 2 (Quadratica.norma u))
    verifica "inverso de 1+√2 é -1+√2" (Quadratica.inverso u = Quadratica.criar 2 (Racional.DeInt -1) Racional.Um)
    verifica "(√2)^10 = 32" (Quadratica.potencia (Quadratica.raiz 2) 10 = Quadratica.deRacional 2 (Racional.DeInt 32))
    verifica "norma multiplicativa" (Quadratica.norma (Quadratica.multiplicar u u) = Quadratica.norma u * Quadratica.norma u)
    verifica "d=2,3,5,6 válidos; 4,8,12 não" (Quadratica.dValido 2 && Quadratica.dValido 3 && Quadratica.dValido 6 && not (Quadratica.dValido 4) && not (Quadratica.dValido 12))

    // Q(√2,√3), grupo V4
    let bi = Biquadratica.somar Biquadratica.raiz2 Biquadratica.raiz3
    verifica "(√2+√3)² = 5 + 2√6" (Biquadratica.multiplicar bi bi = Biquadratica.criar (Racional.DeInt 5) Racional.Zero Racional.Zero (Racional.DeInt 2))
    verifica "norma(√2+√3) = 1" (Biquadratica.norma bi = Racional.Um)
    verifica "√2·√3 = √6" (Biquadratica.multiplicar Biquadratica.raiz2 Biquadratica.raiz3 = Biquadratica.raiz6)
    verifica "σ(-,+) fixa √3 e nega √2" (Biquadratica.automorfismo -1 1 bi = Biquadratica.somar (Biquadratica.criar Racional.Zero (Racional.DeInt -1) Racional.Zero Racional.Zero) Biquadratica.raiz3)
    verifica "automorfismo preserva multiplicação" (Biquadratica.automorfismo -1 -1 (Biquadratica.multiplicar bi bi) = Biquadratica.multiplicar (Biquadratica.automorfismo -1 -1 bi) (Biquadratica.automorfismo -1 -1 bi))
    verifica "todo automorfismo tem ordem 2 (V4)" ([ (1, -1); (-1, 1); (-1, -1) ] |> List.forall (fun (s, t) -> Biquadratica.automorfismo s t (Biquadratica.automorfismo s t bi) = bi))

    // corpos finitos
    let gf4mod = Finito.moduloConhecido 2 2 |> Option.get
    let gf8mod = Finito.moduloConhecido 2 3 |> Option.get
    let gf9mod = Finito.moduloConhecido 3 2 |> Option.get
    let x8 = Finito.geradorX 2 gf8mod
    verifica "GF(8): x^3 = x + 1" (Finito.potencia x8 3 = Finito.criar 2 gf8mod [ 1; 1 ])
    verifica "GF(8): x^7 = 1" (Finito.potencia x8 7 = Finito.um 2 gf8mod)
    verifica "GF(8): todo a satisfaz a^8 = a" (Finito.elementos 2 gf8mod |> List.forall (fun a -> Finito.potencia a 8 = a))
    verifica "GF(8): Frobenius é homomorfismo" (Finito.elementos 2 gf8mod |> List.forall (fun a -> Finito.frobenius (Finito.multiplicar a x8) = Finito.multiplicar (Finito.frobenius a) (Finito.frobenius x8)))
    verifica "GF(8): Frobenius^3 = identidade" (Finito.elementos 2 gf8mod |> List.forall (fun a -> a |> Finito.frobenius |> Finito.frobenius |> Finito.frobenius = a))
    verifica "GF(8): primitivo tem ordem 7" (Finito.ordemMultiplicativa (Finito.primitivo 2 gf8mod) = 7)
    verifica "GF(4): x^2 = x + 1 e x^3 = 1" (Finito.potencia (Finito.geradorX 2 gf4mod) 3 = Finito.um 2 gf4mod)
    verifica "GF(9): todo a satisfaz a^9 = a" (Finito.elementos 3 gf9mod |> List.forall (fun a -> Finito.potencia a 9 = a))
    verifica "GF(9): primitivo tem ordem 8" (Finito.ordemMultiplicativa (Finito.primitivo 3 gf9mod) = 8)
    verifica "GF(16): primitivo tem ordem 15" (Finito.ordemMultiplicativa (Finito.primitivo 2 (Finito.moduloConhecido 2 4 |> Option.get)) = 15)
    verifica "inverso em GF(8): x · x^-1 = 1" (Finito.multiplicar x8 (Finito.inverso x8) = Finito.um 2 gf8mod)
    verifica "texto do módulo GF(8)" (Finito.textoPolinomio gf8mod = "x^3 + x + 1")

    // grupos de Galois (catálogo)
    verifica "x3-2 → S3 ordem 6" ((Galois.buscar "x3-2").Value.Grupo = "S3" && (Galois.buscar "x3-2").Value.Ordem = 6)
    verifica "x4+1 → V4" ((Galois.buscar "x4+1").Value.Ordem = 4)
    verifica "phi5 → Z/4" ((Galois.buscar "phi5").Value.Grupo = "Z/4")
    verifica "correspondência x3-2: 6 subgrupos" (Galois.correspondenciaX3Menos2.Length = 6)
    verifica "correspondência V4: 5 subgrupos" (Galois.correspondenciaBiquadratica.Length = 5)
    verifica "φ(5)=4, φ(8)=4, φ(17)=16, φ(9)=6" (Galois.phi 5 = 4 && Galois.phi 8 = 4 && Galois.phi 17 = 16 && Galois.phi 9 = 6)
    verifica "(Z/5)× = {1,2,3,4}" (Galois.unidadesMod 5 = [ 1; 2; 3; 4 ])
    verifica "(Z/8)× = {1,3,5,7} (V4)" (Galois.unidadesMod 8 = [ 1; 3; 5; 7 ])
    verifica "17 é primo de Fermat; 7 não" (Galois.primoDeFermat 17 && not (Galois.primoDeFermat 7))
    verifica "construíveis: 3,4,5,6,8,15,17" ([ 3; 4; 5; 6; 8; 15; 17 ] |> List.forall Galois.construivel)
    verifica "não construíveis: 7,9,11,14" ([ 7; 9; 11; 14 ] |> List.forall (fun n -> not (Galois.construivel n)))

    // json / svg / demo
    verifica "JSON objeto" (Json.objeto [ ("n", Json.numero 348) ] = "{\"n\": 348}")
    verifica "JSON escapa aspas" (Json.texto "a\"b" = "\"a\\\"b\"")
    let grafico = Svg.gerarGraficoSvg ()
    verifica "grafico começa com <svg" (grafico.StartsWith "<svg")
    verifica "grafico termina com </svg> e quebra de linha" (grafico.EndsWith "</svg>\n")
    verifica "grafico determinístico" (grafico = Svg.gerarGraficoSvg ())

    let commitado =
        if File.Exists "assets/grafico.svg" then
            File.ReadAllText "assets/grafico.svg"
        else
            ""

    verifica "assets/grafico.svg é byte a byte o gerador" (commitado = grafico)
    let demo = Demo.texto ()
    verifica "demo menciona ARA 348" (demo.Contains "ARA 348")
    verifica "demo menciona S3" (demo.Contains "S3")
    verifica "demo determinístico" (demo = Demo.texto ())

    printfn "%d/%d testes passaram" (total - falhas) total

    if falhas > 0 then
        printfn "%d falha(s)!" falhas
        1
    else
        0
