// Galois.fs — grupos de Galois de polinômios concretos, teorema
// fundamental (subgrupos ↔ subcorpos), resolubilidade por radicais
// e construções com régua e compasso.
namespace Ara348

type CasoGalois =
    { Nome: string
      Polinomio: string
      Grupo: string
      Ordem: int
      CorpoDecomposicao: string
      Grau: int
      Soluvel: bool
      Nota: string }

module Galois =
    let casos: CasoGalois list =
        [ { Nome = "x2-2"
            Polinomio = "x^2 - 2"
            Grupo = "Z/2"
            Ordem = 2
            CorpoDecomposicao = "Q(√2)"
            Grau = 2
            Soluvel = true
            Nota = "irredutível por Eisenstein (p=2); o automorfismo é a conjugação √2 ↦ -√2" }
          { Nome = "x3-2"
            Polinomio = "x^3 - 2"
            Grupo = "S3"
            Ordem = 6
            CorpoDecomposicao = "Q(∛2, ω), ω = e^(2πi/3)"
            Grau = 6
            Soluvel = true
            Nota = "irredutível por Eisenstein (p=2); discriminante -108 não é quadrado, logo o grupo é S3 inteiro" }
          { Nome = "x3-3x+1"
            Polinomio = "x^3 - 3x + 1"
            Grupo = "Z/3"
            Ordem = 3
            CorpoDecomposicao = "Q(2cos(2π/9))"
            Grau = 3
            Soluvel = true
            Nota = "discriminante 81 = 9² é quadrado e a cúbica é irredutível, logo o grupo é A3 ≅ Z/3" }
          { Nome = "x4-2"
            Polinomio = "x^4 - 2"
            Grupo = "D4"
            Ordem = 8
            CorpoDecomposicao = "Q(∜2, i)"
            Grau = 8
            Soluvel = true
            Nota = "grupo diedral de ordem 8: as simetrias do quadrado das quatro raízes" }
          { Nome = "x4+1"
            Polinomio = "x^4 + 1"
            Grupo = "V4 (Klein)"
            Ordem = 4
            CorpoDecomposicao = "Q(ζ8) = Q(i, √2)"
            Grau = 4
            Soluvel = true
            Nota = "Φ8(x); grupo (Z/8)× ≅ Z/2 × Z/2, todo elemento tem ordem 2" }
          { Nome = "phi5"
            Polinomio = "x^4 + x^3 + x^2 + x + 1"
            Grupo = "Z/4"
            Ordem = 4
            CorpoDecomposicao = "Q(ζ5)"
            Grau = 4
            Soluvel = true
            Nota = "Φ5(x); grupo (Z/5)× ≅ Z/4, gerado por ζ5 ↦ ζ5²" } ]

    let buscar (nome: string) : CasoGalois option =
        casos |> List.tryFind (fun c -> c.Nome = nome)

    /// Correspondência de Galois para x^3 - 2 (grupo S3):
    /// (subgrupo, ordem, subcorpo fixo).
    let correspondenciaX3Menos2: (string * int * string) list =
        [ ("{e}", 1, "Q(∛2, ω) — corpo todo")
          ("⟨(12)⟩", 2, "Q(∛2)")
          ("⟨(13)⟩", 2, "Q(ω∛2)")
          ("⟨(23)⟩", 2, "Q(ω²∛2)")
          ("A3 = ⟨(123)⟩", 3, "Q(ω) = Q(√-3)")
          ("S3", 6, "Q") ]

    /// Correspondência para Q(√2,√3) (grupo V4).
    let correspondenciaBiquadratica: (string * int * string) list =
        [ ("{e}", 1, "Q(√2, √3) — corpo todo")
          ("⟨σ: √2↦-√2⟩", 2, "Q(√3)")
          ("⟨τ: √3↦-√3⟩", 2, "Q(√2)")
          ("⟨στ⟩", 2, "Q(√6)")
          ("V4", 4, "Q") ]

    /// φ de Euler (para corpos ciclotômicos: [Q(ζn):Q] = φ(n)).
    let phi (n: int) : int =
        let mdc a b =
            let rec aux a b = if b = 0 then a else aux b (a % b)
            aux a b

        [ 1..n ] |> List.filter (fun k -> mdc k n = 1) |> List.length

    /// Unidades (Z/n)×: o grupo de Galois de Q(ζn)/Q.
    let unidadesMod (n: int) : int list =
        let mdc a b =
            let rec aux a b = if b = 0 then a else aux b (a % b)
            aux a b

        [ 1 .. n - 1 ] |> List.filter (fun k -> mdc k n = 1)

    /// n é primo de Fermat? (3, 5, 17, 257, 65537)
    let primoDeFermat (n: int) : bool =
        Finito.primo n
        && n <= 65537
        && [ 0..4 ] |> List.exists (fun k -> n = pown 2 (pown 2 k) + 1)

    /// Polígono regular de n lados construível com régua e compasso?
    /// (Gauss–Wantzel: n = 2^a · produto de primos de Fermat distintos.)
    let construivel (n: int) : bool =
        if n < 3 then
            false
        else
            let mutable m = n

            while m % 2 = 0 do
                m <- m / 2

            // parte ímpar: produto de primos de Fermat distintos
            let fatores =
                [ 3..m ]
                |> List.filter (fun d -> m % d = 0 && Finito.primo d)

            let produto = fatores |> List.fold (*) 1
            produto = m && fatores |> List.forall primoDeFermat
