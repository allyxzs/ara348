// Quadratica.fs — extensões quadráticas Q(√d) e biquadrática
// Q(√2,√3), com aritmética exata e automorfismos de Galois.
namespace Ara348

/// Elemento a + b√d de Q(√d) (d fixo por contexto de uso).
[<Struct>]
type Quadratico =
    { A: Racional
      B: Racional
      D: int }

module Quadratica =
    let criar d a b : Quadratico = { A = a; B = b; D = d }
    let deRacional d a = criar d a Racional.Zero
    let raiz d = criar d Racional.Zero Racional.Um

    let somar (u: Quadratico) (v: Quadratico) : Quadratico =
        criar u.D (u.A + v.A) (u.B + v.B)

    let multiplicar (u: Quadratico) (v: Quadratico) : Quadratico =
        criar
            u.D
            (u.A * v.A + Racional.DeInt u.D * u.B * v.B)
            (u.A * v.B + u.B * v.A)

    let conjugado (u: Quadratico) : Quadratico = criar u.D u.A (-u.B)

    /// Norma N(a+b√d) = a² - d·b² (em Q).
    let norma (u: Quadratico) : Racional =
        u.A * u.A - Racional.DeInt u.D * u.B * u.B

    /// Traço Tr(a+b√d) = 2a.
    let traco (u: Quadratico) : Racional = Racional.DeInt 2 * u.A

    let inverso (u: Quadratico) : Quadratico =
        let n = norma u
        criar u.D (u.A / n) (-u.B / n)

    let dividir u v = multiplicar u (inverso v)

    let potencia (u: Quadratico) (n: int) : Quadratico =
        let mutable r = deRacional u.D Racional.Um
        let mutable b = if n < 0 then inverso u else u
        let mutable e = abs n

        while e > 0 do
            if e % 2 = 1 then
                r <- multiplicar r b

            b <- multiplicar b b
            e <- e / 2

        r

    let texto (u: Quadratico) : string =
        if u.B.EhZero then
            string u.A
        elif u.A.EhZero then
            sprintf "%s√%d" (string u.B) u.D
        elif u.B.Num < 0I then
            sprintf "%s - %s√%d" (string u.A) (string { u.B with Num = -u.B.Num }) u.D
        else
            sprintf "%s + %s√%d" (string u.A) (string u.B) u.D

    /// d é livre de quadrados e não é quadrado perfeito?
    let dValido (d: int) : bool =
        d > 1
        && [ 2..d ]
           |> List.forall (fun k -> d % (k * k) <> 0)

/// Elemento a + b√2 + c√3 + d√6 de Q(√2,√3) (grau 4, grupo V4).
[<Struct>]
type Biquadratico =
    { A: Racional
      B: Racional
      C: Racional
      D: Racional }

module Biquadratica =
    let criar a b c d : Biquadratico = { A = a; B = b; C = c; D = d }
    let deRacional a = criar a Racional.Zero Racional.Zero Racional.Zero
    let raiz2 = criar Racional.Zero Racional.Um Racional.Zero Racional.Zero
    let raiz3 = criar Racional.Zero Racional.Zero Racional.Um Racional.Zero
    let raiz6 = criar Racional.Zero Racional.Zero Racional.Zero Racional.Um

    let somar (u: Biquadratico) (v: Biquadratico) : Biquadratico =
        criar (u.A + v.A) (u.B + v.B) (u.C + v.C) (u.D + v.D)

    let multiplicar (u: Biquadratico) (v: Biquadratico) : Biquadratico =
        // √2·√2=2, √3·√3=3, √6·√6=6, √2·√3=√6, √2·√6=2√3, √3·√6=3√2
        let dois = Racional.DeInt 2
        let tres = Racional.DeInt 3
        let seis = Racional.DeInt 6

        criar
            (u.A * v.A + dois * u.B * v.B + tres * u.C * v.C + seis * u.D * v.D)
            (u.A * v.B + u.B * v.A + tres * (u.C * v.D + u.D * v.C))
            (u.A * v.C + u.C * v.A + dois * (u.B * v.D + u.D * v.B))
            (u.A * v.D + u.D * v.A + u.B * v.C + u.C * v.B)

    /// Automorfismo σ_{s,t}: √2 ↦ s√2, √3 ↦ t√3 (s,t ∈ {+1,-1}).
    /// Os quatro formam o grupo de Klein V4 ≅ Z/2 × Z/2.
    let automorfismo (s: int) (t: int) (u: Biquadratico) : Biquadratico =
        criar
            u.A
            (Racional.DeInt s * u.B)
            (Racional.DeInt t * u.C)
            (Racional.DeInt (s * t) * u.D)

    /// Norma: produto dos quatro conjugados (em Q).
    let norma (u: Biquadratico) : Racional =
        [ (1, 1); (1, -1); (-1, 1); (-1, -1) ]
        |> List.map (fun (s, t) -> automorfismo s t u)
        |> List.reduce multiplicar
        |> fun w -> w.A

    let texto (u: Biquadratico) : string =
        let partes =
            [ (u.A, "")
              (u.B, "√2")
              (u.C, "√3")
              (u.D, "√6") ]
            |> List.filter (fun (c, _) -> not c.EhZero)
            |> List.map (fun (c, s) ->
                if s = "" then string c else sprintf "%s%s" (string c) s)

        match partes with
        | [] -> "0"
        | ps -> String.concat " + " ps |> fun s -> s.Replace("+ -", "- ")
