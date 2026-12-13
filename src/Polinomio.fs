// Polinomio.fs — polinômios sobre Q com coeficientes racionais exatos.
//
// Coeficientes em ordem crescente: [c0; c1; ...; cn] = c0 + c1 x + ...
// Inclui divisão euclidiana, mdc, derivada e critérios de
// irredutibilidade: Eisenstein, redução mod p e raízes racionais.
namespace Ara348

open System.Numerics

type Polinomio = Racional list

module Polinomio =
    let aparar (p: Polinomio) : Polinomio =
        p |> List.rev |> List.skipWhile (fun c -> c.EhZero) |> List.rev

    let zero: Polinomio = []
    let um: Polinomio = [ Racional.Um ]
    let x: Polinomio = [ Racional.Zero; Racional.Um ]

    let deInts (cs: int list) : Polinomio =
        cs |> List.map Racional.DeInt |> aparar

    let grau (p: Polinomio) : int = (aparar p).Length - 1

    let coeficiente (p: Polinomio) (i: int) : Racional =
        if i < p.Length then p.[i] else Racional.Zero

    let lider (p: Polinomio) : Racional =
        match aparar p with
        | [] -> Racional.Zero
        | q -> List.last q

    let somar (a: Polinomio) (b: Polinomio) : Polinomio =
        let n = max a.Length b.Length
        [ for i in 0 .. n - 1 -> coeficiente a i + coeficiente b i ] |> aparar

    let negar (p: Polinomio) : Polinomio = p |> List.map (fun c -> -c)

    let subtrair a b = somar a (negar b)

    let escalar (k: Racional) (p: Polinomio) : Polinomio =
        p |> List.map (fun c -> k * c) |> aparar

    let multiplicar (a: Polinomio) (b: Polinomio) : Polinomio =
        if a.IsEmpty || b.IsEmpty then
            []
        else
            let r = Array.create (a.Length + b.Length - 1) Racional.Zero

            for i in 0 .. a.Length - 1 do
                for j in 0 .. b.Length - 1 do
                    r.[i + j] <- r.[i + j] + a.[i] * b.[j]

            r |> Array.toList |> aparar

    /// Divisão euclidiana: devolve (quociente, resto).
    let dividir (a: Polinomio) (b: Polinomio) : Polinomio * Polinomio =
        if b.IsEmpty then
            invalidArg "b" "divisão por polinômio zero"

        let mutable resto = aparar a
        let gb = grau b
        let lb = lider b
        let mutable quociente = Array.create (max 1 (grau a - gb + 1)) Racional.Zero

        while not resto.IsEmpty && grau resto >= gb do
            let k = grau resto - gb
            let c = lider resto / lb
            quociente.[k] <- c
            let termo = [ for i in 0..k -> if i = k then c else Racional.Zero ]
            resto <- subtrair resto (multiplicar termo b)

        (quociente |> Array.toList |> aparar, resto)

    let monico (p: Polinomio) : Polinomio =
        if p.IsEmpty then p else escalar (Racional.Um / lider p) p

    /// Mdc mônico pelo algoritmo de Euclides.
    let rec mdc (a: Polinomio) (b: Polinomio) : Polinomio =
        if b.IsEmpty then monico a else mdc b (snd (dividir a b))

    let derivada (p: Polinomio) : Polinomio =
        p
        |> List.mapi (fun i c -> (i, c))
        |> List.tail
        |> List.map (fun (i, c) -> Racional.DeInt i * c)
        |> aparar

    let avaliar (p: Polinomio) (v: Racional) : Racional =
        p
        |> List.rev
        |> List.fold (fun acc c -> acc * v + c) Racional.Zero

    let texto (p: Polinomio) : string =
        let p = aparar p

        if p.IsEmpty then
            "0"
        else
            let termos =
                [ for i in p.Length - 1 .. -1 .. 0 do
                      let c = p.[i]

                      if not c.EhZero then
                          let sinal = if c.Num < 0I then "-" else "+"
                          let mag = { c with Num = BigInteger.Abs c.Num }

                          let corpo =
                              match i with
                              | 0 -> string mag
                              | 1 ->
                                  if mag = Racional.Um then "x" else sprintf "%sx" (string mag)
                              | _ ->
                                  if mag = Racional.Um then
                                      sprintf "x^%d" i
                                  else
                                      sprintf "%sx^%d" (string mag) i

                          yield (sinal, corpo) ]

            match termos with
            | [] -> "0"
            | (s, c) :: resto ->
                let inicio = if s = "-" then "-" + c else c

                resto
                |> List.fold (fun acc (s, c) -> sprintf "%s %s %s" acc s c) inicio

    // ----- critérios de irredutibilidade (coeficientes inteiros) -----

    let private coeficientesInteiros (p: Polinomio) : BigInteger list option =
        if p |> List.forall (fun c -> c.EhInteiro) then
            Some(p |> List.map (fun c -> c.Num))
        else
            None

    let private primo (n: int) : bool =
        n >= 2 && [ 2 .. int (sqrt (float n)) ] |> List.forall (fun d -> n % d <> 0)

    /// Critério de Eisenstein com o primo p (coeficientes inteiros).
    let eisenstein (p: int) (pol: Polinomio) : bool =
        match coeficientesInteiros pol with
        | None -> false
        | Some cs ->
            let bp = BigInteger p
            let n = cs.Length - 1

            n >= 1
            && primo p
            && cs.[n] % bp <> 0I
            && cs.[.. n - 1] |> List.forall (fun c -> c % bp = 0I)
            && cs.[0] % (bp * bp) <> 0I

    /// Raízes racionais candidatas (teorema da raiz racional), já testadas.
    let raizesRacionais (pol: Polinomio) : Racional list =
        match coeficientesInteiros pol with
        | None -> []
        | Some cs ->
            let divisores (n: BigInteger) =
                let n = int (BigInteger.Abs n)

                if n = 0 then
                    [ 1 ]
                else
                    [ for d in 1..n do
                          if n % d = 0 then
                              yield d
                              yield -d ]

            [ for p in divisores cs.[0] do
                  for q in divisores (List.last cs) do
                      if q > 0 then
                          let r = Racional.Criar(BigInteger p, BigInteger q)

                          if (avaliar pol r).EhZero then
                              yield r ]
            |> List.distinct

    // Polinômios sobre F_p (listas de int mod p), para o critério mod p.
    let private modpAparar (p: int) (cs: int list) : int list =
        cs
        |> List.map (fun c -> ((c % p) + p) % p)
        |> List.rev
        |> List.skipWhile (fun c -> c = 0)
        |> List.rev

    let private modpDividir (p: int) (a: int list) (b: int list) : int list =
        let inv (v: int) =
            [ 1 .. p - 1 ] |> List.find (fun u -> (v * u) % p = 1)

        let mutable resto = modpAparar p a
        let gb = b.Length - 1
        let lbInv = inv (List.last b)

        while resto.Length - 1 >= gb && not resto.IsEmpty do
            let k = resto.Length - 1 - gb
            let c = (List.last resto * lbInv) % p

            let subtraendo =
                [ for i in 0 .. resto.Length - 1 ->
                      if i >= k then (c * b.[i - k]) % p else 0 ]

            resto <-
                List.zip resto subtraendo
                |> List.map (fun (u, v) -> u - v)
                |> modpAparar p

        resto

    /// Irredutível mod p? (grau preservado e nenhum fator de grau
    /// <= grau/2; força bruta, graus pequenos.) Se sim, irredutível
    /// sobre Q.
    let irredutivelModP (p: int) (pol: Polinomio) : bool =
        match coeficientesInteiros pol with
        | None -> false
        | Some cs ->
            let reduzido = cs |> List.map int |> modpAparar p
            let n = grau pol

            if reduzido.Length - 1 <> n || n < 1 then
                false
            elif n = 1 then
                true
            else
                let monicos (g: int) : int list list =
                    let rec gerar k =
                        if k = 0 then
                            [ [] ]
                        else
                            [ for resto in gerar (k - 1) do
                                  for c in 0 .. p - 1 -> c :: resto ]

                    gerar g |> List.map (fun cs -> cs @ [ 1 ])

                [ 1 .. n / 2 ]
                |> List.forall (fun g ->
                    monicos g
                    |> List.forall (fun f -> not (modpDividir p reduzido f).IsEmpty))

    /// Discriminante da cúbica x^3 + p x + q: -(4p^3 + 27q^2).
    let discriminanteCubica (p: Racional) (q: Racional) : Racional =
        -(Racional.DeInt 4 * Racional.potencia p 3
          + Racional.DeInt 27 * Racional.potencia q 2)
