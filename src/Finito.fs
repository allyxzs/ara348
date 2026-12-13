// Finito.fs — corpos finitos GF(p^n) = F_p[x]/(f), f irredutível.
//
// O grupo de Galois de GF(p^n)/GF(p) é cíclico de ordem n, gerado
// pelo Frobenius x ↦ x^p. Todo elemento satisfaz a^q = a (q = p^n)
// e o grupo multiplicativo é cíclico de ordem q-1.
namespace Ara348

/// Elemento de GF(p^n): coeficientes mod p (ordem crescente).
type Finito =
    { P: int
      Modulo: int list // polinômio irredutível, grau n, mônico
      Coef: int list } // comprimento n

module Finito =
    let grau (f: Finito) = f.Modulo.Length - 1
    let ordem (f: Finito) = pown f.P (grau f)

    let private normalizar (p: int) (n: int) (cs: int list) : int list =
        [ for i in 0 .. n - 1 ->
              let c = if i < cs.Length then cs.[i] else 0
              ((c % p) + p) % p ]

    let criar (p: int) (modulo: int list) (coef: int list) : Finito =
        { P = p
          Modulo = modulo
          Coef = normalizar p (modulo.Length - 1) coef }

    let zero p modulo = criar p modulo []
    let um p modulo = criar p modulo [ 1 ]
    let geradorX p modulo = criar p modulo [ 0; 1 ] // a classe de x

    let somar (a: Finito) (b: Finito) : Finito =
        criar a.P a.Modulo (List.zip a.Coef b.Coef |> List.map (fun (u, v) -> u + v))

    let multiplicar (a: Finito) (b: Finito) : Finito =
        let p = a.P
        let n = grau a
        let bruto = Array.zeroCreate (2 * n - 1)

        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do
                bruto.[i + j] <- bruto.[i + j] + a.Coef.[i] * b.Coef.[j]

        // redução mod f: x^n = -(f - x^n)
        for k in 2 * n - 2 .. -1 .. n do
            let c = ((bruto.[k] % p) + p) % p

            if c <> 0 then
                for i in 0 .. n - 1 do
                    bruto.[k - n + i] <- bruto.[k - n + i] - c * a.Modulo.[i]

        criar p a.Modulo (bruto.[.. n - 1] |> Array.toList)

    let potencia (a: Finito) (e: int) : Finito =
        let mutable r = um a.P a.Modulo
        let mutable b = a
        let mutable k = e

        while k > 0 do
            if k % 2 = 1 then
                r <- multiplicar r b

            b <- multiplicar b b
            k <- k / 2

        r

    let ehZero (a: Finito) = a.Coef |> List.forall ((=) 0)

    let inverso (a: Finito) : Finito =
        // a^(q-2) pelo pequeno teorema de Fermat para corpos finitos
        potencia a (ordem a - 2)

    /// Frobenius: a ↦ a^p, gerador do grupo de Galois.
    let frobenius (a: Finito) : Finito = potencia a a.P

    let ordemMultiplicativa (a: Finito) : int =
        if ehZero a then
            0
        else
            let q1 = ordem a - 1

            [ 1..q1 ]
            |> List.find (fun k -> q1 % k = 0 && potencia a k = um a.P a.Modulo)

    /// Todos os q elementos do corpo.
    let elementos (p: int) (modulo: int list) : Finito list =
        let n = modulo.Length - 1

        let rec gerar k =
            if k = 0 then
                [ [] ]
            else
                [ for resto in gerar (k - 1) do
                      for c in 0 .. p - 1 -> c :: resto ]

        gerar n |> List.map (criar p modulo)

    /// Elemento primitivo (gerador do grupo multiplicativo cíclico).
    let primitivo (p: int) (modulo: int list) : Finito =
        elementos p modulo
        |> List.find (fun a -> ordemMultiplicativa a = pown p (modulo.Length - 1) - 1)

    let texto (a: Finito) : string =
        let termos =
            a.Coef
            |> List.mapi (fun i c -> (i, c))
            |> List.filter (fun (_, c) -> c <> 0)
            |> List.rev
            |> List.map (fun (i, c) ->
                match i with
                | 0 -> string c
                | 1 -> if c = 1 then "x" else sprintf "%dx" c
                | _ -> if c = 1 then sprintf "x^%d" i else sprintf "%dx^%d" c i)

        match termos with
        | [] -> "0"
        | ts -> String.concat " + " ts

    /// Texto de um polinômio mod p qualquer (ex.: o módulo irredutível).
    let textoPolinomio (coef: int list) : string =
        texto
            { P = 2
              Modulo = List.replicate (coef.Length + 1) 0
              Coef = coef }

    /// Polinômios irredutíveis conhecidos para os exemplos do agente.
    /// Devolve None fora da tabela.
    let moduloConhecido (p: int) (n: int) : int list option =
        match (p, n) with
        | (2, 1) -> Some [ 0; 1 ] // GF(2)
        | (2, 2) -> Some [ 1; 1; 1 ] // x^2 + x + 1
        | (2, 3) -> Some [ 1; 1; 0; 1 ] // x^3 + x + 1
        | (2, 4) -> Some [ 1; 1; 0; 0; 1 ] // x^4 + x + 1
        | (3, 2) -> Some [ 1; 0; 1 ] // x^2 + 1 (irredutível mod 3)
        | (5, 2) -> Some [ 2; 0; 1 ] // x^2 + 2 (irredutível mod 5)
        | _ -> None

    let primo (n: int) : bool =
        n >= 2 && [ 2 .. int (sqrt (float n)) ] |> List.forall (fun d -> n % d <> 0)
