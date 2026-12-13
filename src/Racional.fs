// Racional.fs — aritmética exata de racionais com BigInteger.
namespace Ara348

open System
open System.Numerics

/// Número racional normalizado: denominador positivo, fração reduzida.
[<Struct>]
type Racional =
    { Num: BigInteger
      Den: BigInteger }

    static member Criar(num: BigInteger, den: BigInteger) : Racional =
        if den = BigInteger.Zero then
            invalidArg "den" "denominador zero"

        let sinal = if den < BigInteger.Zero then -1I else 1I
        let n = sinal * num
        let d = BigInteger.Abs den
        let g = BigInteger.GreatestCommonDivisor(BigInteger.Abs n, d)
        let g = if g = BigInteger.Zero then 1I else g
        { Num = n / g; Den = d / g }

    static member DeInt(n: int) : Racional =
        { Num = BigInteger n; Den = 1I }

    static member Zero = Racional.DeInt 0
    static member Um = Racional.DeInt 1

    member r.EhZero = r.Num = BigInteger.Zero
    member r.EhInteiro = r.Den = 1I

    static member (+) (a: Racional, b: Racional) =
        Racional.Criar(a.Num * b.Den + b.Num * a.Den, a.Den * b.Den)

    static member (-) (a: Racional, b: Racional) =
        Racional.Criar(a.Num * b.Den - b.Num * a.Den, a.Den * b.Den)

    static member (*) (a: Racional, b: Racional) =
        Racional.Criar(a.Num * b.Num, a.Den * b.Den)

    static member (/) (a: Racional, b: Racional) =
        Racional.Criar(a.Num * b.Den, a.Den * b.Num)

    static member (~-) (a: Racional) = { a with Num = -a.Num }

    override r.ToString() =
        if r.Den = 1I then
            string r.Num
        else
            sprintf "%s/%s" (string r.Num) (string r.Den)

module Racional =
    let deInt (n: int) = Racional.DeInt n
    let criar (n: int) (d: int) = Racional.Criar(BigInteger n, BigInteger d)
    let zero = Racional.Zero
    let um = Racional.Um

    let potencia (r: Racional) (n: int) : Racional =
        if n >= 0 then
            Racional.Criar(BigInteger.Pow(r.Num, n), BigInteger.Pow(r.Den, n))
        else
            Racional.Criar(BigInteger.Pow(r.Den, -n), BigInteger.Pow(r.Num, -n))

    /// Verdadeiro se o inteiro é um quadrado perfeito (em Z, logo em Q).
    let ehQuadradoInteiro (n: BigInteger) : bool =
        if n < BigInteger.Zero then
            false
        else
            let inicial: int = int (sqrt (float n)) + 2
            let mutable r = BigInteger inicial

            while r * r > n do
                r <- r - 1I

            r * r = n

    let ehQuadrado (r: Racional) : bool =
        ehQuadradoInteiro r.Num && ehQuadradoInteiro r.Den
