// Cli.fs — interface de linha de comando do ARA 348.
namespace Ara348

open System

module Cli =
    let private ajuda () : int =
        eprintfn "ARA 348 — Teoria de Galois em F#"
        eprintfn "Uso: ./bin/ara348 <comando> [argumentos]"
        eprintfn "Comandos:"
        eprintfn "  --version              mostra a versão"
        eprintfn "  demo                   demonstração determinística"
        eprintfn "  quadratica <d>         extensão Q(√d): norma, traço, conjugação"
        eprintfn "  galois <nome>          grupo de Galois (x2-2, x3-2, x3-3x+1, x4-2, x4+1, phi5)"
        eprintfn "  finito <p> <n>         corpo finito GF(p^n) e Frobenius"
        eprintfn "  ciclotomico <n>        Q(ζn): grau φ(n) e grupo (Z/n)×"
        eprintfn "  construivel <n>        polígono regular de n lados com régua e compasso?"
        eprintfn "  serve [--port 3480]    interface web em 127.0.0.1"
        1

    let private comandoQuadratica (resto: string list) : int =
        match resto with
        | [ s ] ->
            match Int32.TryParse s with
            | true, d when Quadratica.dValido d ->
                let u = Quadratica.criar d Racional.Um Racional.Um
                printfn "Extensão quadrática Q(√%d) — grau 2, grupo de Galois Z/2" d
                printfn "  elemento: %s" (Quadratica.texto u)
                printfn "  conjugado: %s" (Quadratica.texto (Quadratica.conjugado u))
                printfn "  norma: %s · traço: %s" (string (Quadratica.norma u)) (string (Quadratica.traco u))
                printfn "  (1 + √%d)² = %s" d (Quadratica.texto (Quadratica.multiplicar u u))
                printfn "  inverso: %s" (Quadratica.texto (Quadratica.inverso u))
                printfn "  polinômio minimal de √%d: x^2 - %d (irredutível: %d não é quadrado)" d d d
                0
            | _ -> ajuda ()
        | _ -> ajuda ()

    let private comandoGalois (resto: string list) : int =
        match resto with
        | [ nome ] ->
            match Galois.buscar nome with
            | Some c ->
                printfn "Grupo de Galois de %s" c.Polinomio
                printfn "  grupo: %s (ordem %d)" c.Grupo c.Ordem
                printfn "  corpo de decomposição: %s (grau %d)" c.CorpoDecomposicao c.Grau
                printfn "  solúvel por radicais: %s" (if c.Soluvel then "sim" else "não")
                printfn "  %s" c.Nota

                if nome = "x3-2" then
                    printfn "  correspondência subgrupos ↔ subcorpos:"

                    for (sub, ordem, corpo) in Galois.correspondenciaX3Menos2 do
                        printfn "    %-14s (ordem %d) ↔ %s" sub ordem corpo

                0
            | None -> ajuda ()
        | _ -> ajuda ()

    let private comandoFinito (resto: string list) : int =
        match resto with
        | [ sp; sn ] ->
            match Int32.TryParse sp, Int32.TryParse sn with
            | (true, p), (true, n) ->
                match Finito.moduloConhecido p n with
                | Some modulo when Finito.primo p ->
                    let q = pown p n
                    let x = Finito.geradorX p modulo
                    let prim = Finito.primitivo p modulo
                    printfn "Corpo finito GF(%d) = F%d[x]/(%s)" q p (Finito.textoPolinomio modulo)
                    printfn "  %d elementos; grupo multiplicativo cíclico de ordem %d" q (q - 1)
                    printfn "  elemento primitivo: %s" (Finito.texto prim)
                    printfn "  Frobenius x ↦ x^%d gera Gal(GF(%d)/F%d) ≅ Z/%d" p q p n

                    if n > 1 then
                        printfn "  x^%d = %s" p (Finito.texto (Finito.frobenius x))

                    printfn "  todo elemento satisfaz a^%d = a" q
                    0
                | _ ->
                    eprintfn "Erro: exemplos disponíveis: (p,n) em (2,1) (2,2) (2,3) (2,4) (3,2) (5,2)."
                    1
            | _ -> ajuda ()
        | _ -> ajuda ()

    let private comandoCiclotomico (resto: string list) : int =
        match resto with
        | [ s ] ->
            match Int32.TryParse s with
            | true, n when n >= 3 && n <= 100 ->
                let unidades = Galois.unidadesMod n
                printfn "Corpo ciclotômico Q(ζ%d)" n
                printfn "  grau [Q(ζ%d):Q] = φ(%d) = %d" n n (Galois.phi n)

                printfn
                    "  grupo de Galois (Z/%d)× = {%s} (ordem %d)"
                    n
                    (unidades |> List.map string |> String.concat ", ")
                    unidades.Length

                printfn "  automorfismos: ζ%d ↦ ζ%d^k para k coprimo com %d" n n n
                0
            | _ -> ajuda ()
        | _ -> ajuda ()

    let private comandoConstruivel (resto: string list) : int =
        match resto with
        | [ s ] ->
            match Int32.TryParse s with
            | true, n when n >= 3 ->
                if Galois.construivel n then
                    printfn "Polígono regular de %d lados: construível com régua e compasso." n
                    printfn "  φ(%d) = %d é potência de 2 (Gauss–Wantzel)." n (Galois.phi n)
                else
                    printfn "Polígono regular de %d lados: NÃO construível com régua e compasso." n
                    printfn "  φ(%d) = %d não é potência de 2 (Gauss–Wantzel)." n (Galois.phi n)

                0
            | _ -> ajuda ()
        | _ -> ajuda ()

    let private comandoServe (resto: string list) : int =
        match resto with
        | [] ->
            Web.servir 3480
            0
        | [ "--port"; s ] ->
            match Int32.TryParse s with
            | true, porta when porta >= 1 && porta <= 65535 ->
                Web.servir porta
                0
            | _ -> ajuda ()
        | _ -> ajuda ()

    let executar (args: string[]) : int =
        // No .NET, args não inclui o nome do programa.
        match args |> Array.toList with
        | "--version" :: _ ->
            printfn "ARA 348 1.0.0"
            0
        | "demo" :: _ ->
            printf "%s" (Demo.texto ())
            0
        | "quadratica" :: resto -> comandoQuadratica resto
        | "galois" :: resto -> comandoGalois resto
        | "finito" :: resto -> comandoFinito resto
        | "ciclotomico" :: resto -> comandoCiclotomico resto
        | "construivel" :: resto -> comandoConstruivel resto
        | "serve" :: resto -> comandoServe resto
        | _ -> ajuda ()
