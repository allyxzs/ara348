// Web.fs — servidor HTTP próprio via TcpListener, só 127.0.0.1.
namespace Ara348

open System
open System.Net
open System.Net.Sockets
open System.Text

module Web =
    let private resposta (codigo: int) (motivo: string) (tipo: string) (corpo: string) : string =
        let bytes = Encoding.UTF8.GetByteCount corpo

        sprintf
            "HTTP/1.1 %d %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
            codigo
            motivo
            tipo
            bytes
            corpo

    let private jsonResposta (corpo: string) : string =
        resposta 200 "OK" "application/json; charset=utf-8" (corpo + "\n")

    let private erro (codigo: int) (motivo: string) (mensagem: string) : string =
        resposta
            codigo
            motivo
            "application/json; charset=utf-8"
            (Json.objeto [ ("erro", Json.texto mensagem) ] + "\n")

    let private paginaInicial () : string =
        [ "<!DOCTYPE html>"
          "<html lang=\"pt-BR\">"
          "<head><meta charset=\"utf-8\"><title>ARA 348 — Teoria de Galois</title></head>"
          "<body style=\"background:#0d1117;color:#e6edf3;font-family:monospace;text-align:center\">"
          "<h1>ARA 348 — Teoria de Galois em F#</h1>"
          "<p><em>\"As raízes, em simetria.\"</em></p>"
          "<img src=\"/api/grafico.svg\" alt=\"Subcorpos de Q(√2,√3)\" width=\"760\">"
          "<p>API: /api/quadratica?d=2 · /api/galois?nome=x3-2 · /api/finito?p=2&amp;n=3</p>"
          "</body></html>" ]
        |> String.concat "\n"
        |> fun s -> s + "\n"

    let private apiQuadratica (parms: Map<string, string>) : string =
        match parms.TryFind "d" with
        | Some s ->
            match Int32.TryParse s with
            | true, d when Quadratica.dValido d ->
                let u = Quadratica.criar d Racional.Um Racional.Um

                Json.objeto
                    [ ("corpo", Json.texto (sprintf "Q(√%d)" d))
                      ("grau", Json.numero 2)
                      ("grupo", Json.texto "Z/2")
                      ("elemento", Json.texto (Quadratica.texto u))
                      ("conjugado", Json.texto (Quadratica.texto (Quadratica.conjugado u)))
                      ("norma", Json.texto (string (Quadratica.norma u)))
                      ("traco", Json.texto (string (Quadratica.traco u))) ]
                |> jsonResposta
            | _ -> erro 400 "Bad Request" (sprintf "parâmetro d inválido: %s" s)
        | None -> erro 400 "Bad Request" "parâmetro d ausente (use ?d=2)"

    let private apiGalois (parms: Map<string, string>) : string =
        match parms.TryFind "nome" with
        | Some nome ->
            match Galois.buscar nome with
            | Some c ->
                Json.objeto
                    [ ("nome", Json.texto c.Nome)
                      ("polinomio", Json.texto c.Polinomio)
                      ("grupo", Json.texto c.Grupo)
                      ("ordem", Json.numero c.Ordem)
                      ("corpo_decomposicao", Json.texto c.CorpoDecomposicao)
                      ("grau", Json.numero c.Grau)
                      ("soluvel_radicais", Json.logico c.Soluvel) ]
                |> jsonResposta
            | None ->
                erro
                    400
                    "Bad Request"
                    (sprintf "caso desconhecido: %s (use x2-2, x3-2, x3-3x+1, x4-2, x4+1, phi5)" nome)
        | None -> erro 400 "Bad Request" "parâmetro nome ausente (use ?nome=x3-2)"

    let private apiFinito (parms: Map<string, string>) : string =
        match parms.TryFind "p", parms.TryFind "n" with
        | Some sp, Some sn ->
            match Int32.TryParse sp, Int32.TryParse sn with
            | (true, p), (true, n) ->
                match Finito.moduloConhecido p n with
                | Some modulo when Finito.primo p ->
                    let q = pown p n
                    let prim = Finito.primitivo p modulo

                    Json.objeto
                        [ ("corpo", Json.texto (sprintf "GF(%d)" q))
                          ("p", Json.numero p)
                          ("n", Json.numero n)
                          ("elementos", Json.numero q)
                          ("modulo", Json.texto (Finito.textoPolinomio modulo))
                          ("primitivo", Json.texto (Finito.texto prim))
                          ("grupo_galois", Json.texto (sprintf "Z/%d (Frobenius)" n)) ]
                    |> jsonResposta
                | _ ->
                    erro
                        400
                        "Bad Request"
                        "exemplos disponíveis: (p,n) em (2,1) (2,2) (2,3) (2,4) (3,2) (5,2)"
            | _ -> erro 400 "Bad Request" "parâmetros p/n inválidos"
        | _ -> erro 400 "Bad Request" "parâmetros p e n ausentes (use ?p=2&n=3)"

    let private rotear (caminho: string) : string =
        let rota, parms =
            match caminho.IndexOf('?') with
            | -1 -> caminho, Map.empty
            | i ->
                let pares =
                    caminho.[i + 1 ..].Split('&')
                    |> Array.choose (fun par ->
                        match par.IndexOf('=') with
                        | -1 -> if par = "" then None else Some(par, "")
                        | j -> Some(par.[.. j - 1], par.[j + 1 ..]))
                    |> Map.ofArray

                caminho.[.. i - 1], pares

        match rota with
        | "/" -> resposta 200 "OK" "text/html; charset=utf-8" (paginaInicial ())
        | "/api/quadratica" -> apiQuadratica parms
        | "/api/galois" -> apiGalois parms
        | "/api/finito" -> apiFinito parms
        | "/api/grafico.svg" ->
            resposta 200 "OK" "image/svg+xml; charset=utf-8" (Svg.gerarGraficoSvg ())
        | _ -> erro 404 "Not Found" (sprintf "rota não encontrada: %s" rota)

    let private responder (requisicao: string) : string =
        let linhas = requisicao.Split('\n')

        if linhas.Length = 0 then
            erro 400 "Bad Request" "requisição vazia"
        else
            let partes = linhas.[0].Trim().Split(' ')

            if partes.Length < 2 then
                erro 400 "Bad Request" "requisição malformada"
            elif partes.[0] <> "GET" then
                erro 405 "Method Not Allowed" "método não permitido"
            else
                rotear partes.[1]

    let servir (porta: int) : unit =
        let listener = new TcpListener(IPAddress.Parse "127.0.0.1", porta)
        listener.Start()
        printfn "ARA 348 ouvindo em http://127.0.0.1:%d/ (Ctrl+C para parar)" porta
        Console.Out.Flush()

        while true do
            use cliente = listener.AcceptTcpClient()
            use stream = cliente.GetStream()
            let buffer = Array.zeroCreate<byte> 8192
            let lidos = stream.Read(buffer, 0, buffer.Length)

            if lidos > 0 then
                let requisicao = Encoding.UTF8.GetString(buffer, 0, lidos)
                let bytes = Encoding.UTF8.GetBytes(responder requisicao)
                stream.Write(bytes, 0, bytes.Length)
