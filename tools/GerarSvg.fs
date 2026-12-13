// GerarSvg.fs — regenera assets/grafico.svg a partir do código.
// Rode com `make grafico`; o CI regenera e confere com git diff.
module GerarSvg

open System.IO

[<EntryPoint>]
let main _ =
    File.WriteAllText("assets/grafico.svg", Ara348.Svg.gerarGraficoSvg ())
    printfn "assets/grafico.svg regenerado."
    0
