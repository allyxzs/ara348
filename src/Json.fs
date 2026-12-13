// Json.fs — JSON montado à mão (sem dependências).
namespace Ara348

open System.Text

module Json =
    let escapar (s: string) : string =
        let sb = StringBuilder()

        for c in s do
            match c with
            | '"' -> sb.Append("\\\"") |> ignore
            | '\\' -> sb.Append("\\\\") |> ignore
            | '\n' -> sb.Append("\\n") |> ignore
            | c -> sb.Append(c) |> ignore

        sb.ToString()

    let texto (s: string) : string = "\"" + escapar s + "\""
    let numero (v: int) : string = string v
    let logico (b: bool) : string = if b then "true" else "false"
    let lista (itens: string list) : string = "[" + String.concat ", " itens + "]"

    let objeto (pares: (string * string) list) : string =
        pares
        |> List.map (fun (k, v) -> texto k + ": " + v)
        |> String.concat ", "
        |> sprintf "{%s}"
