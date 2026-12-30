namespace Fumi

type HtmlNode = Text of string

module Html =
    let private escapeText (text: string) =
        text.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;")

    let serialize (nodes: HtmlNode list) =
        nodes
        |> List.map (function
            | Text text -> escapeText text)
        |> String.concat ""
