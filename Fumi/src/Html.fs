namespace Fumi

type HtmlAttribute = Value of name: string * value: string

type HtmlNode =
    | Text of string
    | Element of name: string * attributes: HtmlAttribute list * children: HtmlNode list

module Html =
    let private escapeText (text: string) =
        text.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;")

    let private escapeAttributeValue (value: string) =
        escapeText value |> _.Replace("\"", "&quot;")

    let private serializeAttribute =
        function
        | Value(name, value) -> $" {name}=\"{escapeAttributeValue value}\""

    let rec private serializeNode =
        function
        | Text text -> escapeText text
        | Element(name, attributes, children) ->
            let serializedAttributes =
                attributes |> List.map serializeAttribute |> String.concat ""

            let serializedChildren = children |> List.map serializeNode |> String.concat ""

            $"<{name}{serializedAttributes}>{serializedChildren}</{name}>"

    let serialize (nodes: HtmlNode list) =
        nodes |> List.map serializeNode |> String.concat ""
