namespace Fumi

type HtmlAttribute =
    | Value of name: string * value: string
    | Boolean of name: string * enabled: bool

type HtmlNode =
    | Doctype
    | Text of string
    | Element of name: string * attributes: HtmlAttribute list * children: HtmlNode list
    | VoidElement of name: string * attributes: HtmlAttribute list

module Html =
    let private escapeText (text: string) =
        text.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;")

    let private escapeAttributeValue (value: string) =
        escapeText value |> _.Replace("\"", "&quot;")

    let private serializeAttribute =
        function
        | Value(name, value) -> $" {name}=\"{escapeAttributeValue value}\""
        | Boolean(name, true) -> $" {name}"
        | Boolean(_, false) -> ""

    let private serializeAttributes attributes =
        attributes |> List.map serializeAttribute |> String.concat ""

    let rec private serializeNode =
        function
        | Doctype -> "<!DOCTYPE html>"
        | Text text -> escapeText text
        | Element(name, attributes, children) ->
            let serializedAttributes = serializeAttributes attributes

            let serializedChildren = children |> List.map serializeNode |> String.concat ""

            $"<{name}{serializedAttributes}>{serializedChildren}</{name}>"
        | VoidElement(name, attributes) -> $"<{name}{serializeAttributes attributes}>"

    let serialize (nodes: HtmlNode list) =
        nodes |> List.map serializeNode |> String.concat ""
