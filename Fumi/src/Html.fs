namespace Fumi

[<RequireQualifiedAccess>]
type HtmlAttribute =
    | Value of name: string * value: string
    | Boolean of name: string * enabled: bool

[<RequireQualifiedAccess>]
type HtmlNode =
    | Doctype
    | Text of string
    | Element of name: string * attributes: HtmlAttribute list * children: HtmlNode list
    | VoidElement of name: string * attributes: HtmlAttribute list

module Html =
    let private element name attributes children =
        HtmlNode.Element(name, attributes, children)

    let private voidElement name attributes = HtmlNode.VoidElement(name, attributes)

    let text value = HtmlNode.Text value

    let customElement name attributes children = element name attributes children

    module Attr =
        let private htmlAttribute name content = HtmlAttribute.Value(name, content)

        let custom = htmlAttribute

        let data name content = htmlAttribute $"data-%s{name}" content

        let className = htmlAttribute "class"

        let href = htmlAttribute "href"

        let title = htmlAttribute "title"

        let rel = htmlAttribute "rel"

        let type' = htmlAttribute "type"

        let src = htmlAttribute "src"

        let lang = htmlAttribute "lang"

        let name = htmlAttribute "name"

        let content = htmlAttribute "content"

        let charset = htmlAttribute "charset"

        let property = htmlAttribute "property"

    let html = element "html"

    let head = element "head"

    let body = element "body"

    let nav = element "nav"

    let ul = element "ul"

    let li = element "li"

    let button = element "button"

    let h1 = element "h1"

    let p = element "p"

    let div = element "div"

    let a = element "a"

    let span = element "span"

    let main = element "main"

    let footer = element "footer"

    let title = element "title"

    let script = element "script"

    let meta = voidElement "meta"

    let link = voidElement "link"

    let private escapeText (text: string) =
        text.Replace("&", "&amp;").Replace("<", "&lt;").Replace(">", "&gt;")

    let private escapeAttributeValue (value: string) =
        escapeText value |> _.Replace("\"", "&quot;")

    let private serializeAttribute =
        function
        | HtmlAttribute.Value(name, value) -> $" {name}=\"{escapeAttributeValue value}\""
        | HtmlAttribute.Boolean(name, true) -> $" {name}"
        | HtmlAttribute.Boolean(_, false) -> ""

    let private serializeAttributes attributes =
        attributes |> List.map serializeAttribute |> String.concat ""

    let rec private serializeNode =
        function
        | HtmlNode.Doctype -> "<!DOCTYPE html>"
        | HtmlNode.Text text -> escapeText text
        | HtmlNode.Element(name, attributes, children) ->
            let serializedAttributes = serializeAttributes attributes

            let serializedChildren = children |> List.map serializeNode |> String.concat ""

            $"<{name}{serializedAttributes}>{serializedChildren}</{name}>"
        | HtmlNode.VoidElement(name, attributes) -> $"<{name}{serializeAttributes attributes}>"

    let serialize (nodes: HtmlNode list) =
        nodes |> List.map serializeNode |> String.concat ""
