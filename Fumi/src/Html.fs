namespace Fumi

[<RequireQualifiedAccess>]
type HtmlAttribute =
    | Value of name: string * value: string
    | Boolean of name: string * enabled: bool

[<RequireQualifiedAccess>]
type HtmlNode =
    | Doctype
    | Text of string
    | Raw of string
    | Element of name: string * attributes: HtmlAttribute list * children: HtmlNode list
    | VoidElement of name: string * attributes: HtmlAttribute list

[<RequireQualifiedAccess>]
type HtmlProperty =
    | Attribute of HtmlAttribute
    | Node of HtmlNode

module Html =
    let private splitProperties properties =
        let attributes =
            properties
            |> List.choose (function
                | HtmlProperty.Attribute attribute -> Some attribute
                | _ -> None)

        let children =
            properties
            |> List.choose (function
                | HtmlProperty.Node node -> Some node
                | _ -> None)

        attributes, children

    let private element name properties =
        let attributes, children = splitProperties properties

        HtmlProperty.Node(HtmlNode.Element(name, attributes, children))

    let private voidElement name properties =
        let attributes, children = splitProperties properties

        if not (List.isEmpty children) then
            invalidArg "properties" "Void elements cannot have child nodes."

        HtmlProperty.Node(HtmlNode.VoidElement(name, attributes))

    let node node = HtmlProperty.Node node

    let text value = HtmlNode.Text value |> node

    /// NOTE: This bypasses escaping and is an interop escape hatch for trusted HTML from other renderers.
    /// blog-fable temporarily uses it for Marked-rendered Markdown bodies and inline front matter titles and subtitles.
    /// Replace those uses with Fumi nodes when the Markdown renderer supports the required syntax.
    let raw value = HtmlNode.Raw value |> node

    let doctype = HtmlNode.Doctype |> node

    let customElement name properties = element name properties

    module Attr =
        let private htmlAttribute name content =
            HtmlAttribute.Value(name, content) |> HtmlProperty.Attribute

        let custom = htmlAttribute

        let boolean name enabled =
            HtmlAttribute.Boolean(name, enabled) |> HtmlProperty.Attribute

        let data name content = htmlAttribute $"data-%s{name}" content

        let className = htmlAttribute "class"

        let classes values =
            values |> String.concat " " |> htmlAttribute "class"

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

    let h2 = element "h2"

    let h3 = element "h3"

    let table = element "table"

    let thead = element "thead"

    let tbody = element "tbody"

    let tr = element "tr"

    let th = element "th"

    let td = element "td"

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
        | HtmlNode.Raw html -> html
        | HtmlNode.Element(name, attributes, children) ->
            let serializedAttributes = serializeAttributes attributes

            let serializedChildren = children |> List.map serializeNode |> String.concat ""

            $"<{name}{serializedAttributes}>{serializedChildren}</{name}>"
        | HtmlNode.VoidElement(name, attributes) -> $"<{name}{serializeAttributes attributes}>"

    let serialize (properties: HtmlProperty list) =
        properties
        |> List.map (function
            | HtmlProperty.Node node -> serializeNode node
            | HtmlProperty.Attribute _ -> invalidArg "properties" "Root properties must be nodes.")
        |> String.concat ""

module Attr =
    let custom = Html.Attr.custom

    let boolean = Html.Attr.boolean

    let data = Html.Attr.data

    let className = Html.Attr.className

    let classes = Html.Attr.classes

    let href = Html.Attr.href

    let title = Html.Attr.title

    let rel = Html.Attr.rel

    let type' = Html.Attr.type'

    let src = Html.Attr.src

    let lang = Html.Attr.lang

    let name = Html.Attr.name

    let content = Html.Attr.content

    let charset = Html.Attr.charset

    let property = Html.Attr.property
