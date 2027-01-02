module Common

open System
open System.Text.RegularExpressions
open Fable.Core
open Fable.Core.JsInterop
open Fumi
open Node.Extra

[<RequireQualifiedAccess>]
module IO =
    let resolve (path: string) = File.absolutePath path
    let writeFile = File.write
    let readFile = File.read
    let removeFile = File.remove
    let copy = File.copy
    let getFiles = Directory.getFiles true
    let leaf = Directory.leaf
    let parent = Directory.dirname

[<RequireQualifiedAccess>]
module String =

    let inline format (pattern: string) x =
        (^a: (member ToString: string -> string) (x, pattern))

    let inline truncate (length: int) x =
        match x with
        | x when String.length x <= length -> x
        | x -> x.[.. (length - 4)] + "..."

[<RequireQualifiedAccess>]
module DateTime =
    let toRFC822DateTimeString = DateTime.toRFC822DateTimeString
    let toRFC3339Date (d: DateTime) = d |> String.format "yyyy-MM-dd"

    let toShortDayName (dayOfWeek: DayOfWeek) =
        // NOTE: System.Globalization.DateTimeFormatInfo.GetAbbreviatedDayName is not supported by Fable.
        match dayOfWeek with
        | DayOfWeek.Sunday -> "Sun"
        | DayOfWeek.Monday -> "Mon"
        | DayOfWeek.Tuesday -> "Tue"
        | DayOfWeek.Wednesday -> "Wed"
        | DayOfWeek.Thursday -> "Thu"
        | DayOfWeek.Friday -> "Fri"
        | DayOfWeek.Saturday -> "Sat"
        | _ -> ""

    let toShortMonthName (date: DateTime) =
        match date.Month with
        | 1 -> "Jan"
        | 2 -> "Feb"
        | 3 -> "Mar"
        | 4 -> "Apr"
        | 5 -> "May"
        | 6 -> "Jun"
        | 7 -> "Jul"
        | 8 -> "Aug"
        | 9 -> "Sep"
        | 10 -> "Oct"
        | 11 -> "Nov"
        | 12 -> "Dec"
        | _ -> ""

module private Util =
    open HighlightJs
    open Marked

    let mdToHtml s = Regex.Replace(s, @"\.md\b", ".html")

    let private me: ResizeArray<Marked.MarkedExtension> =
        let markedHighlight: obj -> Marked.MarkedExtension = importMember "marked-highlight"
        let markedFootnote: obj -> Marked.MarkedExtension = importDefault "marked-footnote"

        let renderer =
            let heading (item: Marked.Tokens.Heading) =
                let text = marked.Parser.parseInline item.tokens

                let escapedText = Regex.Replace(text, @"[^\w]+", "-")
                let l = int item.depth + 1

                let meta = if l = 2 then " data-pagefind-meta=\"title\" " else ""

                $"""<h%d{l} %s{meta}><a name="%s{escapedText}" href="#%s{escapedText}">%s{text}</a></h%d{l}>"""

            let link (item: Marked.Tokens.Link) =
                let ref =
                    match item.href with
                    | null -> ""
                    | s when s.StartsWith("http") -> s
                    | s -> mdToHtml s

                let text = marked.Parser.parseInline item.tokens

                let title =
                    match item.title with
                    | null -> text
                    | x -> x

                $"""<a href="%s{ref}" title="%s{title}">%s{text}</a>"""

            let listitem (item: Marked.Tokens.ListItem) =
                let checkState =
                    match item.``checked`` with
                    | None
                    | Some false -> ""
                    | _ -> "checked"

                // NOTE: should use parse because listitem includes block level tokens.
                let text: string = marked.Parser.parse <| U2.Case1 item.tokens

                match item.task with
                | true ->
                    let str, rst =
                        match text.IndexOf("<") with
                        | -1 -> text, ""
                        | i -> text.Substring(0, i), text.Substring(i)

                    $"""<li><label class="checkbox"><input type="checkbox" name="checkbox" class="checkbox" disabled %s{checkState} aria-label="Checkbox" />%s{str}</label>%s{rst}</li>"""
                | false -> $"""<li>%s{text}</li>"""

            let checkbox _ =
                // NOTE: checkbox generation is handled by listitem.
                ""

            let image (item: Marked.Tokens.Image) =
                // NOTE: add lazy loading attribute.
                let title =
                    if String.IsNullOrWhiteSpace item.title then
                        item.text
                    else
                        item.title

                $"""<img src="%s{item.href}" title="%s{title}" alt="%s{item.text}" loading="lazy" />"""

            let mops =
                !!{|
                    heading = heading
                    link = link
                    listitem = listitem
                    checkbox = checkbox
                    image = image
                |}


            jsOptions<Marked.MarkedExtension>(fun o ->
                o.useNewRenderer <- Some true
                o.renderer <- Some <| U2.Case1 mops
                o.gfm <- Some true)

        let highlighter =
            let highlight (code: string) (lang: string) =
                let code = (hljs.highlight code !!{| language = lang |} false).value

                Regex.Replace(
                    code,
                    """[\n\t]""",
                    (fun s ->
                        match s.Value with
                        | "\n" -> "<br />"
                        | "\t" -> "&emsp;"
                        | x -> x)
                )

            markedHighlight !!{| highlight = highlight |}

        let footNote = markedFootnote !!{| description = "<hr />" |}

        let mes = [ renderer; highlighter; footNote ]
        ResizeArray mes

    marked.``use`` me

    let parseMarkdown (content: string) : string = marked.parse $ content

let markdownLinkToHtml = Util.mdToHtml

[<RequireQualifiedAccess>]
module Parser =
    open Yaml

    type FrontMatter =
        abstract title: string
        abstract subtitle: string option
        abstract author: string option
        abstract tags: string array option
        abstract date: string option

    let getFormattedTitleInlines (fm: FrontMatter) =
        [
            yield! Markdown.Parser.parseInline fm.title

            match fm.subtitle with
            | Some subtitle ->
                yield Markdown.Inline.Text " - "
                yield! Markdown.Parser.parseInline subtitle
            | None -> ()
        ]

    let getTextTitle (fm: FrontMatter) =
        fm |> getFormattedTitleInlines |> Markdown.PlainText.fromInline

    let private matchFrontMatter s =
        Regex.Match(s, @"^---\s*\n(?<frontMatter>[\s\S]*?)\n?---\s*\n?(?<content>[\s\S]*)")

    let (|Empty|Matched|) (xs: Match) =
        match xs.Success with
        | false -> Empty
        | _ -> Matched xs

    let private extractFrontMatter (str: string) =
        matchFrontMatter str
        |> function
            | Empty -> None, str
            | Matched matches ->
                let f: FrontMatter = Yaml.parse matches.Groups.["frontMatter"].Value
                Some(f), matches.Groups.["content"].Value

    /// Parses a markdown string
    let parseMarkdown str = Util.parseMarkdown str

    let parseYaml str : 'a = Yaml.parse str

    let parseMarkdownSource content =
        let frontMatter, markdown = extractFrontMatter content

        let html = Html.div [ Attr.className "section"; Html.raw (parseMarkdown markdown) ]

        frontMatter, markdown, html

[<AutoOpen>]
module Misc =
    let argv = Process.argv

    let sndOfTriple (_, b, _) = b

    type Layout =
        | Post of string
        | Page

    let discriminateLayout source =
        let leaf = Directory.leaf source

        match leaf.Split '-' |> List.ofArray with
        | year :: month :: day :: _ ->
            match [ year; month; day ] |> List.map Int32.TryParse with
            | [ true, year; true, month; true, day ] ->
                let date = $"%04d{year}-%02d{month}-%02d{day}"
                Post date
            | _ -> Page
        | _ -> Page

    let isInvalidMarkdownFilenamePattern (s: string) =
        Regex.IsMatch(s, @"^[a-zA-Z0-9-.\s]+\.md$") |> not

    let isInvalidPostsFilenamePattern (s: string) =
        Regex.IsMatch(s, @"^\d{4}-\d{2}-\d{2}-[a-zA-Z0-9-.\s]+\.md$") |> not

    type Meta =
        {
            frontMatter: Parser.FrontMatter option
            markdown: string
            content: HtmlProperty
            description: string
            layout: Layout
            source: string
            leaf: string
            date: string
            pubDate: string option
            publish: bool
            index: bool
        }

    let getDestinationPath (dir: string) (source: string) =
        Directory.leaf source |> Util.mdToHtml |> Directory.join2 dir |> IO.resolve

    let getMarkdownDestinationPath (dir: string) (source: string) = getDestinationPath dir source + ".md"

    let isMarkdown (path: string) = path.EndsWith ".md"

    let isYaml (path: string) =
        path.EndsWith ".yml" || path.EndsWith ".yaml"

    let getFiles predict dir =
        promise {
            let! paths = IO.getFiles dir

            let files =
                paths
                |> List.choose (fun path ->
                    if predict path then
                        path |> (Directory.join2 dir >> IO.resolve) |> Some
                    else
                        None)

            return files
        }

    let getMarkdownFiles = getFiles isMarkdown

    let getYamlFiles = getFiles isYaml

    let getImagePathPairs src dest =
        promise {
            let! paths = IO.getFiles src

            return
                paths
                |> List.map (fun path ->
                    let src = Directory.join2 src path
                    let dest = Directory.join2 dest path

                    src, dest)
        }

    let normalizeUrlPath (s: string) = s.Replace("\\", "/")

    let sourceToSitemap root source =
        let leaf: string = Directory.leaf source
        Util.mdToHtml leaf |> Directory.join3 "/" root |> normalizeUrlPath

    let now = DateTime.Now

    let simpleEscape (s: string) =
        Regex.Replace(
            s,
            """[&<>'"]""",
            (fun s ->
                match s.Value with
                | "&" -> "&amp;"
                | "<" -> "&lt;"
                | ">" -> "&gt;"
                | "'" -> "&apos;"
                | "\"" -> "&quot;"
                | x -> x)
        )

    let summarizeHtml (length: int) (s: string) =
        Regex.Replace(s, """(<[^>]+>)""", "")
        |> fun s -> Regex.Replace(s, "\s+", " ")
        |> String.truncate length

    let leafHtml source = source |> IO.leaf |> Util.mdToHtml

module Xml =
    open Fable.SimpleXml.Generator

    type SiteLocation =
        {
            loc: string
            lastmod: string
            priority: string
        }

    let createSitemap (root: string) (locs: SiteLocation seq) =
        let urls =
            locs
            |> Seq.map (fun loc ->
                node "url" [] [
                    node "loc" [] [ text $"{root}{loc.loc}" ]
                    node "lastmod" [] [ text loc.lastmod ]
                    //   node "changefreq" [] [ text "monthly" ]
                    node "priority" [] [ text loc.priority ]
                ])
            |> List.ofSeq

        let urlSet =
            node
                "urlset"
                [
                    attr.value ("xmlns", "http://www.sitemaps.org/schemas/sitemap/0.9")
                    attr.value ("xmlns:xsi", "http://www.w3.org/2001/XMLSchema-instance")
                ]
                urls

        urlSet |> serializeXml |> (+) @"<?xml version=""1.0"" encoding=""UTF-8""?>"

    type RssItem =
        {
            guid: string
            link: string
            title: string
            author: string option
            description: string
            pubDate: string
        }

    let metaToRssItem (timeZone: string) (pathRoot: string) (meta: Meta) =
        let link = $"{pathRoot}/{meta.leaf}"

        let pubDate =
            match meta.frontMatter with
            | Some fm ->
                match fm.date with
                | Some d -> d
                | None -> meta.date
            | None -> meta.date
            |> DateTime.parseToRFC822DateTimeString timeZone

        {
            guid = link
            link = link
            title =
                match meta.frontMatter with
                | Some fm -> Parser.getTextTitle fm
                | None -> meta.leaf
            author =
                match meta.frontMatter with
                | Some fm -> fm.author
                | None -> None
            description = Html.serialize [ meta.content ] |> simpleEscape
            pubDate = pubDate
        }

    type RssChannel =
        {
            title: string
            author: string option
            description: string
            link: string
            xml: string
            lastBuildDate: string
            generator: string
        }

    let createRss (channel: RssChannel) (items: RssItem seq) =
        let itemNodes =
            items
            |> Seq.map (fun item ->
                node "item" [] [
                    node "guid" [] [ text item.guid ]
                    node "link" [] [ text item.link ]
                    node "title" [] [ text item.title ]
                    match item.author, channel.author with
                    | Some author, _
                    | None, Some author -> node "dc:creator" [] [ text author ]
                    | None, None -> ()
                    node "description" [] [ text item.description ]
                    node "pubDate" [] [ text item.pubDate ]
                ])
            |> List.ofSeq

        node "rss" [
            attr.value ("version", "2.0")
            attr.value ("xmlns:dc", "http://purl.org/dc/elements/1.1/")
            attr.value ("xmlns:atom", "http://www.w3.org/2005/Atom")
        ] [
            node "channel" []
            <| [
                node "atom:link" [
                    attr.value ("href", $"{channel.link}{channel.xml}")
                    attr.value ("rel", "self")
                    attr.value ("type", "application/rss+xml")
                ] []
                node "title" [] [ text channel.title ]

                node "description" [] [ text channel.description ]
                node "link" [] [ text channel.link ]
                node "lastBuildDate" [] [ text channel.lastBuildDate ]
                node "generator" [] [ text channel.generator ]
               ]
               @ itemNodes
        ]
        |> serializeXml
        |> (+) @"<?xml version=""1.0"" encoding=""UTF-8""?>"

[<AutoOpen>]
module Component =

    let liAFumi ref children : HtmlProperty =
        Html.li [ Html.a (Attr.href ref :: children) ]

    let tagToLiFumi root tag count =
        let leaf = Directory.leaf $"{tag}.html"
        let title = Regex.Replace(leaf, "\.(md|html)", "")
        let ref = Util.mdToHtml leaf |> Directory.join3 "/" root |> normalizeUrlPath
        let titleWithCount = $"{title} ({count})"

        liAFumi ref [ Attr.title titleWithCount; Html.text titleWithCount ]

    let metaToLiFumi root meta =
        let leaf = Directory.leaf meta.source

        let prefix =
            match meta.layout with
            | Post date -> $"%s{date} - "
            | _ -> ""

        let title =
            match meta.frontMatter with
            | Some fm ->
                Html.text prefix
                :: (Parser.getFormattedTitleInlines fm |> Markdown.Html.renderInline)
            | None -> [ Html.text leaf ]

        let ref = Util.mdToHtml leaf |> Directory.join3 "/" root |> normalizeUrlPath

        liAFumi ref title

    let header (tagRoot: string) (pubDate: string option) (fm: Parser.FrontMatter option) =
        let date pubDate fmDate =
            let date =
                match pubDate, fmDate with
                | Some pub, Some upd -> Some $"%s{pub} - Last updated on %s{upd}"
                | Some pub, _ -> Some pub
                | _, Some pub -> Some pub
                | _ -> None

            Html.div [ Attr.className "date"; Html.text (Option.defaultValue "" date) ]

        match fm with
        | Some fm ->
            let subtitle =
                fm.subtitle
                |> Option.map (fun subtitle ->
                    Html.p [
                        Attr.classes [ "subtitle"; "is-4" ]
                        yield! Markdown.Parser.parseInline subtitle |> Markdown.Html.renderInline
                    ])
                |> Option.toList

            let tags =
                fm.tags
                |> Option.defaultValue [||]
                |> Array.toList
                |> List.map (fun tag ->
                    Html.a [
                        Attr.href $"%s{tagRoot}%s{tag}.html"
                        Attr.title tag
                        Attr.classes [ "tag"; "is-medium" ]
                        Attr.data "pagefind-filter" "tag"
                        Html.text tag
                    ])

            [
                date pubDate fm.date
                Html.h1 [
                    Attr.className "title"
                    yield! Markdown.Parser.parseInline fm.title |> Markdown.Html.renderInline
                ]
                yield! subtitle
                Html.div [ Attr.className "tags"; Attr.data "pagefind-ignore" "index"; yield! tags ]
            ]
        | None -> []

    type LlmLinks =
        {
            markdown: string
            describedBy: string
        }

    type FrameConfiguration =
        {
            lang: string
            pathRoot: string
            navItems: FrameData.Nav list
            name: string
            title: string
            author: string option
            description: string
            url: string
            copyright: string
            favicon: string
            style: string
            highlightStyle: string
            pagefindStyle: string
            pagefindScript: string
            scriptInjection: string list
            additionalMetaContents: FrameData.MetaContent list
            pagefindSection: string option
            llms: bool
            llmLinks: LlmLinks option
            future: bool
        }

    type FooterButton =
        | Prev
        | Next

    let footer (postRoot: string) (prev: Meta option) (next: Meta option) =

        let button button meta =
            match meta with
            | Some meta ->
                let ref = $"%s{postRoot}%s{meta.leaf}"

                let label =
                    match meta.frontMatter with
                    // NOTE: The subtitle is excluded to shorten the button.
                    | Some fm ->
                        [
                            yield Markdown.Inline.Text $"%s{meta.date} "
                            yield! Markdown.Parser.parseInline fm.title
                        ]
                    | None -> [ Markdown.Inline.Text $"%s{meta.date} %s{meta.leaf}" ]

                let renderedLabel = Markdown.Html.renderInline label
                let text = Html.serialize renderedLabel

                let className =
                    match button with
                    | Prev -> "prev"
                    | Next -> "next"


                Html.a [
                    Attr.classes [ className; "button" ]
                    Attr.href ref
                    Attr.title text
                    Html.span [ yield! renderedLabel ]
                ]
                |> Some
            | None -> None

        let prev = button Prev prev
        let next = button Next next

        [
            Html.div [
                Attr.className "buttons"
                Attr.data "pagefind-ignore" "all"
                yield! [ prev; next ] |> List.choose id
            ]
        ]
