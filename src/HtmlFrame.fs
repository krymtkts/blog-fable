module HtmlFrame

open Common
open FrameData
open Fumi

let private pagefind name properties =
    Html.customElement $"pagefind-%s{name}" properties

let private themeSelector =
    Html.li [
        Html.button [
            Attr.className "theme-toggle theme-toggle-light"
            Attr.data "theme" "light"
            Attr.title "Light theme"
        ]
        Html.button [
            Attr.className "theme-toggle theme-toggle-dark"
            Attr.data "theme" "dark"
            Attr.title "Dark theme"
        ]
        Html.button [
            Attr.className "theme-toggle theme-toggle-system"
            Attr.data "theme" "system"
            Attr.title "System Default"
        ]
    ]

let private searchControls pathRoot =
    [
        pagefind "config" [
            Attr.custom "bundle-path" $"%s{pathRoot}/pagefind/"
            Attr.custom "base-url" $"%s{pathRoot}/"
            Attr.custom "lang" "en"
            Attr.custom "faceted" "true"
        ]
        pagefind "modal-trigger" [ Attr.custom "shortcut" "/"; Attr.custom "compact" "true" ]
        pagefind "modal" [
            pagefind "modal-header" [ pagefind "input" [] ]
            pagefind "modal-body" [
                pagefind "filter-dropdown" [
                    Attr.custom "filter" "section"
                    Attr.custom "label" "Section"
                    Attr.custom "single-select" "true"
                ]
                pagefind "filter-dropdown" [ Attr.custom "filter" "tag"; Attr.custom "label" "Tag" ]
                pagefind "summary" []
                pagefind "results" []
            ]
            pagefind "modal-footer" [ pagefind "keyboard-hints" [] ]
        ]
    ]

let private navbar (conf: FrameConfiguration) =
    let items =
        conf.navItems
        |> List.map (function
            | Title navi ->
                Html.li [
                    Html.a [
                        Attr.href $"%s{conf.pathRoot}%s{navi.path}"
                        Attr.title navi.text
                        Html.p [ Html.text navi.text ]
                    ]
                ]
            | Link navi ->
                Html.li [
                    Html.a [
                        Attr.href $"%s{conf.pathRoot}%s{navi.path}"
                        Attr.title navi.text
                        Html.text navi.text
                    ]
                ]
            | Search -> Html.li (searchControls conf.pathRoot))

    Html.ul (items @ [ themeSelector ])

let private head (conf: FrameConfiguration) (scripts: HtmlProperty list) =
    let author =
        conf.author
        |> Option.map (fun author -> Html.meta [ Attr.name "author"; Attr.content author ])
        |> Option.toList

    let llmLinks =
        conf.llmLinks
        |> Option.map (fun links ->
            [
                Html.link [ Attr.rel "alternate"; Attr.type' "text/markdown"; Attr.href links.markdown ]
                Html.link [ Attr.rel "describedby"; Attr.href links.describedBy ]
            ])
        |> Option.defaultValue []

    let additionalMeta =
        conf.additionalMetaContents
        |> List.map (fun meta -> Html.meta [ Attr.name meta.name; Attr.content meta.content ])

    Html.head (
        [ Html.title [ Html.text conf.title ]; Html.meta [ Attr.charset "utf-8" ] ]
        @ scripts
        @ author
        @ [
            Html.meta [ Attr.name "description"; Attr.content conf.description ]
            Html.meta [ Attr.name "viewport"; Attr.content "width=device-width, initial-scale=1" ]
            Html.meta [ Attr.property "og:site_name"; Attr.content conf.name ]
            Html.meta [ Attr.property "og:title"; Attr.content conf.title ]
            Html.meta [ Attr.property "og:description"; Attr.content conf.description ]
            Html.meta [ Attr.property "og:url"; Attr.content conf.url ]
            Html.link [ Attr.rel "canonical"; Attr.href conf.url ]
            Html.link [ Attr.rel "icon"; Attr.href conf.favicon ]
            Html.link [ Attr.rel "stylesheet"; Attr.href conf.pagefindStyle ]
            Html.script [ Attr.src conf.pagefindScript; Attr.type' "module" ]
            Html.link [ Attr.rel "stylesheet"; Attr.type' "text/css"; Attr.href conf.style ]
            Html.link [ Attr.rel "stylesheet"; Attr.type' "text/css"; Attr.href conf.highlightStyle ]
        ]
        @ llmLinks
        @ additionalMeta
    )

let frame (conf: FrameConfiguration) (content: HtmlProperty list) =
    let scripts =
        conf.scriptInjection
        |> List.map (fun src -> Html.script [ Attr.type' "text/javascript"; Attr.src src ])

    let pagefindSection =
        conf.pagefindSection
        |> Option.map (fun section -> Html.span [ Attr.data "pagefind-filter" $"section:%s{section}" ])
        |> Option.toList

    let body =
        Html.body [
            Html.nav [ Attr.className "tabs"; navbar conf ]
            Html.main [
                Attr.className "container"
                Html.div [ Attr.className "content"; yield! pagefindSection; yield! content ]
            ]
        ]

    let footer =
        Html.footer [
            Attr.className "footer"
            Html.div [ Attr.className "container"; Html.text $"Copyright © %s{conf.copyright}" ]
        ]

    [
        Html.doctype
        Html.html ([ Attr.lang conf.lang; head conf scripts; body; footer ])
    ]
