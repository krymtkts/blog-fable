module HtmlFrame

open Common
open FrameData
open Fumi

let private pagefind name attributes children =
    Html.customElement $"pagefind-%s{name}" attributes children

let private themeSelector =
    Html.li [] [
        Html.button [
            Html.Attr.className "theme-toggle theme-toggle-light"
            Html.Attr.data "theme" "light"
            Html.Attr.title "Light theme"
        ] []
        Html.button [
            Html.Attr.className "theme-toggle theme-toggle-dark"
            Html.Attr.data "theme" "dark"
            Html.Attr.title "Dark theme"
        ] []
        Html.button [
            Html.Attr.className "theme-toggle theme-toggle-system"
            Html.Attr.data "theme" "system"
            Html.Attr.title "System Default"
        ] []
    ]

let private searchControls pathRoot =
    [
        pagefind "config" [
            Html.Attr.custom "bundle-path" $"%s{pathRoot}/pagefind/"
            Html.Attr.custom "base-url" $"%s{pathRoot}/"
            Html.Attr.custom "lang" "en"
            Html.Attr.custom "faceted" "true"
        ] []
        pagefind "modal-trigger" [ Html.Attr.custom "shortcut" "/"; Html.Attr.custom "compact" "true" ] []
        pagefind "modal" [] [
            pagefind "modal-header" [] [ pagefind "input" [] [] ]
            pagefind "modal-body" [] [
                pagefind "filter-dropdown" [
                    Html.Attr.custom "filter" "section"
                    Html.Attr.custom "label" "Section"
                    Html.Attr.custom "single-select" "true"
                ] []
                pagefind "filter-dropdown" [ Html.Attr.custom "filter" "tag"; Html.Attr.custom "label" "Tag" ] []
                pagefind "summary" [] []
                pagefind "results" [] []
            ]
            pagefind "modal-footer" [] [ pagefind "keyboard-hints" [] [] ]
        ]
    ]

let private navbar (conf: FrameConfiguration) =
    let items =
        conf.navItems
        |> List.map (function
            | Title navi ->
                Html.li [] [
                    Html.a [ Html.Attr.href $"%s{conf.pathRoot}%s{navi.path}"; Html.Attr.title navi.text ] [
                        Html.p [] [ Html.text navi.text ]
                    ]
                ]
            | Link navi ->
                Html.li [] [
                    Html.a [ Html.Attr.href $"%s{conf.pathRoot}%s{navi.path}"; Html.Attr.title navi.text ] [
                        Html.text navi.text
                    ]
                ]
            | Search -> Html.li [] (searchControls conf.pathRoot))

    Html.ul [] (items @ [ themeSelector ])

let private head (conf: FrameConfiguration) =
    let author =
        conf.author
        |> Option.map (fun author -> Html.meta [ Html.Attr.name "author"; Html.Attr.content author ])
        |> Option.toList

    let llmLinks =
        conf.llmLinks
        |> Option.map (fun links ->
            [
                Html.link [
                    Html.Attr.rel "alternate"
                    Html.Attr.type' "text/markdown"
                    Html.Attr.href links.markdown
                ]
                Html.link [ Html.Attr.rel "describedby"; Html.Attr.href links.describedBy ]
            ])
        |> Option.defaultValue []

    let additionalMeta =
        conf.additionalMetaContents
        |> List.map (fun meta -> Html.meta [ Html.Attr.name meta.name; Html.Attr.content meta.content ])

    Html.head
        []
        ([
            Html.title [] [ Html.text conf.title ]
            Html.meta [ Html.Attr.charset "utf-8" ]
         ]
         @ author
         @ [
             Html.meta [ Html.Attr.name "description"; Html.Attr.content conf.description ]
             Html.meta [
                 Html.Attr.name "viewport"
                 Html.Attr.content "width=device-width, initial-scale=1"
             ]
             Html.meta [ Html.Attr.property "og:site_name"; Html.Attr.content conf.name ]
             Html.meta [ Html.Attr.property "og:title"; Html.Attr.content conf.title ]
             Html.meta [ Html.Attr.property "og:description"; Html.Attr.content conf.description ]
             Html.meta [ Html.Attr.property "og:url"; Html.Attr.content conf.url ]
             Html.link [ Html.Attr.rel "canonical"; Html.Attr.href conf.url ]
             Html.link [ Html.Attr.rel "icon"; Html.Attr.href conf.favicon ]
             Html.link [ Html.Attr.rel "stylesheet"; Html.Attr.href conf.pagefindStyle ]
             Html.script [ Html.Attr.src conf.pagefindScript; Html.Attr.type' "module" ] []
             Html.link [
                 Html.Attr.rel "stylesheet"
                 Html.Attr.type' "text/css"
                 Html.Attr.href conf.style
             ]
             Html.link [
                 Html.Attr.rel "stylesheet"
                 Html.Attr.type' "text/css"
                 Html.Attr.href conf.highlightStyle
             ]
         ]
         @ llmLinks
         @ additionalMeta)

let frame (conf: FrameConfiguration) (content: HtmlNode list) =
    let scripts =
        conf.scriptInjection
        |> List.map (fun src -> Html.script [ Html.Attr.type' "text/javascript"; Html.Attr.src src ] [])

    let pagefindSection =
        conf.pagefindSection
        |> Option.map (fun section -> Html.span [ Html.Attr.data "pagefind-filter" $"section:%s{section}" ] [])
        |> Option.toList

    let body =
        Html.body [] [
            Html.nav [ Html.Attr.className "tabs" ] [ navbar conf ]
            Html.main [ Html.Attr.className "container" ] [
                Html.div [ Html.Attr.className "content" ] (pagefindSection @ content)
            ]
        ]

    let footer =
        Html.footer [ Html.Attr.className "footer" ] [
            Html.div [ Html.Attr.className "container" ] [ Html.text $"Copyright © %s{conf.copyright}" ]
        ]

    [
        HtmlNode.Doctype
        Html.html [ Html.Attr.lang conf.lang ] (scripts @ [ head conf; body; footer ])
    ]
