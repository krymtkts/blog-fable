namespace Fumi

open System
open System.Text

module Markdown =
    [<RequireQualifiedAccess>]
    type Inline =
        | Text of string
        | CodeSpan of string
        | Emphasis of Inline list
        | Strong of Inline list
        | Link of href: string * title: string option * children: Inline list

    [<RequireQualifiedAccess>]
    module Parser =
        let private isEscaped (source: string) index =
            let rec countBackslashes position count =
                if position >= 0 && source[position] = '\\' then
                    countBackslashes (position - 1) (count + 1)
                else
                    count

            countBackslashes (index - 1) 0 % 2 = 1

        let private isDelimiterAt (source: string) index delimiter =
            if index < 0 then false
            elif index >= source.Length then false
            else source[index] = delimiter

        let private canOpenEmphasis (source: string) index delimiter =
            let nextIndex = index + 1

            if index < 0 then
                false
            elif nextIndex >= source.Length then
                false
            elif isDelimiterAt source nextIndex delimiter then
                false
            elif Char.IsWhiteSpace source[nextIndex] then
                false
            elif isEscaped source index then
                false
            elif index = 0 then
                true
            else
                let previous = source[index - 1]

                if previous = delimiter then
                    false
                elif delimiter = '_' then
                    not (Char.IsLetterOrDigit previous)
                else
                    true

        let private canCloseEmphasis (source: string) index delimiter =
            let nextIndex = index + 1

            if index <= 0 then
                false
            else
                let previous = source[index - 1]

                if previous = delimiter then
                    false
                elif Char.IsWhiteSpace previous then
                    false
                elif isEscaped source index then
                    false
                elif nextIndex >= source.Length then
                    true
                else
                    let next = source[nextIndex]

                    if next = delimiter then false
                    elif delimiter = '_' then not (Char.IsLetterOrDigit next)
                    else true

        let private canOpenStrong (source: string) index delimiter =
            if index < 0 then
                false
            elif not (isDelimiterAt source (index + 1) delimiter) then
                false
            else
                let contentStartIndex = index + 2

                if contentStartIndex >= source.Length then
                    false
                elif isDelimiterAt source contentStartIndex delimiter then
                    false
                elif Char.IsWhiteSpace source[contentStartIndex] then
                    false
                elif index = 0 then
                    true
                else
                    let previous = source[index - 1]

                    if previous = delimiter then
                        false
                    elif delimiter = '_' && Char.IsLetterOrDigit previous then
                        false
                    else
                        not (isEscaped source index)

        let private canCloseStrong (source: string) index delimiter =
            if index <= 0 then
                false
            elif not (isDelimiterAt source (index + 1) delimiter) then
                false
            else
                let previous = source[index - 1]

                if previous = delimiter then
                    false
                elif Char.IsWhiteSpace previous then
                    false
                else
                    let afterClosingDelimiterIndex = index + 2

                    if isDelimiterAt source afterClosingDelimiterIndex delimiter then
                        false
                    else
                        let hasInvalidRightBoundary =
                            if afterClosingDelimiterIndex >= source.Length then
                                false
                            elif delimiter = '_' then
                                Char.IsLetterOrDigit source[afterClosingDelimiterIndex]
                            else
                                false

                        if hasInvalidRightBoundary then
                            false
                        else
                            not (isEscaped source index)

        let private canOpenCodeSpan (source: string) index =
            let nextIndex = index + 1

            if isDelimiterAt source (index - 1) '`' then false
            elif isDelimiterAt source nextIndex '`' then false
            else not (isEscaped source index)

        let private canCloseCodeSpan (source: string) index =
            let nextIndex = index + 1

            if not (isDelimiterAt source index '`') then false
            elif isDelimiterAt source (index - 1) '`' then false
            elif isDelimiterAt source nextIndex '`' then false
            else not (isEscaped source index)

        let private findClosingDelimiter
            (source: string)
            (start: int)
            (delimiter: char)
            (canClose: string -> int -> char -> bool)
            =
            let rec find index =
                if index >= source.Length then
                    None
                elif not (isDelimiterAt source index delimiter) then
                    find (index + 1)
                elif canClose source index delimiter then
                    Some index
                else
                    find (index + 1)

            find start

        let private findClosingCodeSpan (source: string) start =
            let rec find index =
                if index >= source.Length then None
                elif canCloseCodeSpan source index then Some index
                else find (index + 1)

            find start

        let private findNextUnescaped (source: string) start delimiter =
            let rec find index =
                if index >= source.Length then
                    None
                elif source[index] = delimiter && not (isEscaped source index) then
                    Some index
                else
                    find (index + 1)

            find start

        let private parseQuotedLinkTitle (quotedTitle: string) =
            if quotedTitle.Length < 2 then
                None
            else
                let lastIndex = quotedTitle.Length - 1

                match quotedTitle[0], quotedTitle[lastIndex] with
                | '"', '"'
                | '\'', '\'' -> Some(quotedTitle.Substring(1, lastIndex - 1))
                | _ -> None

        let private parseLinkTitle (target: string) separator : Result<string option, unit> =
            match separator with
            | -1 -> Ok None
            | _ ->
                match target.Substring(separator).Trim() |> parseQuotedLinkTitle with
                | Some title -> Ok(Some title)
                | None -> Error()

        let private isSupportedLinkHref (href: string) =
            href.IndexOfAny [| '<'; '>'; '(' |] = -1

        let private parseLinkTarget (target: string) =
            let target = target.Trim()
            let separator = target.IndexOfAny [| ' '; '\t' |]

            let href =
                if separator < 0 then
                    target
                else
                    target.Substring(0, separator)

            match parseLinkTitle target separator with
            | Ok title when isSupportedLinkHref href -> Some(href, title)
            | _ -> None

        let private tryFindLinkSegments (source: string) index =
            if index > 0 && source[index - 1] = '!' then
                None
            else
                match findNextUnescaped source (index + 1) ']' with
                | None -> None
                | Some closingLabelIndex ->
                    let targetStartIndex = closingLabelIndex + 1

                    if targetStartIndex >= source.Length || source[targetStartIndex] <> '(' then
                        None
                    else
                        match findNextUnescaped source (targetStartIndex + 1) ')' with
                        | None -> None
                        | Some closingTargetIndex ->
                            let label = source.Substring(index + 1, closingLabelIndex - index - 1)

                            let target =
                                source.Substring(targetStartIndex + 1, closingTargetIndex - targetStartIndex - 1)

                            Some(label, target, closingTargetIndex + 1)

        let private parseLink (parseInline: string -> Inline list) (source: string) index =
            match tryFindLinkSegments source index with
            | None -> None
            | Some(label, target, nextIndex) ->
                match parseLinkTarget target with
                | None -> None
                | Some(href, title) ->
                    parseInline label
                    |> fun children -> Some(Inline.Link(href, title, children), nextIndex)

        let rec parseInline (source: string) : Inline list =
            if String.IsNullOrEmpty source then
                []
            else
                let inlines = ResizeArray<Inline>()
                let text = StringBuilder()

                let flushText () =
                    if text.Length > 0 then
                        inlines.Add(Inline.Text(text.ToString()))
                        text.Clear() |> ignore

                let addInline inlineNode =
                    flushText ()
                    inlines.Add inlineNode

                let tryParseAt index =
                    let parseCodeSpan () =
                        findClosingCodeSpan source (index + 1)
                        |> Option.map (fun closingIndex ->
                            Inline.CodeSpan(source.Substring(index + 1, closingIndex - index - 1)), closingIndex + 1)

                    let parseEmphasis delimiter =
                        findClosingDelimiter source (index + 1) delimiter canCloseEmphasis
                        |> Option.map (fun closingIndex ->
                            let content = source.Substring(index + 1, closingIndex - index - 1)
                            Inline.Emphasis(parseInline content), closingIndex + 1)

                    let parseStrong delimiter =
                        findClosingDelimiter source (index + 2) delimiter canCloseStrong
                        |> Option.map (fun closingIndex ->
                            let content = source.Substring(index + 2, closingIndex - index - 2)
                            Inline.Strong(parseInline content), closingIndex + 2)

                    match source[index] with
                    | '`' when canOpenCodeSpan source index -> parseCodeSpan ()
                    | '[' -> parseLink parseInline source index
                    | '*'
                    | '_' as delimiter ->
                        if canOpenStrong source index delimiter then
                            parseStrong delimiter
                        elif canOpenEmphasis source index delimiter then
                            parseEmphasis delimiter
                        else
                            None
                    | _ -> None

                let mutable index = 0

                while index < source.Length do
                    match tryParseAt index with
                    | Some(inlineNode, nextIndex) ->
                        addInline inlineNode
                        index <- nextIndex
                    | None ->
                        text.Append source[index] |> ignore
                        index <- index + 1

                flushText ()
                List.ofSeq inlines

    [<RequireQualifiedAccess>]
    module Html =
        let rec renderInline (inlines: Inline list) : HtmlProperty list =
            inlines
            |> List.collect (function
                | Inline.Text text -> [ Html.text text ]
                | Inline.CodeSpan text -> [ Html.code [ Html.text text ] ]
                | Inline.Emphasis children -> [ Html.em (renderInline children) ]
                | Inline.Strong children -> [ Html.strong (renderInline children) ]
                | Inline.Link(href, title, children) ->
                    [
                        Html.a [
                            Attr.href href
                            yield! title |> Option.map Attr.title |> Option.toList
                            yield! renderInline children
                        ]
                    ])

    [<RequireQualifiedAccess>]
    module PlainText =
        let rec fromInline (inlines: Inline list) =
            inlines
            |> List.map (function
                | Inline.Text text
                | Inline.CodeSpan text -> text
                | Inline.Emphasis children
                | Inline.Strong children
                | Inline.Link(_, _, children) -> fromInline children)
            |> String.concat ""
