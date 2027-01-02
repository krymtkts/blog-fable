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
    type private UnsupportedInlineSyntaxHandling =
        | PreserveAsText
        | RejectInput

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
                elif delimiter = '_' && Char.IsLetterOrDigit previous then
                    false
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
                    elif delimiter = '_' && Char.IsLetterOrDigit next then false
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

        let private parseLink (parseInline: string -> Inline list option) (source: string) index =
            match tryFindLinkSegments source index with
            | None -> None
            | Some(label, target, nextIndex) ->
                match parseLinkTarget target with
                | None -> None
                | Some(href, title) ->
                    parseInline label
                    |> Option.map (fun children -> Inline.Link(href, title, children), nextIndex)

        let private maximumAtxHeadingLevel = 6

        let private isAtxHeading (text: string) =
            let headingLevel = text |> Seq.takeWhile ((=) '#') |> Seq.length

            if headingLevel = 0 || headingLevel > maximumAtxHeadingLevel then
                false
            elif headingLevel = text.Length then
                true
            else
                Char.IsWhiteSpace text[headingLevel]

        let private isIndentedCode (source: string) =
            let indentation = source |> Seq.takeWhile Char.IsWhiteSpace |> Seq.length
            indentation >= 4 || source.StartsWith("\t", StringComparison.Ordinal)

        let private isFencedCode (text: string) =
            text.StartsWith("```", StringComparison.Ordinal)
            || text.StartsWith("~~~", StringComparison.Ordinal)

        let private isUnorderedListItem (text: string) =
            if text.Length <= 1 then
                false
            else
                Char.IsWhiteSpace text[1]

        let private isThematicBreak marker (text: string) =
            let markers = text |> Seq.filter (Char.IsWhiteSpace >> not) |> Seq.toArray

            markers.Length >= 3 && Array.forall ((=) marker) markers

        let private isOrderedListItem (text: string) =
            let digitCount = text |> Seq.takeWhile Char.IsDigit |> Seq.length

            if digitCount = 0 || digitCount + 1 >= text.Length then
                false
            else
                match text[digitCount] with
                | '.'
                | ')' -> Char.IsWhiteSpace text[digitCount + 1]
                | _ -> false

        let private isBlockParagraph (source: string) =
            if String.IsNullOrWhiteSpace source then
                false
            elif isIndentedCode source then
                true
            else
                let text = source.TrimStart()

                if isFencedCode text then
                    true
                else
                    match text[0] with
                    | '>' -> true
                    | '#' -> isAtxHeading text
                    | '-'
                    | '+'
                    | '*' -> isUnorderedListItem text || isThematicBreak text[0] text
                    | _ -> isOrderedListItem text

        let private parseCodeSpan (source: string) index =
            findClosingCodeSpan source (index + 1)
            |> Option.map (fun closingIndex ->
                Inline.CodeSpan(source.Substring(index + 1, closingIndex - index - 1)), closingIndex + 1)

        let private parseEmphasis (parseInline: string -> Inline list option) (source: string) index delimiter =
            findClosingDelimiter source (index + 1) delimiter canCloseEmphasis
            |> Option.bind (fun closingIndex ->
                let content = source.Substring(index + 1, closingIndex - index - 1)

                parseInline content
                |> Option.map (fun children -> Inline.Emphasis children, closingIndex + 1))

        let private parseStrong (parseInline: string -> Inline list option) (source: string) index delimiter =
            findClosingDelimiter source (index + 2) delimiter canCloseStrong
            |> Option.bind (fun closingIndex ->
                let content = source.Substring(index + 2, closingIndex - index - 2)

                parseInline content
                |> Option.map (fun children -> Inline.Strong children, closingIndex + 2))

        let private tryParseAt (parseInline: string -> Inline list option) (source: string) index =
            match source[index] with
            | '`' ->
                if canOpenCodeSpan source index then
                    parseCodeSpan source index
                else
                    None
            | '[' -> parseLink parseInline source index
            | '*'
            | '_' as delimiter ->
                if canOpenStrong source index delimiter then
                    parseStrong parseInline source index delimiter
                elif canOpenEmphasis source index delimiter then
                    parseEmphasis parseInline source index delimiter
                else
                    None
            | _ -> None

        let private isRepeatedDelimiterAt (source: string) index delimiter =
            isDelimiterAt source (index + 1) delimiter
            && isDelimiterAt source (index + 2) delimiter

        let private isUnsupportedAt (source: string) index =
            match source[index] with
            | '['
            | '\\'
            | '<'
            | '>' -> true
            | '!' -> isDelimiterAt source (index + 1) '['
            | '~' -> isDelimiterAt source (index + 1) '~'
            | '*' -> isRepeatedDelimiterAt source index '*'
            | '_' -> isRepeatedDelimiterAt source index '_'
            | _ -> false

        let rec private parseInlineCore
            (unsupportedSyntaxHandling: UnsupportedInlineSyntaxHandling)
            (source: string)
            : Inline list option =
            if String.IsNullOrEmpty source then
                Some []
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

                let parseNestedInline = parseInlineCore unsupportedSyntaxHandling

                let rec parseFrom index =
                    if index >= source.Length then
                        flushText ()
                        inlines |> List.ofSeq |> Some
                    else
                        match tryParseAt parseNestedInline source index with
                        | Some(inlineNode, nextIndex) ->
                            addInline inlineNode
                            parseFrom nextIndex
                        | None ->
                            match unsupportedSyntaxHandling, isUnsupportedAt source index with
                            | UnsupportedInlineSyntaxHandling.RejectInput, true -> None
                            | _ ->
                                text.Append source[index] |> ignore
                                parseFrom (index + 1)

                parseFrom 0

        let parseInline (source: string) : Inline list =
            parseInlineCore UnsupportedInlineSyntaxHandling.PreserveAsText source
            |> Option.defaultValue [ Inline.Text source ]

        let private removeFinalLineEnding (source: string) =
            if String.IsNullOrEmpty source then
                source
            elif source.EndsWith("\r\n", StringComparison.Ordinal) then
                source.Substring(0, source.Length - 2)
            elif
                source.EndsWith("\n", StringComparison.Ordinal)
                || source.EndsWith("\r", StringComparison.Ordinal)
            then
                source.Substring(0, source.Length - 1)
            else
                source

        let tryParseSingleParagraph (source: string) : Inline list option =
            let source = removeFinalLineEnding source

            if String.IsNullOrEmpty source then
                Some []
            elif source.IndexOfAny [| '\r'; '\n' |] >= 0 || isBlockParagraph source then
                None
            else
                parseInlineCore UnsupportedInlineSyntaxHandling.RejectInput source

    [<RequireQualifiedAccess>]
    module Html =
        let rec renderInlineWith
            (mapLink: string -> string option -> Inline list -> string * string option)
            (inlines: Inline list)
            : HtmlProperty list =
            inlines
            |> List.collect (function
                | Inline.Text text -> [ Html.text text ]
                | Inline.CodeSpan text -> [ Html.code [ Html.text text ] ]
                | Inline.Emphasis children -> [ Html.em (renderInlineWith mapLink children) ]
                | Inline.Strong children -> [ Html.strong (renderInlineWith mapLink children) ]
                | Inline.Link(href, title, children) ->
                    let href, title = mapLink href title children

                    [
                        Html.a [
                            Attr.href href
                            yield! title |> Option.map Attr.title |> Option.toList
                            yield! renderInlineWith mapLink children
                        ]
                    ])

        let renderInline inlines =
            renderInlineWith (fun href title _ -> href, title) inlines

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
