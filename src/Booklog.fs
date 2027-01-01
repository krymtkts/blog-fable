module Booklog

open System
open Common

type Booklog =
    abstract date: string
    abstract bookTitle: string
    abstract readCount: int option
    abstract pages: string
    abstract notes: string option

type Book =
    abstract id: string
    abstract bookTitle: string
    abstract bookAuthor: string
    abstract previouslyRead: bool option

type Streak =
    {
        startDate: DateTime
        endDate: DateTime
        count: int
    }

type StreakSummary =
    {
        longest: Streak option
        current: Streak option
        maxPagesRead: int
    }

[<RequireQualifiedAccess>]
module Parser =
    open Yaml

    let parseBooklogs (str: string) =
        // NOTE: requires to define as ResizeArray to convert from raw JavaScript array.
        let bs: Booklog ResizeArray = Yaml.parse str

        bs |> List.ofSeq

    let parseBooks (str: string) =
        // NOTE: requires to define as ResizeArray to convert from raw JavaScript array.
        let bs: Book ResizeArray = Yaml.parse str

        bs |> List.ofSeq

[<AutoOpen>]
module Misc =
    let private datesInYear year =
        let startDate =
            let d = DateTime(year, 1, 1)

            if d.DayOfWeek = DayOfWeek.Sunday then
                d
            else
                let toSunday = d.DayOfWeek |> float
                d.AddDays(-toSunday)

        let endDate =
            let d = DateTime(year, 12, 31)

            if d.DayOfWeek = DayOfWeek.Saturday then
                d
            else
                let toSaturday = DayOfWeek.Saturday - d.DayOfWeek |> float
                d.AddDays(toSaturday)

        printfn "startDate: %A, endDate: %A" startDate endDate

        List.unfold
            (fun date ->
                if date > endDate then
                    None
                else
                    Some(date, date.AddDays(1.0)))
            startDate

    let private generateYearLink baseUrl (className: string) year =
        Fumi.Html.a [
            Fumi.Html.Attr.className className
            Fumi.Html.Attr.href $"{baseUrl}/{year}.html"
            Fumi.Html.span [ Fumi.Html.text (string year) ]
        ]

    let private generateCalendar
        (year: int)
        (prevYear: int option)
        (nextYear: int option)
        basePath
        stats
        (logs: Booklog list)
        =
        let dateMap =
            logs
            |> List.map (_.date >> DateTime.Parse)
            |> List.groupBy id
            |> List.map (fun (d, logs) -> d, logs |> List.length)
            |> Map.ofList

        let days = datesInYear year |> List.groupBy _.DayOfWeek
        let empty = Fumi.Html.th []

        let header =
            days
            |> List.head
            |> snd
            |> List.map (fun d ->
                let startOfWeek = d
                let endOfWeek = d.AddDays(6)

                if startOfWeek.Day = 1 then
                    startOfWeek |> DateTime.toShortMonthName
                else if endOfWeek.Year <> year then
                    ""
                else if startOfWeek.Month <> endOfWeek.Month then
                    endOfWeek |> DateTime.toShortMonthName
                else
                    "")
            |> List.map (fun month -> Fumi.Html.th [ Fumi.Html.span [ Fumi.Html.text month ] ])

        let calendar =
            days
            |> List.map (fun (dow, dates) ->
                let dowCell =
                    match dow with
                    | DayOfWeek.Monday
                    | DayOfWeek.Wednesday
                    | DayOfWeek.Friday ->
                        Fumi.Html.td [
                            Fumi.Html.Attr.className "dow"
                            Fumi.Html.span [ Fumi.Html.text (dow |> DateTime.toShortDayName) ]
                        ]
                    | _ -> Fumi.Html.td []

                let dowRows =
                    dates
                    |> List.map (fun d ->
                        let cls, anchor =
                            match Map.tryFind d dateMap with
                            | Some count ->
                                let date = d |> DateTime.toRFC3339Date

                                "log",
                                [
                                    Fumi.Html.a [
                                        Fumi.Html.Attr.href $"#{date}-{count}"
                                        Fumi.Html.Attr.title $"{date} ({count})"
                                    ]
                                ]
                            | None -> if d.Year <> year then "other-year", [] else "no-log", []

                        Fumi.Html.td [ Fumi.Html.Attr.className cls; yield! anchor ])

                Fumi.Html.tr [ dowCell; yield! dowRows ])

        let generateYearLinkOf className =
            function
            | Some year -> generateYearLink basePath className year
            | None -> Fumi.Html.span []

        Fumi.Html.div [
            Fumi.Html.Attr.className "calendar-layout block"
            Fumi.Html.div [
                Fumi.Html.Attr.className "calendar-navigation is-flex is-align-items-center"
                Fumi.Html.div [
                    Fumi.Html.Attr.className "calendar-year-link has-text-left is-size-7"
                    prevYear |> generateYearLinkOf "prev"
                ]
                Fumi.Html.div [ Fumi.Html.Attr.className "calendar-streak has-text-centered mx-2"; stats ]
                Fumi.Html.div [
                    Fumi.Html.Attr.className "calendar-year-link has-text-right is-size-7"
                    nextYear |> generateYearLinkOf "next"
                ]
            ]
            Fumi.Html.div [
                Fumi.Html.Attr.className "calendar-container"
                Fumi.Html.table [
                    Fumi.Html.Attr.className "calendar"
                    Fumi.Html.thead [ Fumi.Html.tr (empty :: header) ]
                    Fumi.Html.tbody calendar
                ]
            ]
        ]

    let private (|Int|_|) (str: string) =
        match System.Int32.TryParse str with
        | true, int -> Some int
        | _ -> None

    let private romanMap = Map [ 'i', 1; 'v', 5; 'x', 10 ]

    let private toInt x =
        x
        |> Char.ToLower
        |> romanMap.TryFind
        |> function
            | Some v -> v
            | None -> 0

    let private romanToArabic (roman: string) =
        let roman = roman |> _.Trim()

        roman
        |> Seq.map toInt
        |> Seq.pairwise
        |> Seq.fold (fun acc (v1, v2) -> if v1 < v2 then acc - v1 else acc + v1) 0
        |> (+) (Seq.last roman |> toInt)

    let private (|Roman|_|) (str: string) =
        match romanToArabic str with
        | 0 -> None
        | i -> Some i

    let readPages (pages: string) =
        pages
        |> _.Split([| ',' |])
        |> Seq.map _.Split([| '~' |])
        |> Seq.map (function
            | [| Int s; Int e |] -> e - s + 1
            | [| Int _ |] -> 1
            | [| Roman s; Roman e |] -> e - s + 1
            | [| Roman _ |] -> 1
            | _ -> 0)
        |> Seq.sum

    let private getMaxPagesRead (booklogs: Booklog list) =
        booklogs |> List.map (_.pages >> readPages) |> List.max

    let private getStreakSummary (booklogs: Booklog list) =
        let current, longest =
            booklogs
            |> List.map (_.date >> DateTime.Parse)
            |> List.groupBy id
            |> List.map fst
            |> List.sortBy id
            |> List.fold
                (fun (current, longest) dt ->
                    let current =
                        match current with
                        | Some current when dt = current.endDate.AddDays(1) ->
                            { current with
                                endDate = dt
                                count = current.count + 1
                            }
                        | Some _
                        | None ->
                            {
                                startDate = dt
                                endDate = dt
                                count = 1
                            }

                    let longest =
                        match longest with
                        | Some longest -> if current.count > longest.count then current else longest
                        | None -> current

                    Some current, Some longest)
                (None, None)

        let maxPagesRead = getMaxPagesRead booklogs

        {
            longest = longest
            current = current
            maxPagesRead = maxPagesRead
        }

    let generateBooklogStats (booklogs: Booklog list) =
        let {
                longest = longest
                current = current
                maxPagesRead = maxPagesRead
            } =
            booklogs |> getStreakSummary

        let current, longest =
            match current, longest with
            | Some current, Some longest -> current.count, longest.count
            | _ -> 0, 0 // NOTE: Neither current nor longest will ever be None individually.

        Fumi.Html.div [
            Fumi.Html.Attr.className "streak"
            Fumi.Html.text $"current: {current}, longest: {longest}, max pages read: {maxPagesRead}"
        ]

    let private generateLink (href: 'T -> string) (children: 'T -> Fumi.HtmlProperty list) (x: 'T) =
        Fumi.Html.a [ Fumi.Html.Attr.href (href x); yield! children x ]

    let private generateLinks (className: string) (href: 'T -> string) (children: 'T -> Fumi.HtmlProperty list) pages =
        let links =
            pages |> List.map (fun x -> Fumi.Html.li [ generateLink href children x ])

        Fumi.Html.ul [ Fumi.Html.Attr.className className; yield! links ]

    let generateBooklogLinks baseUrl years =
        generateLinks
            "booklog-links"
            (fun year -> $"{baseUrl}/{year}.html")
            (fun year -> [ Fumi.Html.text (string year) ])
            years

    let bookIdLink (baseUrl: string) (book: Book) = $"{baseUrl}/{book.id}.html"
    let bookTitleText (book: Book) = [ Fumi.Html.text book.bookTitle ]

    let private generateBookLink baseUrl (book: Book) =
        generateLink (bookIdLink baseUrl) bookTitleText book

    let private tryGetDateRange (logs: Booklog list) =
        match logs with
        | [] -> None
        | _ ->
            let startDate, endDate =
                logs
                |> List.map (_.date >> DateTime.Parse)
                |> List.fold (fun (minD, maxD) d -> min d minD, max d maxD) (DateTime.MaxValue, DateTime.MinValue)
                |> fun (startDate, endDate) -> DateTime.toRFC3339Date startDate, DateTime.toRFC3339Date endDate

            Some(startDate, endDate)

    let generateBookLinks baseUrl (booklogsByTitle: Map<string, Booklog list>) (books: Book list) =
        let links =
            books
            |> List.map (fun (book: Book) ->
                let rangeText =
                    booklogsByTitle
                    |> Map.tryFind book.bookTitle
                    |> Option.bind tryGetDateRange
                    |> Option.map (fun (s, e) -> $"{s}〜{e}")

                let dateRange =
                    rangeText
                    |> Option.map (fun text ->
                        Fumi.Html.span [ Fumi.Html.Attr.className "content is-small"; Fumi.Html.text text ])
                    |> Option.toList

                Fumi.Html.li [
                    Fumi.Html.Attr.className "book-link"
                    generateBookLink baseUrl book
                    yield! dateRange
                ])

        Fumi.Html.ul [ Fumi.Html.Attr.className "book-links"; yield! links ]

    let generateBooklogNotes (notes: string option) =
        notes
        |> function
            | Some notes -> Fumi.Html.p [ Fumi.Html.raw (Parser.parseMarkdown notes) ]
            | None -> Fumi.Html.p []

    let private countReadPages (pages: string) =
        pages
        |> readPages
        |> function
            | 0 -> ""
            | i -> $", pages read: {i}"

    type BooklogDef =
        {
            priority: string
            basePath: string
            links: Fumi.HtmlProperty list
            books: Map<string, Book>
            year: int
            prevYear: int option
            nextYear: int option
            stats: Fumi.HtmlProperty
            index: bool
        }

    let private booklogJumpLinks =
        Fumi.Html.nav [
            Fumi.Html.Attr.className "block is-size-7"
            Fumi.Html.Attr.custom "aria-label" "Booklog lists"
            Fumi.Html.a [
                Fumi.Html.Attr.className "is-inline-block py-2 mr-4"
                Fumi.Html.Attr.href "#booklog-years"
                Fumi.Html.text "Years ↓"
            ]
            Fumi.Html.a [
                Fumi.Html.Attr.className "is-inline-block py-2"
                Fumi.Html.Attr.href "#booklog-books"
                Fumi.Html.text "Books ↓"
            ]
        ]

    let private withBooklogNavigation (content: Fumi.HtmlProperty list) =
        [
            Fumi.Html.div [
                Fumi.Html.Attr.custom "id" "booklog-top"
                Fumi.Html.Attr.className "booklog-page"
                yield! content
                Fumi.Html.div [ Fumi.Html.Attr.custom "id" "booklog-bottom" ]
                Fumi.Html.nav [
                    Fumi.Html.Attr.className "booklog-navigation container"
                    Fumi.Html.Attr.custom "aria-label" "Booklog navigation"
                    Fumi.Html.div [
                        Fumi.Html.Attr.className "section is-flex is-justify-content-flex-end"
                        Fumi.Html.a [
                            Fumi.Html.Attr.className "button"
                            Fumi.Html.Attr.href "#booklog-top"
                            Fumi.Html.Attr.custom "aria-label" "Go to top"
                            Fumi.Html.Attr.title "Go to top"
                            Fumi.Html.text "↑"
                        ]
                        Fumi.Html.a [
                            Fumi.Html.Attr.className "button"
                            Fumi.Html.Attr.href "#booklog-bottom"
                            Fumi.Html.Attr.custom "aria-label" "Go to bottom"
                            Fumi.Html.Attr.title "Go to bottom"
                            Fumi.Html.text "↓"
                        ]
                    ]
                ]
            ]
        ]

    let private generateBooklogList (def: BooklogDef) (logs: Booklog list) =
        let header =
            Fumi.Html.h1 [ Fumi.Html.Attr.className "title"; Fumi.Html.text $"Booklog {def.year}" ]

        let booklogCalendar =
            generateCalendar def.year def.prevYear def.nextYear def.basePath def.stats logs

        let booklogRows =
            logs
            |> List.groupBy _.date
            |> List.map (fun (_, logs) -> logs |> List.mapi (fun i log -> i, log))
            |> List.concat
            |> List.rev
            |> List.map (fun (i, log) ->
                let notes = log.notes |> generateBooklogNotes
                let book = Map.tryFind log.bookTitle def.books

                Fumi.Html.div [
                    Fumi.Html.Attr.className "block"
                    Fumi.Html.p [
                        Fumi.Html.Attr.custom "id" $"{log.date}-{i + 1}"
                        Fumi.Html.Attr.className "title is-4"
                        Fumi.Html.text log.date
                    ]
                    Fumi.Html.p [
                        Fumi.Html.Attr.className "subtitle content is-small"
                        match book with
                        | Some book -> book |> generateBookLink def.basePath
                        | None -> Fumi.Html.text log.bookTitle
                        Fumi.Html.text ", read count: "
                        Fumi.Html.text (
                            let rc =
                                log.readCount
                                |> function
                                    | Some rc -> rc
                                    | None -> 1

                            book
                            |> function
                                | Some book -> book.previouslyRead
                                | _ -> None
                            |> function
                                | Some pr when pr -> $"n+{rc}"
                                | _ -> $"{rc}"
                        )
                        Fumi.Html.text ", page: "
                        Fumi.Html.text log.pages
                        log.pages |> countReadPages |> Fumi.Html.text
                    ]
                    notes
                ])

        let booksOfYear =
            logs
            |> List.map _.bookTitle
            |> List.distinct
            |> List.choose (fun bookTitle -> Map.tryFind bookTitle def.books)

        let booklogsByTitleInYear = logs |> List.groupBy _.bookTitle |> Map.ofList

        let booksOfYearLinks =
            booksOfYear |> generateBookLinks def.basePath booklogsByTitleInYear

        [
            header
            Fumi.Html.div [
                Fumi.Html.Attr.className "section"
                booklogCalendar
                booklogJumpLinks
                Fumi.Html.div booklogRows
            ]
            Fumi.Html.h2 [ Fumi.Html.text $"Books of %d{def.year} (%d{booksOfYear |> List.length})" ]
            booksOfYearLinks
        ]
        @ def.links
        |> withBooklogNavigation

    let private generateBooklogSummary (links: Fumi.HtmlProperty list) (book: Book) (logs: Booklog list) =
        let header =
            Fumi.Html.h1 [
                Fumi.Html.Attr.className "title"
                Fumi.Html.text $"Booklog - {book.bookTitle}"
            ]

        let bookAuthor =
            Fumi.Html.p [ Fumi.Html.Attr.className "subtitle"; Fumi.Html.text book.bookAuthor ]

        let booklogRows =
            logs
            |> List.map (fun log ->
                Fumi.Html.div [
                    Fumi.Html.Attr.className "block"
                    log.notes |> generateBooklogNotes
                    Fumi.Html.p [
                        Fumi.Html.Attr.className "content is-small booklog-info"
                        Fumi.Html.text log.date
                        Fumi.Html.text ", read count: "
                        Fumi.Html.text (
                            let rc =
                                log.readCount
                                |> function
                                    | Some rc -> rc
                                    | None -> 1

                            book.previouslyRead
                            |> function
                                | Some pr when pr -> $"n+{rc}"
                                | _ -> $"{rc}"
                        )
                        Fumi.Html.text ", page: "
                        Fumi.Html.text log.pages
                        log.pages |> countReadPages |> Fumi.Html.text
                    ]
                ])


        [
            header
            bookAuthor
            Fumi.Html.div [
                Fumi.Html.Attr.className "section"
                booklogJumpLinks
                Fumi.Html.div booklogRows
            ]
        ]
        @ links
        |> withBooklogNavigation

    let groupBooklogsByYear (booklogs: Booklog list) =
        let minYear = booklogs |> List.map (_.date >> DateTime.Parse >> _.Year) |> List.min

        let booklogPerYear =
            booklogs |> List.groupBy (_.date >> DateTime.Parse >> _.Year) |> Map.ofList

        minYear, booklogPerYear

    let groupBooklogsByTitle (booklogs: Booklog list) =
        booklogs |> List.groupBy _.bookTitle |> Map.ofList

    let getBookMap (books: Book list) =
        books |> List.map (fun book -> book.bookTitle, book) |> Map.ofList

    let inline private parseBooklog<'D, 'T
        when 'D: (member basePath: string) and 'D: (member priority: string) and 'T: (member date: string)>
        (conf: FrameConfiguration)
        (def: 'D)
        (getId: 'D -> string)
        (generate: 'D -> 'T list -> Fumi.HtmlProperty list)
        (primary: 'D -> bool)
        (booklogs: 'T list)
        =
        let id = getId def

        let conf =
            if primary def then
                { conf with
                    title = $"%s{conf.title} - %s{id}"
                    pagefindSection = Some "booklog"
                    url = $"%s{conf.url}%s{def.basePath}.html"
                }
            else
                { conf with
                    title = $"%s{conf.title} - %s{id}"
                    pagefindSection = Some "booklog"
                    url = $"%s{conf.url}%s{def.basePath}/%s{id}.html"
                }

        let content =
            booklogs |> generate def |> HtmlFrame.frame conf |> Fumi.Html.serialize

        let lastmod = booklogs |> List.maxBy _.date |> _.date

        let loc: Xml.SiteLocation =
            {
                loc = sourceToSitemap def.basePath $"%s{id}.html"
                lastmod = lastmod
                priority = def.priority
            }

        content, loc, id

    let generateYearlyBooklogContent (conf: FrameConfiguration) (def: BooklogDef) (booklogs: Booklog list) =
        parseBooklog
            conf
            def
            (fun def -> def.year |> string)
            (fun def -> generateBooklogList def)
            (fun def -> def.index)
            booklogs

    type BookDef =
        {
            priority: string
            basePath: string
            links: Fumi.HtmlProperty list
            book: Book
        }

    let generateBooklogSummaryContent (conf: FrameConfiguration) (def: BookDef) (booklogs: Booklog list) =
        parseBooklog
            conf
            def
            (fun def -> def.book.id)
            (fun def -> generateBooklogSummary def.links def.book)
            (fun _ -> false)
            booklogs

    let private markdownReadCount (book: Book) (log: Booklog) =
        let readCount = log.readCount |> Option.defaultValue 1

        match book.previouslyRead with
        | Some true -> $"n+%d{readCount}"
        | _ -> string readCount

    let private markdownPageInfo (log: Booklog) =
        let pagesRead = readPages log.pages

        if pagesRead > 0 then
            $"%s{log.pages} (pages read: %d{pagesRead})"
        else
            log.pages

    let generateBooklogSummaryMarkdown (book: Book) (booklogs: Booklog list) =
        let entries =
            booklogs
            |> List.map (fun log ->
                let notes =
                    match log.notes with
                    | Some notes when notes.Trim() <> "" -> [ ""; notes.Trim() ]
                    | _ -> []

                [
                    $"## %s{log.date}"
                    ""
                    $"- Read count: %s{markdownReadCount book log}"
                    $"- Pages: %s{markdownPageInfo log}"
                ]
                @ notes
                |> String.concat "\n")

        [
            $"# Booklog - %s{book.bookTitle}"
            ""
            $"Author: %s{book.bookAuthor}"
            ""
            entries |> String.concat "\n\n"
        ]
        |> String.concat "\n"
        |> fun content -> content + "\n"
