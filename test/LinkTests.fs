module LinkTests

open System
open System.IO
open System.Threading.Tasks
open Expecto
open Microsoft.Playwright
open TestHelpers

let private handlerScriptsAreInsideHead =
    test "Injected handler scripts render inside the head" {
        for path in [ "archives.html"; "tags.html"; "tags/markdown.html" ] do
            let html = File.ReadAllText(Path.Combine(outputRoot, path))
            let headStart = html.IndexOf("<head>", StringComparison.OrdinalIgnoreCase)
            let handlerScript = html.IndexOf("/js/handler.js", StringComparison.Ordinal)

            let headEnd =
                if headStart < 0 then
                    -1
                else
                    html.IndexOf("</head>", headStart, StringComparison.OrdinalIgnoreCase)

            (headStart >= 0 && handlerScript > headStart && handlerScript < headEnd)
            |> Expecto.Flip.Expect.equal $"The handler script should be inside the head of %s{path}" true
    }

let private internalLinks =
    testTask "Generated internal links resolve to pages and fragment targets" {
        use! (server: DevServer) = DevServer.StartAsync()
        use! (browser: TestBrowser) = TestBrowser.StartAsync()
        let page = browser.Page
        let baseUrl = server.BaseUrl

        let outputRoot = server.OutputRoot

        let origin = (Uri baseUrl).GetLeftPart(UriPartial.Authority)
        let root = server.Root + "/"
        let failures = ResizeArray<string>()

        let fragments =
            Collections.Generic.Dictionary<string, ResizeArray<string * string>>()

        let paths =
            Directory.GetFiles(outputRoot, "*.html", SearchOption.AllDirectories)
            |> Array.map (fun path -> Path.GetRelativePath(outputRoot, path).Replace('\\', '/'))
            |> Array.sort

        Expect.isNonEmpty paths "Generated HTML pages should exist"

        let mutable checkedLinks = 0

        for path in paths do
            let sourceUrl = $"%s{baseUrl}/%s{path}"
            let! response = page.GotoAndCheck sourceUrl

            match response with
            | Error message -> failtest message
            | Ok _ -> ()

            if path = "pages/sampla-page.html" then
                let! pageTitle = page.TitleAsync()

                pageTitle
                |> Expecto.Flip.Expect.equal
                    "The document title should contain plain text from front matter"
                    "Blog Fable - Sample page code sample - subtitle"

                let! titleCodeCount = page.Locator("h1.title code").CountAsync()

                titleCodeCount
                |> Expecto.Flip.Expect.equal "The page title should preserve inline code" 1

                let! subtitleClass = page.Locator("p.subtitle").GetAttributeAsync "class"

                Expect.equal
                    (Some "subtitle is-4")
                    (Option.ofObj subtitleClass)
                    "The page subtitle should keep its Bulma classes"

                let! subtitleEmphasisCount = page.Locator("p.subtitle em").CountAsync()

                subtitleEmphasisCount
                |> Expecto.Flip.Expect.equal "The page subtitle should preserve emphasis" 1

                let! tagCount =
                    page.Locator(".tags a.tag.is-medium[data-pagefind-filter='tag']").CountAsync()

                tagCount
                |> Expecto.Flip.Expect.equal "The page should keep its Pagefind tag links" 2

                let! description =
                    page.Locator("head > meta[name='description']").GetAttributeAsync "content"

                Option.ofObj description
                |> Expecto.Flip.Expect.equal
                    "The page should keep its generated description"
                    (Some
                        "Posts have front matter. The front matter feature is same as post&#39;s one. The front matter for this post is as fol...")

            if path = "posts/2023-03-01-sample-post.html" then
                let! previousClass = page.Locator("a.prev.button").GetAttributeAsync "class"

                Expect.equal (Some "prev button") (Option.ofObj previousClass) "Previous post button classes"

                let! previousTitle = page.Locator("a.prev.button").GetAttributeAsync "title"

                previousTitle
                |> Option.ofObj
                |> Expecto.Flip.Expect.equal
                    "The previous post title should preserve its inline code markup"
                    (Some "2023-02-01 About Markdown parser <code>code sample</code>")

                let! nextClass = page.Locator("a.next.button").GetAttributeAsync "class"

                Expect.equal (Some "next button") (Option.ofObj nextClass) "Next post button classes"

                let! description =
                    page.Locator("head > meta[name='description']").GetAttributeAsync "content"

                Option.ofObj description
                |> Expecto.Flip.Expect.equal
                    "The post should keep its generated description"
                    (Some
                        "Posts have front matter. Front matter written in YAML. The front matter for this post is as follows. ---title: Sample...")

            if path = "booklogs/2024.html" then
                let! emphasisCount = page.Locator(".booklog-page p em strong").CountAsync()

                emphasisCount
                |> Expecto.Flip.Expect.equal "Booklog notes should preserve nested emphasis" 1

                let! inlineCodeCount = page.Locator(".booklog-page p code").CountAsync()

                inlineCodeCount
                |> Expecto.Flip.Expect.equal "Booklog notes should preserve inline code" 2

                let! strongCount = page.Locator(".booklog-page p strong").CountAsync()

                strongCount
                |> Expecto.Flip.Expect.equal "Booklog notes should preserve strong text" 2

                let! noteLinkCount =
                    page
                        .Locator("a[href='/blog-fable/posts/2023-03-01-sample-post.html'][title='sample post']")
                        .CountAsync()

                noteLinkCount
                |> Expecto.Flip.Expect.equal "Booklog notes should preserve Markdown link title and destination" 1

                let! fencedCodeCount =
                    page.Locator(".booklog-page pre > code.language-plaintext").CountAsync()

                fencedCodeCount
                |> Expecto.Flip.Expect.equal "Booklog notes should preserve fenced code" 1

                let! nestedListCount = page.Locator(".booklog-page ul > li > ol > li").CountAsync()

                nestedListCount
                |> Expecto.Flip.Expect.equal "Booklog notes should preserve nested lists" 1

                let! blockquoteCount = page.Locator(".booklog-page blockquote").CountAsync()

                blockquoteCount
                |> Expecto.Flip.Expect.equal "Booklog notes should preserve blockquotes" 1

            let! anchors = page.Locator("a[href]").AllAsync()

            let! (hrefs: (string | null) array) =
                anchors
                |> Seq.map (fun (anchor: ILocator) -> anchor.GetAttributeAsync("href"))
                |> Task.WhenAll

            for href in hrefs |> Array.choose Option.ofObj do
                match Uri.TryCreate(Uri sourceUrl, href) with
                | true, NonNull target when
                    target.GetLeftPart(UriPartial.Authority) = origin
                    && (target.AbsolutePath = server.Root
                        || target.AbsolutePath.StartsWith(root, StringComparison.Ordinal))
                    ->
                    checkedLinks <- checkedLinks + 1

                    let relative =
                        if target.AbsolutePath = server.Root then
                            ""
                        else
                            Uri.UnescapeDataString(target.AbsolutePath.Substring(root.Length))
                        |> fun relative -> if relative = "" then "index.html" else relative

                    let filePath =
                        Path.GetFullPath(Path.Combine(outputRoot, relative.Replace('/', Path.DirectorySeparatorChar)))

                    if
                        filePath.StartsWith(
                            outputRoot + string Path.DirectorySeparatorChar,
                            StringComparison.OrdinalIgnoreCase
                        )
                        && File.Exists filePath
                    then
                        if target.Fragment.Length > 1 then
                            let fragment = Uri.UnescapeDataString(target.Fragment.Substring 1)

                            match fragments.TryGetValue relative with
                            | true, targets -> targets.Add(path, fragment)
                            | false, _ -> fragments.Add(relative, ResizeArray [ (path, fragment) ])
                    else
                        failures.Add $"%s{path}: %s{href} does not resolve to a generated file"
                | _ -> ()

        Expect.isGreaterThan checkedLinks 0 "Generated pages should contain internal links"
        Expect.isGreaterThan fragments.Count 0 "Generated pages should contain links to fragments"

        for KeyValue(path, targets) in fragments do
            let! response = page.GotoAndCheck $"%s{baseUrl}/%s{path}"

            match response with
            | Error message -> failtest message
            | Ok _ -> ()

            let! elements = page.Locator("[id], a[name]").AllAsync()

            let! (ids: (string | null) array) =
                elements
                |> Seq.map (fun (element: ILocator) -> element.GetAttributeAsync("id"))
                |> Task.WhenAll

            let! (names: (string | null) array) =
                elements
                |> Seq.map (fun (element: ILocator) -> element.GetAttributeAsync("name"))
                |> Task.WhenAll

            let availableTargets = Seq.append ids names |> Seq.choose Option.ofObj |> Set.ofSeq

            for source, fragment in targets |> Seq.distinct do
                if not (Set.contains fragment availableTargets) then
                    failures.Add $"%s{source}: %s{path}#%s{fragment} has no matching fragment target"

        let! tagResponse = page.GotoAndCheck $"%s{baseUrl}/tags/markdown.html"

        match tagResponse with
        | Error message -> failtest message
        | Ok _ -> ()

        let titleLink =
            page.Locator $"a[href='%s{server.Root}/posts/2023-02-01-about-markdown-parser.html']"

        let! titleLinkCount = titleLink.CountAsync()

        titleLinkCount
        |> Expecto.Flip.Expect.equal "The Markdown tag page should contain the post title link" 1

        let! inlineCodeCount = titleLink.Locator("code").CountAsync()

        inlineCodeCount
        |> Expecto.Flip.Expect.equal "The post title should preserve its inline code markup" 1

        let! inlineCodeText = titleLink.Locator("code").InnerTextAsync()

        inlineCodeText
        |> Expecto.Flip.Expect.equal "The inline code should preserve the title text" "code sample"

        let! response = page.GotoAndCheck $"%s{baseUrl}/404.html"

        match response with
        | Error message -> failtest message
        | Ok _ -> ()

        let navigation = page.Locator "nav.tabs"

        let! titleLinkCount =
            navigation.Locator("a[href='/blog-fable/index.html'][title='Blog Fable']").CountAsync()

        Expect.equal 1 titleLinkCount "The frame should render the titled home link"

        let! archivesLinkCount =
            navigation.Locator("a[href='/blog-fable/archives.html'][title='Archives']").CountAsync()

        Expect.equal 1 archivesLinkCount "The frame should render the archives link"

        let! searchConfigCount = navigation.Locator("pagefind-config").CountAsync()
        Expect.equal 1 searchConfigCount "The frame should render the Pagefind configuration"

        let! searchBaseUrl =
            navigation.Locator("pagefind-config").GetAttributeAsync "base-url"

        Expect.equal
            (Some "/blog-fable/")
            (Option.ofObj searchBaseUrl)
            "The Pagefind base URL should match the site root"

        let! tagFilterCount =
            navigation.Locator("pagefind-filter-dropdown[filter='tag']").CountAsync()

        Expect.equal 1 tagFilterCount "The frame should render the tag filter"

        let! description =
            page.Locator("head > meta[name='description']").GetAttributeAsync "content"

        Expect.equal
            (Some "A small Fable app project to generate static pages")
            (Option.ofObj description)
            "The 404 page should keep the configured description"

        if failures.Count > 0 then
            failtestf "Broken internal links:\n%s" (String.concat "\n" failures)
    }

let tests = testList "Links" [ handlerScriptsAreInsideHead; internalLinks ]
