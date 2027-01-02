module Fumi.Tests.MarkdownTests

open Expecto
open Expecto.Flip
open Fumi

[<Tests>]
let tests =
    testList "Inline Markdown parsing" [
        test "empty input produces no inline nodes" {
            Markdown.Parser.parseInline ""
            |> Expect.equal "Empty input should produce no inline nodes" []
        }
        test "plain text is preserved" {
            Markdown.Parser.parseInline "plain text"
            |> Expect.equal "Plain input should remain one text node" [ Markdown.Inline.Text "plain text" ]
        }
        test "single-backtick code spans preserve surrounding text" {
            Markdown.Parser.parseInline "Use `code` here"
            |> Expect.equal "Code spans should be represented separately from surrounding text" [
                Markdown.Inline.Text "Use "
                Markdown.Inline.CodeSpan "code"
                Markdown.Inline.Text " here"
            ]
        }
        test "asterisks delimit simple emphasis" {
            Markdown.Parser.parseInline "A *subtitle* here"
            |> Expect.equal "Asterisk emphasis should retain its content" [
                Markdown.Inline.Text "A "
                Markdown.Inline.Emphasis [ Markdown.Inline.Text "subtitle" ]
                Markdown.Inline.Text " here"
            ]
        }
        test "double emphasis delimiters parse strong text" {
            Markdown.Parser.parseInline "A **strong** and __also strong__"
            |> Expect.equal "Double asterisks and underscores should produce strong nodes" [
                Markdown.Inline.Text "A "
                Markdown.Inline.Strong [ Markdown.Inline.Text "strong" ]
                Markdown.Inline.Text " and "
                Markdown.Inline.Strong [ Markdown.Inline.Text "also strong" ]
            ]
        }
        test "underscores delimit emphasis without parsing identifier underscores" {
            Markdown.Parser.parseInline "_subtitle_ and some_name"
            |> Expect.equal "Underscore emphasis should parse without changing identifier text" [
                Markdown.Inline.Emphasis [ Markdown.Inline.Text "subtitle" ]
                Markdown.Inline.Text " and some_name"
            ]
        }
        test "links preserve destinations, titles, and nested label markup" {
            Markdown.Parser.parseInline "Visit [sample *post*](/posts/sample.md \"sample title\") now"
            |> Expect.equal "A link should retain its destination, title, and inline label" [
                Markdown.Inline.Text "Visit "
                Markdown.Inline.Link(
                    "/posts/sample.md",
                    Some "sample title",
                    [
                        Markdown.Inline.Text "sample "
                        Markdown.Inline.Emphasis [ Markdown.Inline.Text "post" ]
                    ]
                )
                Markdown.Inline.Text " now"
            ]
        }
        test "link titles require matching quotes" {
            Markdown.Parser.parseInline "[post](/post.md 'sample title')"
            |> Expect.equal "Single-quoted link titles should be parsed" [
                Markdown.Inline.Link("/post.md", Some "sample title", [ Markdown.Inline.Text "post" ])
            ]

            Markdown.Parser.parseInline "[post](/post.md unquoted title)"
            |> Expect.equal "An unquoted link title should leave the Markdown source as literal text" [
                Markdown.Inline.Text "[post](/post.md unquoted title)"
            ]

            Markdown.Parser.parseInline "[post](/post.md \"sample title')"
            |> Expect.equal
                "A link title with mismatched quote delimiters should leave the Markdown source as literal text"
                [ Markdown.Inline.Text "[post](/post.md \"sample title')" ]
        }
        test "emphasis can contain nested emphasis and code spans" {
            Markdown.Parser.parseInline "*outer _inner_ and `code`*"
            |> Expect.equal "Nested inline syntax should remain structured inside emphasis" [
                Markdown.Inline.Emphasis [
                    Markdown.Inline.Text "outer "
                    Markdown.Inline.Emphasis [ Markdown.Inline.Text "inner" ]
                    Markdown.Inline.Text " and "
                    Markdown.Inline.CodeSpan "code"
                ]
            ]
        }
        test "unmatched delimiters remain literal text" {
            Markdown.Parser.parseInline "Open `code and *emphasis"
            |> Expect.equal "Unmatched delimiters should remain visible" [
                Markdown.Inline.Text "Open `code and *emphasis"
            ]
        }
        test "escaped emphasis delimiters remain literal text" {
            Markdown.Parser.parseInline "\\*literal\\*"
            |> Expect.equal "Escaped emphasis delimiters should remain unchanged" [
                Markdown.Inline.Text "\\*literal\\*"
            ]
        }
        test "unsupported inline delimiters remain literal text" {
            Markdown.Parser.parseInline "~~deleted~~"
            |> Expect.equal "Unsupported inline syntax should remain literal text" [
                Markdown.Inline.Text "~~deleted~~"
            ]
        }
        test "inline HTML rendering escapes text and emits supported elements" {
            [
                Markdown.Inline.Text "plain & <text>"
                Markdown.Inline.CodeSpan "code & <tag>"
                Markdown.Inline.Emphasis [ Markdown.Inline.Text "subtitle" ]
                Markdown.Inline.Strong [ Markdown.Inline.Text "bold" ]
            ]
            |> Markdown.Html.renderInline
            |> Fumi.Html.serialize
            |> Expect.equal
                "Inline nodes should serialize as escaped text, code, and emphasis"
                "plain &amp; &lt;text&gt;<code>code &amp; &lt;tag&gt;</code><em>subtitle</em><strong>bold</strong>"
        }
        test "link rendering escapes attributes and preserves nested inline content" {
            Markdown.Parser.parseInline "[sample *post*](/post?a=1&b=2 \"sample & title\")"
            |> Markdown.Html.renderInline
            |> Fumi.Html.serialize
            |> Expect.equal
                "Link rendering should escape attributes and render nested content"
                "<a href=\"/post?a=1&amp;b=2\" title=\"sample &amp; title\">sample <em>post</em></a>"
        }
        test "HTML rendering supports nested inline nodes" {
            [
                Markdown.Inline.Emphasis [
                    Markdown.Inline.Text "outer "
                    Markdown.Inline.Emphasis [ Markdown.Inline.Text "inner" ]
                    Markdown.Inline.Text " and "
                    Markdown.Inline.CodeSpan "code"
                ]
            ]
            |> Markdown.Html.renderInline
            |> Fumi.Html.serialize
            |> Expect.equal
                "Nested inline nodes should serialize recursively"
                "<em>outer <em>inner</em> and <code>code</code></em>"
        }
        test "plain-text projection removes inline syntax while preserving content" {
            [
                Markdown.Inline.Text "plain & <text>"
                Markdown.Inline.CodeSpan "code"
                Markdown.Inline.Emphasis [ Markdown.Inline.Text "subtitle" ]
                Markdown.Inline.Strong [ Markdown.Inline.Text "bold" ]
                Markdown.Inline.Link("/sample.md", Some "title", [ Markdown.Inline.Text "label" ])
            ]
            |> Markdown.PlainText.fromInline
            |> Expect.equal
                "Plain-text titles should keep content without Markdown syntax or link destinations"
                "plain & <text>codesubtitleboldlabel"
        }
        test "plain-text projection recursively preserves nested inline content" {
            [
                Markdown.Inline.Emphasis [
                    Markdown.Inline.Text "outer "
                    Markdown.Inline.Emphasis [ Markdown.Inline.Text "inner" ]
                    Markdown.Inline.Text " and "
                    Markdown.Inline.CodeSpan "code"
                ]
            ]
            |> Markdown.PlainText.fromInline
            |> Expect.equal "Nested inline nodes should preserve their text" "outer inner and code"
        }
    ]
