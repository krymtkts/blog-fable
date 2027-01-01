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
        test "underscores delimit emphasis without parsing identifier underscores" {
            Markdown.Parser.parseInline "_subtitle_ and some_name"
            |> Expect.equal "Underscore emphasis should parse without changing identifier text" [
                Markdown.Inline.Emphasis [ Markdown.Inline.Text "subtitle" ]
                Markdown.Inline.Text " and some_name"
            ]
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
        test "escaped and unsupported emphasis delimiters remain literal text" {
            Markdown.Parser.parseInline "\\*literal\\* and **strong**"
            |> Expect.equal "Escaped and double emphasis delimiters should not be parsed" [
                Markdown.Inline.Text "\\*literal\\* and **strong**"
            ]
        }
    ]
