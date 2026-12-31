module Fumi.Tests.HtmlTests

open Expecto
open Expecto.Flip
open Fumi

[<Tests>]
let tests =
    testList "HTML serialization" [
        test "empty node list serializes to empty output" {
            Html.serialize []
            |> Expect.equal "Empty node list should produce empty output" ""
        }
        test "plain text is preserved" {
            Html.serialize [ HtmlNode.Text "plain text" ]
            |> Expect.equal "Text should be preserved" "plain text"
        }
        test "text markup characters are escaped" {
            Html.serialize [ HtmlNode.Text "A & B < C > D" ]
            |> Expect.equal "Text markup characters should be escaped" "A &amp; B &lt; C &gt; D"
        }
        test "regular element serializes its tag and children" {
            Html.serialize [ HtmlNode.Element("p", [], [ HtmlNode.Text "hello" ]) ]
            |> Expect.equal "Regular elements should serialize their tag and children" "<p>hello</p>"
        }
        test "element attributes preserve order and escape values" {
            Html.serialize [
                HtmlNode.Element(
                    "a",
                    [
                        HtmlAttribute.Value("href", "/path?a=1&b=2")
                        HtmlAttribute.Value("title", "a < & \"quote\" >")
                    ],
                    [ HtmlNode.Text "link" ]
                )
            ]
            |> Expect.equal
                "Attribute order should be preserved and values escaped"
                "<a href=\"/path?a=1&amp;b=2\" title=\"a &lt; &amp; &quot;quote&quot; &gt;\">link</a>"
        }
        test "nested elements serialize in child order" {
            Html.serialize [
                HtmlNode.Element(
                    "div",
                    [ HtmlAttribute.Value("id", "root") ],
                    [
                        HtmlNode.Element("p", [], [ HtmlNode.Text "one" ])
                        HtmlNode.Element("p", [], [ HtmlNode.Text "two" ])
                    ]
                )
            ]
            |> Expect.equal
                "Nested elements should serialize recursively in child order"
                "<div id=\"root\"><p>one</p><p>two</p></div>"
        }
        test "void element serializes without a closing tag or slash" {
            Html.serialize [
                HtmlNode.VoidElement(
                    "input",
                    [
                        HtmlAttribute.Value("type", "checkbox")
                        HtmlAttribute.Boolean("checked", true)
                    ]
                )
            ]
            |> Expect.equal "Void elements should not have a closing tag or slash" "<input type=\"checkbox\" checked>"
        }
        test "false boolean attributes are omitted" {
            Html.serialize [
                HtmlNode.Element(
                    "button",
                    [
                        HtmlAttribute.Boolean("disabled", true)
                        HtmlAttribute.Boolean("autofocus", false)
                    ],
                    [ HtmlNode.Text "go" ]
                )
            ]
            |> Expect.equal
                "True boolean attributes should be bare and false attributes omitted"
                "<button disabled>go</button>"
        }
        test "doctype serializes before the HTML root element" {
            Html.serialize [ HtmlNode.Doctype; HtmlNode.Element("html", [], []) ]
            |> Expect.equal "Doctype should serialize before the HTML root element" "<!DOCTYPE html><html></html>"
        }
        test "typed tag helpers serialize standard elements" {
            Html.serialize [
                Html.h1 [] [ Html.text "404 Page not found" ]
                Html.p [] [ Html.text "Try again" ]
            ]
            |> Expect.equal
                "Typed tag helpers should preserve their HTML elements and text"
                "<h1>404 Page not found</h1><p>Try again</p>"
        }
        test "typed attribute helpers serialize named attributes" {
            Html.serialize [
                Html.a [
                    Html.Attr.className "button"
                    Html.Attr.href "/home"
                    Html.Attr.data "theme" "light"
                ] [ Html.text "Home" ]
            ]
            |> Expect.equal
                "Typed attribute helpers should preserve their HTML attributes"
                "<a class=\"button\" href=\"/home\" data-theme=\"light\">Home</a>"
        }
    ]
