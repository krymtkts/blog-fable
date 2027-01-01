module Fumi.Tests.HtmlTests

open Expecto
open Expecto.Flip
open Fumi

[<Tests>]
let tests =
    testList "HTML serialization" [
        test "empty property list serializes to empty output" {
            Html.serialize []
            |> Expect.equal "Empty property list should produce empty output" ""
        }
        test "plain text is preserved" {
            Html.serialize [ Html.text "plain text" ]
            |> Expect.equal "Text should be preserved" "plain text"
        }
        test "text markup characters are escaped" {
            Html.serialize [ Html.text "A & B < C > D" ]
            |> Expect.equal "Text markup characters should be escaped" "A &amp; B &lt; C &gt; D"
        }
        test "regular elements accept children without an attributes placeholder" {
            Html.serialize [ Html.p [ Html.text "hello" ] ]
            |> Expect.equal "Elements should serialize their child nodes" "<p>hello</p>"
        }
        test "class lists preserve their order when serialized" {
            Html.serialize [ Html.p [ Html.Attr.classes [ "subtitle"; "is-4" ]; Html.text "hello" ] ]
            |> Expect.equal "Class names should be joined in order" "<p class=\"subtitle is-4\">hello</p>"
        }
        test "attributes and children share one ordered property list" {
            Html.serialize [
                Html.a [
                    Html.Attr.className "button"
                    Html.Attr.href "/path?a=1&b=2"
                    Html.Attr.title "a < & \"quote\" >"
                    Html.Attr.data "theme" "light"
                    Html.text "link"
                ]
            ]
            |> Expect.equal
                "Attributes should keep their order and escape values before child output"
                "<a class=\"button\" href=\"/path?a=1&amp;b=2\" title=\"a &lt; &amp; &quot;quote&quot; &gt;\" data-theme=\"light\">link</a>"
        }
        test "nested elements serialize in child order" {
            Html.serialize [
                Html.div [
                    Html.Attr.custom "id" "root"
                    Html.p [ Html.text "one" ]
                    Html.p [ Html.text "two" ]
                ]
            ]
            |> Expect.equal
                "Nested elements should serialize recursively in child order"
                "<div id=\"root\"><p>one</p><p>two</p></div>"
        }
        test "void element serializes without a closing tag or slash" {
            Html.serialize [
                Html.meta [
                    Html.Attr.name "viewport"
                    Html.Attr.content "width=device-width, initial-scale=1"
                ]
            ]
            |> Expect.equal
                "Void elements should not have a closing tag or slash"
                "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
        }
        test "false boolean attributes are omitted" {
            Html.serialize [
                Html.button [
                    Html.Attr.boolean "disabled" true
                    Html.Attr.boolean "autofocus" false
                    Html.text "go"
                ]
            ]
            |> Expect.equal
                "True boolean attributes should be bare and false attributes omitted"
                "<button disabled>go</button>"
        }
        test "doctype serializes before the HTML root element" {
            Html.serialize [ Html.doctype; Html.html [] ]
            |> Expect.equal "Doctype should serialize before the HTML root element" "<!DOCTYPE html><html></html>"
        }
        test "typed tag helpers serialize standard elements" {
            Html.serialize [
                Html.h1 [ Html.text "404 Page not found" ]
                Html.h2 [ Html.text "Archives" ]
                Html.h3 [ Html.text "2023" ]
                Html.p [ Html.text "Try again" ]
            ]
            |> Expect.equal
                "Typed tag helpers should preserve their HTML elements and text"
                "<h1>404 Page not found</h1><h2>Archives</h2><h3>2023</h3><p>Try again</p>"
        }
        test "typed table tag helpers serialize calendar structure" {
            Html.serialize [
                Html.table [
                    Html.Attr.className "calendar"
                    Html.thead [ Html.tr [ Html.th [ Html.text "Jan" ] ] ]
                    Html.tbody [
                        Html.tr [
                            Html.td [
                                Html.Attr.className "log"
                                Html.a [ Html.Attr.href "#2024-01-01"; Html.Attr.title "2024-01-01 (1)" ]
                            ]
                        ]
                    ]
                ]
            ]
            |> Expect.equal
                "Typed table helpers should preserve the nested calendar structure"
                "<table class=\"calendar\"><thead><tr><th>Jan</th></tr></thead><tbody><tr><td class=\"log\"><a href=\"#2024-01-01\" title=\"2024-01-01 (1)\"></a></td></tr></tbody></table>"
        }
        test "custom element serializes attributes and children" {
            Html.serialize [
                Html.customElement "pagefind-config" [
                    Html.Attr.custom "bundle-path" "/pagefind/"
                    Html.text "configured"
                ]
            ]
            |> Expect.equal
                "Custom elements should serialize attributes and children"
                "<pagefind-config bundle-path=\"/pagefind/\">configured</pagefind-config>"
        }
        test "raw HTML is preserved without escaping" {
            Html.serialize [ Html.raw "<strong>A & B</strong>" ]
            |> Expect.equal "Raw HTML should be preserved" "<strong>A & B</strong>"
        }
    ]
