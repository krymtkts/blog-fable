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
            Html.serialize [ Text "plain text" ]
            |> Expect.equal "Text should be preserved" "plain text"
        }
        test "text markup characters are escaped" {
            Html.serialize [ Text "A & B < C > D" ]
            |> Expect.equal "Text markup characters should be escaped" "A &amp; B &lt; C &gt; D"
        }
    ]
