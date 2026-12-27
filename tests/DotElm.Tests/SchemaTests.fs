/// The library `Schema`: one description of a type that reads it from JSON, writes it, and describes it for others.
module DotElm.Tests.SchemaTests

open System
open System.IO
open System.Reflection
open System.Text.Json.Nodes
open DotElm.Core
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

let private shop =
    """module Shop exposing (again, described, others)

import Json.Encode
import Schema exposing (Schema)


type alias Order =
    { id : Int, customer : String, note : Maybe String, paid : Payment }


type Payment
    = Cash
    | Card String
    | Split Int Float


order : Schema Order
order =
    Schema.record Order
        |> Schema.field "id" .id (Schema.int |> Schema.checked positive identity)
        |> Schema.field "customer-name" .customer Schema.string
        |> Schema.optional "note" .note Schema.string
        |> Schema.field "paid" .paid payment


positive n =
    if n > 0 then
        Ok n

    else
        Err "An id is above 0."


payment : Schema Payment
payment =
    Schema.custom
        (\cash card split value ->
            case value of
                Cash ->
                    cash

                Card number ->
                    card number

                Split a b ->
                    split ( a, b )
        )
        |> Schema.tag "cash" Cash
        |> Schema.variant "card" Card Schema.string
        |> Schema.variant "split" (\( a, b ) -> Split a b) pair
        |> Schema.variants


pair : Schema ( Int, Float )
pair =
    Schema.record Tuple.pair
        |> Schema.field "a" Tuple.first Schema.int
        |> Schema.field "b" Tuple.second Schema.float


{-| What was read, written again.
-}
again : String -> String
again text =
    case text |> Schema.fromJson order of
        Ok found ->
            found |> Schema.toJson order

        Err problem ->
            problem


others : String -> String
others text =
    let
        schema =
            Schema.nullable (Schema.dict (Schema.list Schema.bool))
    in
    case text |> Schema.fromJson schema of
        Ok found ->
            found |> Schema.toJson schema

        Err problem ->
            problem


described : Int -> String
described indent =
    Json.Encode.encode indent (Schema.jsonSchema order)
"""

let private withSchema =
    lazy
        (let files =
            Map.ofList [
                for path in [ "elm.json"; "src/Schema.elm" ] do
                    path, File.ReadAllText(Path.Combine(root, "packages/schema", path))
            ]
         Bootstrap.extend "schema" files catalog.Value |> Result.defaultWith (Diagnostics.text >> failwith))

let private built text =
    let source = { Id = { Package = "app"; Name = [ "Shop" ] }; Path = "src/Shop.elm"; Text = text }
    Build.program "Shop" withSchema.Value [ typeof<Order>.Assembly ] [ source ] Build.Purpose.Call

let private program = lazy (built shop |> Result.defaultWith failwith |> Assembly.Load |> _.GetType("Shop"))

let private call (name: string) (given: obj) =
    program.Value.GetMethod(name).Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| given |], null) :?> string

[<Theory>]
[<InlineData("""{"id":1,"customer-name":"A","paid":"cash"}""")>]
[<InlineData("""{"id":2,"customer-name":"B","note":"x","paid":{"card":"12"}}""")>]
[<InlineData("""{"id":3,"customer-name":"C","paid":{"split":{"a":1,"b":2.5}}}""")>]
let ``what was read is written the same`` (text: string) = Assert.Equal(text, call "again" text)

[<Fact>]
let ``fields may come in any order, with others, and an optional one as null`` () =
    let text = """{ "paid": "cash", "note": null, "more": [], "customer-name": "A", "id": 1 }"""
    Assert.Equal("""{"id":1,"customer-name":"A","paid":"cash"}""", call "again" text)

[<Theory>]
[<InlineData("null")>]
[<InlineData("""{"a":[true,false],"b":[]}""")>]
let ``so are collections`` (text: string) = Assert.Equal(text, call "others" text)

[<Theory>]
[<InlineData("""{"id":1}""", "an OBJECT with a field named `customer-name`")>]
[<InlineData("""{"id":0,"customer-name":"A","paid":"cash"}""", "at json.id:\n\n    0\n\nAn id is above 0.")>]
[<InlineData("""{"id":1,"customer-name":"A","note":3,"paid":"cash"}""", "json.note:\n\n    3\n\nExpecting a STRING")>]
[<InlineData("""{"id":1,"customer-name":"A","paid":{"card":5}}""", "json.paid.card:\n\n    5\n\nExpecting a STRING")>]
[<InlineData("""{"id":1,"customer-name":"A","paid":"card"}""", "Expecting one of: cash, card, split")>]
[<InlineData("""{"id":1,"customer-name":"A","paid":{"cash":null}}""", "Expecting one of: cash, card, split")>]
[<InlineData("""{"id":1,"customer-name":"A","paid":{"card":"1","split":2}}""", "Expecting one of: cash")>]
let ``a wrong value is told once, with its place`` (text: string) (expected: string) =
    let said = call "again" text
    Assert.Contains(expected, said)
    Assert.DoesNotContain("2 ways", said)

[<Fact>]
let ``others get a JSON Schema`` () =
    let expected =
        """{ "$schema": "https://json-schema.org/draft/2020-12/schema", "type": "object",
        "properties": {
          "id": { "type": "integer" }, "customer-name": { "type": "string" },
          "note": { "anyOf": [ { "type": "string" }, { "type": "null" } ] },
          "paid": { "oneOf": [
            { "const": "cash" },
            { "type": "object", "properties": { "card": { "type": "string" } }, "required": [ "card" ] },
            { "type": "object", "properties": { "split": { "type": "object",
              "properties": { "a": { "type": "integer" }, "b": { "type": "number" } }, "required": [ "a", "b" ] } },
              "required": [ "split" ] } ] } },
        "required": [ "id", "customer-name", "paid" ] }"""
    Assert.Equal(JsonNode.Parse(expected).ToJsonString(), JsonNode.Parse(call "described" 0L).ToJsonString())

/// The compiler finds a field that is left out, and one of another type.
[<Theory>]
[<InlineData("        |> Schema.field \"customer-name\" .customer Schema.string\n", "")>]
[<InlineData(".customer Schema.string", ".customer Schema.int")>]
[<InlineData("                Cash ->\n                    cash\n\n", "")>]
let ``a schema that does not fit its type is an error`` (part: string) (instead: string) =
    Assert.Contains(part, shop)
    Assert.True((built (shop.Replace(part, instead))).IsError)
