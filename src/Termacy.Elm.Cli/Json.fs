/// The one way the tool writes JSON for the wire and for other tools: readable, not escaped for embedding in HTML.
module Termacy.Elm.Cli.Json

open System.Text.Encodings.Web
open System.Text.Json

let serializer =
    JsonSerializerOptions(Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping)

let writer =
    JsonWriterOptions(Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping)
