open System
open System.Text.Json
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking

let catalog =
    match Bootstrap.load fsi.CommandLineArgs[1] with
    | Ok catalog -> catalog
    | Error problems -> failwith (Diagnostics.text problems)

let mutable line = Console.ReadLine()
while not (isNull line) do
    use document = JsonDocument.Parse line
    let sources =
        [ for property in document.RootElement.EnumerateObject() do
            { Id = { Package = "app"; Name = property.Name.Replace(".elm", "").Split('.') |> List.ofArray }
              Path = "src/" + property.Name
              Text = property.Value.GetString() } ]
    let reply = Session.check sources catalog
    printfn "REPLY:%s" (JsonSerializer.Serialize {| text = Diagnostics.text reply.Diagnostics; json = Diagnostics.json (Diagnostics.lineAt sources) reply.Diagnostics |})
    line <- Console.ReadLine()
