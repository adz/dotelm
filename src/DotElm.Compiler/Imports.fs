/// Types that a module names in more than one import.
module DotElm.Compiler.Imports

open System

/// `Name` is imported from `Before`, and again from `After`, which is at `Range`.
type Repeated = { Name: string; Before: string; After: string; Range: SourceRange }

/// The same type named again from the same module is one import too many, but no doubt about what the name means.
let repeated (imports: Located<Import> list) : Repeated list =
    let named = [
        for item in imports do
            match item.Value.Exposing |> Option.map _.Value with
            | Some(Explicit items) ->
                let home = String.Join(".", item.Value.Name.Value)
                for item in items do
                    match item.Value with
                    | ExposedType(name, _) -> home, name
                    | _ -> ()
            | _ -> ()
    ]
    (([], Map.empty), named)
    ||> List.fold (fun (found, homes) (home, name) ->
        let found =
            match Map.tryFind name.Value homes with
            | Some before when before <> home ->
                { Name = name.Value; Before = before; After = home; Range = name.Range } :: found
            | _ -> found
        found, Map.add name.Value home homes)
    |> fst
    |> List.rev

/// The lines up to the last import, or the whole module when a comment looks like one.
let private parse (text: string) =
    let lines = text.Split '\n'
    match lines |> Array.tryFindIndexBack _.StartsWith("import ", StringComparison.Ordinal) with
    | None -> None
    | Some last ->
        let more =
            lines[last + 1 ..]
            |> Array.takeWhile (fun line -> line.Trim() = "" || Char.IsWhiteSpace line[0])
            |> _.Length
        match Parser.parseModule (String.Join("\n", lines[.. last + more]) + "\n") with
        | Ok tree -> Some tree
        | Error _ -> Parser.parseModule text |> Result.toOption

let notices (text: string) : Error list = [
    for item in parse text |> Option.map (_.Imports >> repeated) |> Option.defaultValue [] do
        {
            Range = item.Range
            Expected = "one import of each type name"
            Found = $"'{item.Name}' is imported from {item.Before} and from {item.After}"
            Hint = "The last one counts. Leave out the other."
        }
]
