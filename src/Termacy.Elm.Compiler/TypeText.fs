/// Writes types as a reader would, with names that never depend on the order the solver made its variables.
module Termacy.Elm.Compiler.Checking.TypeText

open System
open System.Collections.Generic

let private primitives =
    Map.ofList
        [ ("Basics", "Int"), Primitive.Int; ("Basics", "Float"), Primitive.Float; ("Basics", "Bool"), Primitive.Bool
          ("Char", "Char"), Primitive.Char; ("String", "String"), Primitive.String; ("List", "List"), Primitive.List ]

/// An application may declare its own `Basics.Int`, so the package decides.
let internal primitive (name: GlobalName) =
    if name.Module.Package.StartsWith("elm/core@", StringComparison.Ordinal)
    then Map.tryFind (String.Join(".", name.Module.Name), name.Name) primitives
    else None

let private typeName (name: GlobalName) =
    match primitive name with
    | Some _ -> name.Name
    | None -> String.Join(".", name.Module.Name) + "." + name.Name

let private ordinary = [ for letter in 'a' .. 'z' do if letter < 'r' || letter > 't' then string letter ]
let private rows = [ "r"; "s"; "t" ]

let private nameOf (letters: string list) index =
    let letter = letters[index % letters.Length]
    match index / letters.Length with
    | 0 -> letter
    | round -> letter + string round

/// One set of names, shared by every type written with it.
type private Names(variables: System.Collections.Generic.IReadOnlyDictionary<int, TypeVariable>) =
    let given = Dictionary<int, string>()
    let counts = Dictionary<string, int>()
    let next group =
        let index = match counts.TryGetValue group with | true, count -> count | _ -> 0
        counts[group] <- index + 1
        index
    let constrained prefix = match next prefix with 0 -> prefix | index -> prefix + string index
    member _.Of id =
        match given.TryGetValue id with
        | true, name -> name
        | _ ->
            let variable =
                match variables.TryGetValue id with
                | true, variable -> variable
                | _ -> invalidArg (nameof variables) $"type variable {id} is not in the scope it is written with"
            let name =
                match variable.Constraint with
                | Constraint.Number -> constrained "number"
                | Constraint.Comparable -> constrained "comparable"
                | Constraint.Appendable -> constrained "appendable"
                | Constraint.CompAppend -> constrained "compappend"
                | Constraint.Any when variable.RecordOnly -> nameOf rows (next "row")
                | Constraint.Any -> nameOf ordinary (next "ordinary")
            given[id] <- name
            name

type private Place = Anywhere | BeforeArrow | Argument

let private write (names: Names) root =
    // Names follow first use from left to right, so each part is written before the next one starts.
    let rec go place kind =
        let wrap needed text = if needed then $"({text})" else text
        match kind with
        | Type.Variable id -> names.Of id
        | Type.Named(name, []) -> typeName name
        | Type.Named(name, arguments) ->
            let written = arguments |> List.map (go Argument)
            wrap (place = Argument) (String.Join(" ", typeName name :: written))
        | Type.Function(argument, result) ->
            let argument = go BeforeArrow argument
            let result = go Anywhere result
            wrap (place <> Anywhere) $"{argument} -> {result}"
        | Type.Unit -> "()"
        | Type.Tuple items -> "(" + String.Join(", ", items |> List.map (go Anywhere)) + ")"
        | Type.Record(fields, None) when Map.isEmpty fields -> "{}"
        | Type.Record(fields, Some tail) when Map.isEmpty fields -> names.Of tail
        | Type.Record(fields, tail) ->
            let before = match tail with Some id -> names.Of id + " | " | None -> ""
            // F# compares strings ordinally, so a map's order is already the order promised.
            let written = [ for KeyValue(name, kind) in fields -> $"{name} : {go Anywhere kind}" ]
            "{ " + before + String.Join(", ", written) + " }"
        | Type.Poison _ -> "?"
    go Anywhere root

/// Writes several types whose variables have one set of names, as both sides of one error need.
let monoAll (variables: System.Collections.Generic.IReadOnlyDictionary<int, TypeVariable>) kinds =
    let names = Names variables
    kinds |> List.map (write names)

let mono (variables: System.Collections.Generic.IReadOnlyDictionary<int, TypeVariable>) kind = monoAll variables [ kind ] |> List.head

let scheme (scheme: Scheme) =
    mono (scheme.Variables |> List.map (fun variable -> variable.Id, variable) |> Map.ofList) scheme.Body
