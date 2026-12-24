/// How a program whose `main` takes a record gets it. A small module is written that asks for every field by its
/// name and kind, and the library dotelm/settings reads them when the program starts.
module DotElm.Compiler.Starting

open System
open DotElm.Compiler.Checking

let private id: ModuleId = { Package = "app"; Name = [ "Generated"; "Start" ] }
let main: GlobalName = { Module = id; Name = "main" }

/// The function that reads a field of this type, and how messages and the reader name the type.
let private reader (kind: Type) =
    let basic (kind: Type) =
        match kind with
        | Type.Named({ Name = name }, []) when List.contains name [ "Int"; "Float"; "Bool"; "String" ] -> Some name
        | _ -> None
    match kind with
    | Type.Named({ Name = "Maybe" }, [ inner ]) ->
        basic inner |> Option.map (fun name -> "maybe" + name, "Maybe " + name)
    | _ -> basic kind |> Option.map (fun name -> name.ToLowerInvariant(), name)

/// The module that starts this value, when its type is a function from a record. Otherwise nothing, or what is wrong.
/// `runs` says of which types the values can be run.
let source
    (runs: GlobalName -> bool)
    (home: string list)
    (name: string)
    (kind: Type)
    : Result<SourceFile option, string> =
    match kind with
    | Type.Function(Type.Record(_, None), Type.Named(result, _)) when not (runs result) ->
        let home = String.Join(".", home)
        Error(
            $"{home}.{name} is not something that runs. Give what it returns a type that a library can run, "
            + "such as a program or a task.\n"
        )
    | Type.Function(Type.Record(fields, None), Type.Named _) ->
        let readers = fields |> Map.toList |> List.map (fun (field, kind) -> field, reader kind)
        match readers |> List.filter (snd >> Option.isNone) |> List.map fst with
        | [] ->
            let home = String.Join(".", home)
            let wanted = [ for field, found in readers -> $"\"{field} : {snd found.Value}\"" ]
            let given = [
                for field, found in readers -> $"{field} = Settings.Start.{fst found.Value} \"{field}\" values"
            ]
            let text =
                $"""module Generated.Start exposing (main)

import {home}
import Settings.Start


main =
    Settings.Start.program [ {String.Join(", ", wanted)} ] (\values -> {home}.{name} {{ {String.Join(", ", given)} }})
"""
            Ok(Some { Id = id; Path = "Generated/Start.elm"; Text = text })
        | wrong ->
            let wrong = String.Join(", ", wrong)
            Error(
                $"The settings that {name} takes can be Int, Float, Bool, String, or Maybe with one of these. "
                + $"Give {wrong} such a type, and make your own type from it in the program.\n"
            )
    | _ -> Ok None
