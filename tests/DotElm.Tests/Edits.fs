/// What people do to a project between two checks, by chance and yet the same for each seed.
module DotElm.Tests.Edits

open System
open System.IO
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Cli.Sources

let sourcesOf (folder: string) =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "..", "..", folder)
    (Project.checksReader folder).Read() |> Host.run |> Result.defaultWith (string >> failwith)

/// One of the places where this pattern is found becomes something else.
let private replaced (random: Random) (pattern: string) (change: string -> string) (text: string) =
    let found = Regex.Matches(text, pattern)
    if found.Count = 0 then
        text
    else
        let place = found[random.Next found.Count]
        text.Substring(0, place.Index) + change place.Value + text.Substring(place.Index + place.Length)

/// What people do to a file: other numbers, operators and names, new functions and rules, comments and empty lines.
let edited (random: Random) number (text: string) =
    match random.Next 8 with
    | 0 -> text |> replaced random @"\b\d+\b" (fun _ -> string (random.Next 12))
    | 1 -> text |> replaced random " (<|>|<=|>=) " (fun _ -> [| " < "; " > "; " <= "; " >= " |][random.Next 4])
    | 2 -> text |> replaced random @" [-+] " (fun found -> if found = " + " then " - " else " + ")
    | 3 -> text |> replaced random @" (&&|\|\|) " (fun found -> if found = " && " then " || " else " && ")
    | 4 -> text + $"\n\nadded{number} : Int -> Int\nadded{number} given =\n    given\n"
    | 5 ->
        let body = $"given == {random.Next 3} || given /= 1"
        text + $"\n\nholds{number} : Int -> Bool\nholds{number} given =\n    {body}\n"
    | 6 -> text |> replaced random @"\n\n\n" (fun _ -> "\n\n\n-- A note.\n\n\n")
    | _ -> text |> replaced random @"\b(True|False)\b" (fun found -> if found = "True" then "False" else "True")

let write folder (sources: SourceFile list) =
    for source in sources do
        let path = Path.Combine(folder, source.Path)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, source.Text)
