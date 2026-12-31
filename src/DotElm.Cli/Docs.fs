/// What the modules of the libraries and of a project offer, from the compiler in Elm.
module DotElm.Cli.Docs

open System
open System.IO
open System.Text.RegularExpressions
open Axial
open Axial.FileSystem
open DotElm.Cli.Host

/// Something a module exposes. `Written` is its type or its declaration.
type Entry = { Name: string; Written: string; About: string }
/// `Package` is empty for a project's own module.
type Page = { Module: string; Package: string; About: string; Entries: Entry list }

let private oneLine text = Regex.Replace(text, @"\s+", " ").Trim()

/// What Elm's own packages are for. Their comments begin with other things, and their sources stay as they are.
let private purposes =
    Map.ofList [
        "Array", "Lists with quick access to any place."
        "Basics", "Numbers, comparisons, Bool and the operators. Every module has these without an import."
        "Bitwise", "Operations on the bits of an Int."
        "Bytes", "Data that is no text, as bytes."
        "Bytes.Decode", "Reads values out of bytes."
        "Bytes.Encode", "Writes values as bytes."
        "Char", "Letters, digits and other characters."
        "Debug", "Shows values while you write a program, and `todo` for what is not written yet."
        "File", "Files that a host lets someone choose. A program's own files are in FileSystem."
        "File.Download", "Gives a file to whoever uses a host's program."
        "File.Select", "Asks whoever uses a host's program to choose files."
        "Html", "The parts of a page: headings, text, lists, tables, forms."
        "Html.Attributes", "What a part of a page has: a class, a link, a value, a style."
        "Html.Events", "The messages that a part of a page gives, such as when someone presses it."
        "Html.Keyed", "Lists in a page whose items have names, so that they can move."
        "Html.Lazy", "Parts of a page that are made again only when what they show changes."
        "Json.Decode", "Reads JSON into values."
        "Json.Encode", "Writes values as JSON."
        "List", "Lists: map, filter, sort, fold and the like."
        "Maybe", "A value that may be missing."
        "Parser", "Reads text of any form into values, and says where it is wrong."
        "Parser.Advanced", "The same with your own types for what is wrong and where the parser was."
        "Platform", "Programs without a page, for a host to run."
        "Platform.Cmd", "Work that a hosted program asks for."
        "Platform.Sub", "Events that a hosted program listens to."
        "Process", "Waits, and runs tasks beside each other."
        "Random", "Random values of any kind."
        "Regex", "Finds, replaces and splits text with JavaScript's patterns."
        "Result", "A value, or what went wrong."
        "String", "Text: split, join, convert, trim and the like."
        "Task", "Work outside the program that may fail, one after the other."
        "Time", "The time now, time zones, days and months."
        "Tuple", "Pairs of values."
        "Url", "Takes a web address apart."
        "Url.Builder", "Makes a web address."
        "Url.Parser", "Turns the path of a web address into a value."
        "Url.Parser.Query", "Reads what comes after the ? of a web address."
        "Web", "A web server: routes, forms, pages and JSON."
        "Web.Path", "Paths that match requests and make links."
        "VirtualDom", "What Html is made of. A package of your own may need it."
    ]

/// The first sentence, for a list.
let private brief about =
    let first = oneLine (Regex.Split(about, @"\n\s*\n")[0])
    let sentence = Regex.Match(first, @"^.*?[.!?:](?=\s|$)").Value
    (if sentence = "" then first else sentence).TrimEnd ':'

let private isType (entry: Entry) = entry.Written.StartsWith("type ", StringComparison.Ordinal)

/// A name with its type, on one line.
let private line (entry: Entry) =
    if isType entry then oneLine entry.Written
    elif entry.Written = "" then entry.Name
    else $"{entry.Name} : {entry.Written}"

/// Where a module comes from, with `command` for how a command looks. Every project lists elm/core.
let private origin command (page: Page) =
    match page.Package with
    | "" -> []
    | "elm/core" -> [ "In the package elm/core." ]
    | package -> [ $"In the package {package}. To use it: " + command $"dotelm install {package}" ]

let private purpose (page: Page) = purposes.TryFind page.Module |> Option.defaultWith (fun () -> brief page.About)

/// A link as Elm's package site has it (`Maybe#withDefault`, `Url-Parser`, `/packages/elm/time/latest`), for our pages.
/// Some name another module as if it were a part of the same page (`#maybe`).
let private link (isHere: string -> bool) (target: string) =
    let inside = Regex.Match(target, @"^([A-Z][\w-]*)?(?:#(.+))?$")
    if target.StartsWith("/packages/", StringComparison.Ordinal) then
        "https://package.elm-lang.org" + target
    elif target <> "" && inside.Success then
        let page = inside.Groups[1].Value.Replace('-', '.')
        // A site gives an operator no place of its own, so its link leads to the page.
        let place = Regex.Replace(inside.Groups[2].Value.ToLowerInvariant(), @"[^\w-]", "")
        match page, place with
        | "", place ->
            let other = purposes.Keys |> Seq.tryFind (fun name -> name.ToLowerInvariant() = place)
            match other with
            | Some name when not (isHere place) -> name + ".md"
            | _ -> "#" + place
        | page, "" -> page + ".md"
        | page, place -> $"{page}.md#{place}"
    else
        target

let private withLinks isHere (text: string) =
    let replaced (found: Match) = found.Groups[1].Value + link isHere found.Groups[2].Value
    Regex.Replace(text, @"(\]\(|^\[[^\]\n]+\]: )([^)\s]+)", MatchEvaluator replaced, RegexOptions.Multiline)

/// The same as a page for a reader, in Markdown.
let markdown (page: Page) : string =
    let parts = [
        $"# {page.Module}"
        yield! origin (fun command -> $"`{command}`") page
        if page.About <> "" then page.About.Replace("\n# ", "\n## ")
        for entry in page.Entries do
            $"## {entry.Name}"
            "```elm\n" + (if isType entry then entry.Written else line entry) + "\n```"
            if entry.About <> "" then entry.About
    ]
    let names = set [ for entry in page.Entries -> entry.Name.ToLowerInvariant() ]
    withLinks names.Contains (String.Join("\n\n", parts)) + "\n"

/// The page that leads to all others.
let contentsPage (pages: Page list) : string =
    let rows = [
        for page in pages ->
            $"| [{page.Module}]({page.Module}.md) | {page.Package} | {(purpose page).Replace('|', '/')} |"
    ]
    String.Join(
        "\n",
        [
            "# Library reference"
            ""
            "`dotelm docs --out docs/library` made it from the comments in the source of each library. The same is on"
            "the command line: `dotelm docs`, `dotelm docs Dict`, `dotelm docs Dict.get`, `dotelm docs --search TEXT`."
            ""
            "A project can use the packages that its `elm.json` lists. `dotelm install PACKAGE` adds one."
            ""
            "| Module | Package | What it is for |"
            "|---|---|---|"
        ]
        @ rows
        @ [ "" ]
    )

// ---- Asking the compiler in Elm

let private optionValue (name: string) (words: string list) =
    let rec find =
        function
        | option :: value :: _ when option = name -> Some value
        | _ :: rest -> find rest
        | [] -> None
    find words

let private withoutOption (name: string) (words: string list) =
    let rec drop found =
        function
        | option :: _ :: rest when option = name -> drop found rest
        | item :: rest -> drop (item :: found) rest
        | [] -> List.rev found
    drop [] words

type private Building = { Name: string; Package: string; About: string; Entries: Entry list }

let private toPage (building: Building) = {
    Module = building.Name
    Package = building.Package
    About = building.About
    Entries = List.rev building.Entries
}

let private parsePages (answer: string) : Page list =
    let step (current, pages) (text: string) =
        match text.Split('\t', StringSplitOptions.None) with
        | [| "page"; name; package; about |] ->
            let pages =
                match current with
                | Some building -> toPage building :: pages
                | None -> pages
            Some { Name = Told.plain name; Package = Told.plain package; About = Told.plain about; Entries = [] }, pages
        | [| "entry"; name; written; about |] ->
            match current with
            | Some building ->
                let entry = { Name = Told.plain name; Written = Told.plain written; About = Told.plain about }
                Some { building with Entries = entry :: building.Entries }, pages
            | None -> current, pages
        | _ -> current, pages
    let current, pages = answer.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> Array.fold step (None, [])
    let pages =
        match current with
        | Some building -> toPage building :: pages
        | None -> pages
    List.rev pages

let private writePages (folder: string) (pages: Page list) : Result<string, string> =
    let written = flow {
        do! FileSystem.createDirectory folder
        do! FileSystem.writeAllText (Path.Combine(folder, "README.md")) (contentsPage pages)
        for page in pages do
            do! FileSystem.writeAllText (Path.Combine(folder, page.Module + ".md")) (markdown page)
    }
    match Host.run written with
    | Ok() -> Ok ""
    | Error reason -> Error $"{folder} could not be written: {reason}"

/// What `dotelm derived` answers: the code that libraries write for these types, or for all in the project.
let derived (project: string) (library: DotElm.Cli.Native.Own) (names: string list) : Result<string, string> =
    DotElm.Cli.Native.said project library Project.Part.Program [] (String.concat " " ("derived" :: names))
    |> Host.run
    |> Result.mapError (fun reason ->
        // Without a mistake in the project it is a sentence, such as that no type has this name.
        if reason.StartsWith "error\t" || reason.StartsWith "related\t" then
            Diagnostics.text (Told.read reason)
        else
            reason.TrimEnd())

/// What `dotelm docs` answers: the index, a module or name, a search, or the pages in a folder.
let answer (project: string) (library: DotElm.Cli.Native.Own) (words: string list) : Result<string, string> =
    let chosenProject = optionValue "--project" words |> Option.defaultValue project
    let outFolder = optionValue "--out" words
    let cleaned = words |> withoutOption "--project" |> withoutOption "--library" |> withoutOption "--out"
    match outFolder with
    | None ->
        let wish = if List.isEmpty cleaned then "docs" else "docs " + String.concat " " cleaned
        DotElm.Cli.Native.said chosenProject library Project.Part.Program [] wish
        |> Host.run
        |> Result.mapError (fun reason -> reason.TrimEnd())
    | Some folder ->
        DotElm.Cli.Native.said chosenProject library Project.Part.Program [] "docpages"
        |> Host.run
        |> Result.bind (fun text -> writePages folder (parsePages text))
