/// What the modules of the libraries and of a project offer, from their source: the types as someone wrote them and the
/// comments above them. Nothing is checked for it, so it also answers when a project has mistakes.
module DotElm.Cli.Docs

open System
open System.Text.RegularExpressions
open DotElm.Compiler

/// Something a module exposes. `Written` is its type or its declaration.
type Entry = { Name: string; Written: string; About: string }
/// `Package` is empty for a project's own module.
type Page = { Module: string; Package: string; About: string; Entries: Entry list }

let private oneLine text = Regex.Replace(text, @"\s+", " ").Trim()

let private slice (text: string) (range: SourceRange) =
    text.Substring(range.Start.Offset, range.End.Offset - range.Start.Offset)

/// The inside of a documentation comment.
let private inside (text: string) (comment: Located<Comment>) =
    let whole = (slice text comment.Range).Trim()
    whole.Substring(3, whole.Length - 5).Trim()

let private documents (tree: Module) =
    tree.Comments |> List.filter (fun comment -> comment.Value.Kind = DocumentationComment)

/// The comment right above a place.
let private above (tree: Module) (text: string) (place: Position) =
    documents tree
    |> List.tryFind (fun comment ->
        let stop = comment.Range.End.Offset
        stop <= place.Offset && String.IsNullOrWhiteSpace(text.Substring(stop, place.Offset - stop)))
    |> Option.map (inside text)
    |> Option.defaultValue ""

/// What a module says of itself. Lists of names in it (`@docs`) are for a site that has them, and so are headings that
/// only stand above such a list.
let private aboutModule (tree: Module) (text: string) =
    let after = tree.Header.Range.End.Offset
    let first =
        [ for item in tree.Imports -> item.Range.Start.Offset ]
        @ [ for item in tree.Declarations -> item.Range.Start.Offset ]
        |> List.fold min text.Length
    let own =
        documents tree
        |> List.tryFind (fun comment -> comment.Range.Start.Offset >= after && comment.Range.End.Offset <= first)
    match own with
    | None -> ""
    | Some comment ->
        let named = Regex.Replace(inside text comment, @"^@docs(.*,[ ]*\n)*.*$", "", RegexOptions.Multiline)
        Regex.Replace(named + "\n#", @"^#.*\n\s*(?=#)", "", RegexOptions.Multiline).TrimEnd('#', '\n', ' ')

/// The declarations of a module by name, a type apart from a value.
let private declared (tree: Module) (text: string) =
    let entry (declaration: Located<Declaration>) name written = {
        Name = name
        Written = written
        About = above tree text declaration.Range.Start
    }
    let annotated =
        Map.ofList [
            for declaration in tree.Declarations do
                match declaration.Value with
                | TypeAnnotation(name, kind) ->
                    name.Value, entry declaration name.Value (oneLine (slice text kind.Range))
                | _ -> ()
        ]
    let values =
        (annotated, tree.Declarations)
        ||> List.fold (fun found declaration ->
            match declaration.Value with
            | ValueDeclaration(Named(name, _), _)
            | ConditionedValue(Named(name, _), _, _) when not (found.ContainsKey name.Value) ->
                found.Add(name.Value, entry declaration name.Value "")
            | InfixDeclaration(_, _, operator, name) ->
                match annotated.TryFind name.Value with
                | Some known -> found.Add($"({operator.Value})", { known with Name = $"({operator.Value})" })
                | None -> found
            | _ -> found)
    let types =
        Map.ofList [
            for declaration in tree.Declarations do
                match declaration.Value with
                | TypeAlias(name, _, _) -> name.Value, (entry declaration name.Value (slice text declaration.Range), "")
                | CustomType(name, parameters, _) ->
                    let head = "type " + String.Join(" ", name.Value :: List.map _.Value parameters)
                    name.Value, (entry declaration name.Value (slice text declaration.Range), head)
                | _ -> ()
        ]
    values, types

/// The page of a module, in the order in which it exposes things.
let page (text: string) (tree: Module) : Page =
    let values, types = declared tree text
    let typed isOpen name =
        types.TryFind name
        |> Option.map (fun (entry, head) -> if isOpen || head = "" then entry else { entry with Written = head })
    let entries =
        match tree.Header.Value.Exposing.Value with
        | ExposeAll -> (types.Keys |> Seq.choose (typed true) |> List.ofSeq) @ List.ofSeq values.Values
        | Explicit items ->
            items
            |> List.choose (fun item ->
                match item.Value with
                | ExposedValue name -> values.TryFind name.Value
                | ExposedOperator name -> values.TryFind $"({name.Value.Trim('(', ')')})"
                | ExposedType(name, isOpen) -> typed isOpen name.Value)
    {
        Module = String.Join(".", tree.Header.Value.Name.Value)
        Package = ""
        About = aboutModule tree text
        Entries = entries
    }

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

let private wide (names: string list) = names |> List.fold (fun most name -> max most name.Length) 0

/// Where a module comes from, with `command` for how a command looks. Every project lists elm/core.
let private origin command (page: Page) =
    match page.Package with
    | "" -> []
    | "elm/core" -> [ "In the package elm/core." ]
    | package -> [ $"In the package {package}. To use it: " + command $"dotelm install {package}" ]

let private purpose (page: Page) = purposes.TryFind page.Module |> Option.defaultWith (fun () -> brief page.About)

/// Every module, with what it is for.
let index (pages: Page list) =
    let width = wide (pages |> List.map _.Module)
    [
        for page in pages do
            (page.Module.PadRight width + "  " + purpose page).TrimEnd()
        ""
        "dotelm docs MODULE        what a module has"
        "dotelm docs MODULE.name   all about one of them"
        "dotelm docs --search TEXT the names, types and descriptions with these words"
    ]

/// What one module has, a line for each.
let private contents (page: Page) = [
    page.Module
    yield! origin id page
    ""
    if page.About <> "" then
        page.About
        ""
    for entry in page.Entries do
        line entry
]

let private whole (page: Page) (entry: Entry) = [
    if isType entry then entry.Written else $"{page.Module}.{line entry}"
    if entry.About <> "" then
        ""
        entry.About
]

/// What someone asked for: a module, or a name with its module or without. Or else what is like it.
let ask (pages: Page list) (wanted: string) : Result<string list, string> =
    let named (name: string) (entry: Entry) = entry.Name = name || entry.Name = $"({name})"
    match pages |> List.tryFind (fun page -> page.Module = wanted) with
    | Some page -> Ok(contents page)
    | None ->
        let within = pages |> List.tryFind (fun page -> wanted.StartsWith(page.Module + ".", StringComparison.Ordinal))
        let name, among =
            match within with
            | Some page -> wanted.Substring(page.Module.Length + 1), [ page ]
            | None -> wanted, pages
        let found = [
            for page in among do
                for entry in page.Entries do
                    if named name entry then page, entry
        ]
        match found, within with
        | [], Some page ->
            let names = page.Entries |> List.map _.Name |> String.concat ", "
            Error $"{page.Module} has no {name}. It has: {names}."
        | [], None ->
            let modules = pages |> List.map (fun page -> List.ofArray (page.Module.Split '.'))
            let like = Suggestions.forModule (List.ofArray (wanted.Split '.')) modules
            Error $"There is nothing called {wanted}. {like}"
        | found, _ ->
            found |> List.map (fun (page, entry) -> whole page entry) |> List.reduce (fun a b -> a @ "" :: b) |> Ok

/// The most that a search gives.
[<Literal>]
let private Most = 30

/// Everything with all these words in its name, its type or its description, the best first.
let search (pages: Page list) (wanted: string) : string list =
    let has (text: string) (word: string) = text.Contains(word, StringComparison.OrdinalIgnoreCase)
    let isOfType = wanted.Contains "->"
    let words =
        if isOfType then [ oneLine wanted ] else List.ofArray (wanted.Split(' ', StringSplitOptions.RemoveEmptyEntries))
    let place (page: Page) (entry: Entry) =
        let name = $"{page.Module}.{entry.Name}"
        if words |> List.forall (has name) then Some 0
        elif words |> List.forall (has (name + " " + oneLine entry.Written)) then Some 1
        elif isOfType then None
        elif words |> List.forall (has (name + " " + brief entry.About)) then Some 2
        elif words |> List.forall (has $"{name} {entry.Written} {entry.About}") then Some 3
        else None
    let found =
        [
            for page in pages do
                for entry in page.Entries do
                    match place page entry with
                    | Some place ->
                        place, (if isType entry then $"{page.Module}: {line entry}" else $"{page.Module}.{line entry}")
                    | None -> ()
        ]
        |> List.sortBy fst
        |> List.map snd
    [
        if found.IsEmpty then $"Nothing has {wanted}."
        yield! List.truncate Most found
        if found.Length > Most then $"and {found.Length - Most} more"
    ]

/// A link as Elm's package site has it (`Maybe#withDefault`, `Url-Parser`, `/packages/elm/time/latest`), for our pages.
let private link (target: string) =
    let inside = Regex.Match(target, @"^([A-Z][\w-]*)?(?:#(.+))?$")
    if target.StartsWith("/packages/", StringComparison.Ordinal) then
        "https://package.elm-lang.org" + target
    elif target <> "" && inside.Success then
        let page = inside.Groups[1].Value.Replace('-', '.')
        // A site gives an operator no place of its own, so its link leads to the page.
        let place = Regex.Replace(inside.Groups[2].Value.ToLowerInvariant(), @"[^\w-]", "")
        match page, place with
        | "", place -> "#" + place
        | page, "" -> page + ".md"
        | page, place -> $"{page}.md#{place}"
    else
        target

let private withLinks (text: string) =
    let replaced (found: Match) = found.Groups[1].Value + link found.Groups[2].Value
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
    withLinks (String.Join("\n\n", parts)) + "\n"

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
